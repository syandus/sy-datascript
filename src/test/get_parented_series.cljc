(ns test.get-parented-series
  (:require
   [clojure.test :as t :refer [is deftest]]
   [datascript.core :as ds]
   [sy-datascript.core :as sds]))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; oracle: get-parented-series as it was before it read the parent's datoms,
;; a datalog query over every datom of id-attr and index-attr

(defn- oracle
  [db parent-id-attr parent-id-value parent-child-attr
   id-attr index-attr]
  (ds/q '[:find ?item-uuid ?i
          :in $
          ?parent-id-attr ?parent-id-value
          ?parent-child-attr ?id-attr ?index-attr
          :where
          [?parent ?parent-id-attr ?parent-id-value]
          [?parent ?parent-child-attr ?child]
          [?child ?id-attr ?item-uuid]
          [?child ?index-attr ?i]]
        db
        parent-id-attr parent-id-value parent-child-attr
        id-attr index-attr))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; seeded generator: park-miller, exact in long and double arithmetic

(defn- make-rng [seed]
  (atom (inc (mod seed 2147483646))))

(defn- rand-n
  "An integer in [0, n)."
  [rng n]
  (mod (swap! rng (fn [s] (mod (* s 48271) 2147483647))) n))

(defn- pick [rng xs]
  (nth (vec xs) (rand-n rng (count xs))))

(defn- shuffled [rng xs]
  (loop [v (vec xs)
         i (dec (count v))]
    (if (< i 1)
      v
      (let [j (rand-n rng (inc i))]
        (recur (assoc v i (nth v j) j (nth v i)) (dec i))))))

(defn- random-subset [rng xs]
  (vec (filter (fn [_] (= 0 (rand-n rng 2))) xs)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; random dbs

(def ^:private many {:db/cardinality :db.cardinality/many})

(def ^:private colliding
  "Strings of one hash (\"Aa\" and \"BB\" share it), so [id i] tuples with
  equal i collide and a hash set keeps their insertion order on the JVM too"
  (vec (for [k (range 64)]
         (apply str (map #(if (bit-test k %) "Aa" "BB") (range 6))))))

(defn- child-id
  "The nth child id: every other one from the colliding strings"
  [n]
  (if (even? n)
    (colliding (mod (quot n 2) 64))
    (str "c" n)))

(defn- gen-schema [rng]
  (let [parent-uuid (pick rng [{:db/unique :db.unique/identity}
                               {:db/index true}
                               {}])
        ;; mostly a ref, as the ops use it; a plain attr takes the query path
        parent-child (pick rng [(assoc many :db/valueType :db.type/ref)
                                (assoc many :db/valueType :db.type/ref)
                                (assoc many :db/valueType :db.type/ref)
                                {:db/valueType :db.type/ref}
                                many])
        child-uuid (pick rng [{:db/unique :db.unique/identity}
                              {:db/unique :db.unique/identity}
                              {}
                              many])
        child-i (pick rng [{} {} {:db/index true} many])]
    {:parent/uuid parent-uuid
     :parent/child parent-child
     :child/uuid child-uuid
     :child/i child-i}))

(defn- unique? [schema a]
  (= :db.unique/identity (get-in schema [a :db/unique])))

(defn- many? [schema a]
  (= :db.cardinality/many (get-in schema [a :db/cardinality])))

(defn- gen-case
  "A schema and the tx-data of a db: parents (parent/uuid values that repeat
  unless unique), children with missing attrs, duplicate and gapped indexes
  and children shared by parents, and unrelated entities that share the attrs,
  all at shuffled entity ids. Some links store the child as a non-integer
  number (2.0 or 2.5), which datascript accepts as a ref value."
  [rng]
  (let [schema (gen-schema rng)
        n-parents (rand-n rng 6)
        n-children (rand-n rng 12)
        n-unrelated (rand-n rng 40)
        eids (shuffled rng (range 1 (+ 1 n-parents n-children n-unrelated)))
        parent-eids (subvec eids 0 n-parents)
        child-eids (subvec eids n-parents (+ n-parents n-children))
        unrelated-eids (subvec eids (+ n-parents n-children))
        parent-values (vec (if (unique? schema :parent/uuid)
                             (map #(str "p" %) (range n-parents))
                             (repeatedly n-parents #(str "p" (rand-n rng 3)))))
        id-counter (atom 0)
        next-id! (fn [] (child-id (swap! id-counter inc)))
        child-datoms
        (fn [e]
          (concat
           (when (< 0 (rand-n rng 6))
             (let [k (if (many? schema :child/uuid) (inc (rand-n rng 3)) 1)]
               (for [_ (range k)]
                 [:db/add e :child/uuid
                  (if (unique? schema :child/uuid)
                    (next-id!)
                    (child-id (rand-n rng 8)))])))
           (when (< 0 (rand-n rng 6))
             (let [k (if (many? schema :child/i) (inc (rand-n rng 3)) 1)]
               (for [_ (range k)]
                 [:db/add e :child/i (rand-n rng 7)])))))
        child-many? (many? schema :parent/child)
        links (fn [e targets]
                (let [targets (if child-many? targets (take 1 targets))]
                  (for [c targets]
                    [:db/add e :parent/child (case (rand-n rng 10)
                                               0 (* 1.0 c)
                                               1 (+ c 0.5)
                                               c)])))]
    {:schema schema
     :parent-values (vec (distinct parent-values))
     :tx-data
     (vec
      (concat
       (mapcat (fn [e v]
                 (cons [:db/add e :parent/uuid v]
                       (links e (random-subset rng child-eids))))
               parent-eids parent-values)
       (mapcat child-datoms child-eids)
       (mapcat (fn [e]
                 (case (rand-n rng 3)
                   0 (child-datoms e)
                   1 (cons [:db/add e :parent/uuid (str "q" e)]
                           (links e (random-subset rng
                                                   (concat child-eids
                                                           (take 3 unrelated-eids)))))
                   2 [[:db/add e :other/attr e]]))
               unrelated-eids)))}))

(defn- build-db
  "The db, sometimes filtered, sometimes as a collection of [e a v] tuples,
  which the query reads as a plain source"
  [rng {:keys [schema tx-data]}]
  (let [db (ds/db-with (ds/empty-db schema) tx-data)
        db (if (= 0 (rand-n rng 4))
             ;; a filtered db: datascript searches it through its own filter
             (let [hidden (rand-n rng 5)]
               (ds/filter db (fn [_ d] (not= hidden (mod (+ (:e d) (count (str (:v d)))) 5)))))
             db)]
    (if (= 0 (rand-n rng 6))
      (mapv (juxt :e :a :v) (ds/datoms db :eavt))
      db)))

(defn- gen-lookups
  "The calls to compare: each parent value, a missing one and unrelated ones;
  sometimes a ref attr as the parent's id (by entity id and by lookup ref),
  nil (which the query leaves unbound) or swapped id and index attrs."
  [rng {:keys [parent-values]}]
  (let [values (concat parent-values ["p-missing"] (map #(str "q" %) (range 1 4)))]
    (concat
     (for [v values]
       [:parent/uuid v :parent/child :child/uuid :child/i])
     (when (= 0 (rand-n rng 4))
       [[:parent/child (inc (rand-n rng 12)) :parent/child :child/uuid :child/i]
        [:parent/child [:child/uuid (child-id 1)] :parent/child :child/uuid :child/i]
        [:parent/uuid (first values) :parent/child :child/i :child/uuid]])
     (when (= 0 (rand-n rng 8))
       [[:parent/uuid nil :parent/child :child/uuid :child/i]
        [:parent/uuid (first values) :parent/child nil :child/i]
        [nil (first values) :parent/child :child/uuid :child/i]]))))

(defn- outcome
  "f's value, or its exception's class and message"
  [f]
  (try
    [:ok (f)]
    (catch #?(:clj Throwable :cljs :default) e
      [:threw #?(:clj (.getName (class e)) :cljs (str (type e))) (ex-message e)])))

(defn- series-outcome [g db [a v pca id idx]]
  (outcome #(let [s (g db a v pca id idx)]
              ;; the set, its kind and its iteration order
              [s (type s) (vec s)])))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; op expansions with the oracle swapped in (jvm: the ops call the var)

#?(:clj
   (defn- gen-ops [rng {:keys [parent-values]}]
     (let [lr (fn [] [:parent/uuid (pick rng (conj parent-values "p-missing"))])
           id (fn [] (child-id (rand-n rng 14)))
           n (fn [] (- (rand-n rng 9) 1))]
       (vec
        (for [_ (range 6)]
          (case (rand-n rng 6)
            0 [:sy/new-item-in-parented-series (lr) :parent/child :child/uuid :child/i
               {:child/uuid (id)}]
            1 [:sy/reorder-item-in-parented-series (lr) :parent/child :child/uuid :child/i
               (id) (n)]
            2 [:sy/delete-item-in-parented-series (lr) :parent/child :child/uuid :child/i
               (id)]
            3 [:sy/migrate-item-across-parented-series (lr) (lr) :parent/child
               :child/uuid :child/i (id) (n)]
            4 [:sy/insert-item-into-parented-series (lr) :parent/child :child/uuid :child/i
               (id) (n)]
            5 [:sy/remove-item-in-parented-series (lr) :parent/child :child/uuid :child/i
               (id)]))))))

#?(:clj
   (def ^:private op-fns
     {:sy/new-item-in-parented-series sds/new-item-in-parented-series
      :sy/reorder-item-in-parented-series sds/reorder-item-in-parented-series
      :sy/delete-item-in-parented-series sds/delete-item-in-parented-series
      :sy/migrate-item-across-parented-series sds/migrate-item-across-parented-series
      :sy/insert-item-into-parented-series sds/insert-item-into-parented-series
      :sy/remove-item-in-parented-series sds/remove-item-in-parented-series}))

#?(:clj
   (defn- op-outcome [db op]
     (outcome #(let [tx ((op-fns (first op)) db op)]
                 [tx (vec tx)]))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(def comparison-seeds (range 1 401))

(defn- run-case [seed]
  (let [rng (make-rng seed)
        c (gen-case rng)
        db (build-db rng c)
        lookups (gen-lookups rng c)
        series-diffs (vec (for [l lookups
                                :let [new (series-outcome sds/get-parented-series db l)
                                      old (series-outcome oracle db l)]
                                :when (not= old new)]
                            {:lookup l :new new :old old}))
        op-diffs #?(:clj (vec (for [op (gen-ops rng c)
                                    :let [new (op-outcome db op)
                                          old (with-redefs [sds/get-parented-series oracle]
                                                (op-outcome db op))]
                                    :when (not= old new)]
                                {:op op :new new :old old}))
                    :cljs [])]
    (when (or (seq series-diffs) (seq op-diffs))
      {:seed seed
       :schema (:schema c)
       :tx-data (:tx-data c)
       :series-diffs series-diffs
       :op-diffs op-diffs})))

(deftest get-parented-series-matches-query-test
  (let [failures (vec (keep run-case comparison-seeds))]
    (is (= 400 (count comparison-seeds)))
    (is (empty? failures)
        (str "failing seeds: " (pr-str (map :seed failures))
             "\nfirst failure: " (pr-str (first failures))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; review reproductions

(def ^:private repro-schema
  {:p/id {:db/unique :db.unique/identity}
   :p/kids {:db/valueType :db.type/ref
            :db/cardinality :db.cardinality/many}
   :c/id {:db/unique :db.unique/identity}})

(def ^:private repro-delete
  [:sy/delete-item-in-parented-series [:p/id "p"] :p/kids :c/id :c/i "c"])

(deftest non-integer-ref-is-not-an-entity-id-test
  ;; the query's join keeps ref value 2.5 (and, on the JVM, 2.0) apart from
  ;; entity 2, so the child is not in the series and the delete leaves it be
  (doseq [[kid in-series?] [[2.0 #?(:clj false :cljs true)]
                            [2.5 false]]]
    (let [db (ds/db-with (ds/empty-db repro-schema)
                         [[:db/add 1 :p/id "p"]
                          [:db/add 1 :p/kids kid]
                          [:db/add 2 :c/id "c"]
                          [:db/add 2 :c/i 0]])
          args [db :p/id "p" :p/kids :c/id :c/i]
          series (if in-series? #{["c" 0]} #{})
          expansion (if in-series? [[:db.fn/retractEntity [:c/id "c"]]] [])
          ids-after (if in-series? #{} #{["c"]})]
      (is (= (vec (apply oracle args)) (vec (apply sds/get-parented-series args))) (str kid))
      (is (= series (apply sds/get-parented-series args)) (str kid))
      (is (= expansion (sds/eval-tx db repro-delete)) (str kid))
      (is (= ids-after (ds/q '[:find ?id :where [_ :c/id ?id]]
                             (:db-after (sds/with db [repro-delete]))))
          (str kid)))))

(deftest collection-source-test
  ;; the query reads a collection of tuples as its source; so must the getter
  ;; and the ops
  (let [source [[1 :p/id "p"] [1 :p/kids 2] [2 :c/id "c"] [2 :c/i 0]]
        args [source :p/id "p" :p/kids :c/id :c/i]]
    (is (= #{["c" 0]} (apply oracle args)))
    (is (= #{["c" 0]} (apply sds/get-parented-series args)))
    (is (= [[:db.fn/retractEntity [:c/id "c"]]]
           (sds/delete-item-in-parented-series source repro-delete)
           (sds/eval-tx source repro-delete)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; equal indexes keep the set's order through the callers' sort-by second

(defn- tie-db
  "One parent with n children of two ids each (card-many) and indexes mod 3"
  [n]
  (ds/db-with (ds/empty-db {:parent/uuid {:db/unique :db.unique/identity}
                            :parent/child {:db/valueType :db.type/ref
                                           :db/cardinality :db.cardinality/many}
                            :child/uuid {:db/cardinality :db.cardinality/many}})
              (concat
               [[:db/add 1 :parent/uuid "p"]]
               (for [c (range 2 (+ 2 n))]
                 [:db/add 1 :parent/child c])
               (for [c (range 2 (+ 2 n))]
                 [:db/add c :child/i (mod c 3)])
               (for [c (range 2 (+ 2 n))
                     k [0 1]]
                 [:db/add c :child/uuid (colliding (+ (* 2 c) k))]))))

(deftest tie-order-test
  ;; 3 children: a set of 6, kept in insertion order by cljs; 12: 24 tuples
  ;; whose ids collide in hash, kept in insertion order per bucket on the JVM
  (doseq [[n size] [[3 6] [12 24]]]
    (let [args [(tie-db n) :parent/uuid "p" :parent/child :child/uuid :child/i]]
      (is (= size (count (apply oracle args))))
      (is (= (vec (apply oracle args))
             (vec (apply sds/get-parented-series args))))
      (is (= (sort-by second (apply oracle args))
             (sort-by second (apply sds/get-parented-series args)))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; cost: the parent's children, not the module

#?(:clj
   (defn- median-ms [n f]
     (let [times (sort (for [_ (range n)]
                         (let [t0 (System/nanoTime)]
                           (f)
                           (/ (- (System/nanoTime) t0) 1e6))))]
       (nth times (quot n 2)))))

#?(:clj
   (deftest delete-beside-100000-entities-test
     (let [schema {:parent/uuid {:db/unique :db.unique/identity}
                   :parent/child {:db/valueType :db.type/ref
                                  :db/cardinality :db.cardinality/many}
                   :child/uuid {:db/unique :db.unique/identity}}
           n 100000
           datoms (concat
                   (for [e (range 1 (inc n))
                         d [(ds/datom e :child/uuid (str "u" e))
                            (ds/datom e :child/i (mod e 5))]]
                     d)
                   [(ds/datom (+ n 1) :parent/uuid "p")]
                   (for [k (range 3)
                         :let [c (+ n 2 k)]
                         d [(ds/datom (+ n 1) :parent/child c)
                            (ds/datom c :child/uuid (str "c" k))
                            (ds/datom c :child/i k)]]
                     d))
           db (ds/init-db datoms schema)
           op [:sy/delete-item-in-parented-series [:parent/uuid "p"] :parent/child
               :child/uuid :child/i "c1"]
           expand #(sds/delete-item-in-parented-series db op)
           expected [[:db.fn/retractEntity [:child/uuid "c1"]]
                     [:db/add [:child/uuid "c0"] :child/i 0]
                     [:db/add [:child/uuid "c2"] :child/i 1]]
           _ (dotimes [_ 300] (expand))
           after (median-ms 51 expand)
           before (with-redefs [sds/get-parented-series oracle]
                    (dotimes [_ 5] (expand))
                    (median-ms 11 expand))]
       (println (format "delete-item-in-parented-series beside %d entities: %.3f ms (query: %.3f ms)"
                        n after before))
       (is (= expected (expand)))
       (is (= expected (with-redefs [sds/get-parented-series oracle] (expand))))
       (is (< after 5.0)))))
