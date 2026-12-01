(ns test.apply-time-guards
  (:require
   [clojure.test :as t :refer [is deftest testing]]
   [datascript.core :as ds]
   [sy-datascript.apply-time-guards :as g]))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(def schema
  {:html/id {:db/unique :db.unique/identity}
   :text/id {:db/unique :db.unique/identity}
   :node/uuid {:db/unique :db.unique/identity}
   :node/parent {:db/valueType :db.type/ref}
   :node/links {:db/valueType :db.type/ref
                :db/cardinality :db.cardinality/many}
   :flag/uuid {:db/unique :db.unique/identity}})

(def content-attrs [:html/id :text/id])

(defn- apply-tx [db tx-data]
  (:db-after (ds/with db tx-data)))

(defn- db-value
  "The db by value: entities grouped by their identity attributes, refs as
  identities, never entity ids."
  [db]
  (let [schema (:schema db)
        identity-attrs (->> schema
                            (keep (fn [[a props]]
                                    (when (= :db.unique/identity (:db/unique props)) a)))
                            (sort))
        ident (fn [e]
                (->> identity-attrs
                     (keep (fn [a]
                             (when-let [d (first (ds/datoms db :eavt e a))]
                               [a (:v d)])))
                     (vec)))
        ref? (fn [a] (= :db.type/ref (get-in schema [a :db/valueType])))
        many? (fn [a] (= :db.cardinality/many (get-in schema [a :db/cardinality])))]
    (->> (ds/datoms db :eavt)
         (group-by :e)
         (vals)
         (map (fn [datoms]
                (reduce (fn [m d]
                          (let [a (:a d)
                                v (if (ref? a) (ident (:v d)) (:v d))]
                            (if (many? a)
                              (update m a (fnil conj #{}) v)
                              (assoc m a v))))
                        {}
                        datoms)))
         (group-by (fn [m] (select-keys m identity-attrs)))
         (#(update-vals % frequencies)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; seeded generator: park-miller, exact in long and double arithmetic

(defn- make-rng [seed]
  (atom (inc (mod seed 2147483646))))

(defn- rand-n
  "An integer in [0, n)."
  [rng n]
  (mod (swap! rng (fn [s] (mod (* s 48271) 2147483647))) n))

(defn- pick [rng xs]
  (when (seq xs)
    (nth (vec xs) (rand-n rng (count xs)))))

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
;; logical fixtures: plain data, inserted into datascript in a seeded order

(def owner-pool ["G1" "G10" "G2" "G11" "G3"])

(defn- gen-fixture [rng]
  (let [content (vec
                 (concat
                  (for [a content-attrs
                        owner owner-pool
                        k (range (rand-n rng 4))]
                    {a [owner (str "f" k)] :content/body (rand-n rng 5)})
                  (for [a content-attrs
                        v (random-subset rng [["X" "a"] ["G1"]])]
                    {a v})
                  ;; values of mixed types make datascript's index compare
                  ;; slow, so only about one fixture in four holds them
                  (when (= 0 (rand-n rng 4))
                    (for [a content-attrs
                          v (random-subset rng ["G1" :G1 7 [10 "a"]])]
                      {a v}))))
        nodes (mapv (fn [k] (str "n" k)) (range (+ 2 (rand-n rng 5))))
        parents (into {}
                      (keep (fn [n]
                              (when (= 0 (rand-n rng 2))
                                [n (pick rng nodes)])))
                      nodes)
        links (into {}
                    (map (fn [n] [n (set (random-subset rng nodes))]))
                    nodes)
        deleted (set (take (rand-n rng 3) (shuffled rng nodes)))]
    {:content content
     :nodes nodes
     :parents parents
     :links links
     :deleted deleted}))

(defn- build-db
  "Inserts the fixture in an order drawn from `order-seed`: entities, then
  refs, then deletes, each a shuffled batch, so entity ids differ between
  orders."
  [{:keys [content nodes parents links deleted]} order-seed]
  (let [rng (make-rng order-seed)
        entity-txs (shuffled rng (concat content
                                         (map (fn [n] {:node/uuid n}) nodes)))
        ref-txs (shuffled rng (concat
                               (for [[n p] parents]
                                 [:db/add [:node/uuid n] :node/parent [:node/uuid p]])
                               (for [[n ls] links
                                     l ls]
                                 [:db/add [:node/uuid n] :node/links [:node/uuid l]])))
        delete-txs (shuffled rng (map (fn [n] [:db.fn/retractEntity [:node/uuid n]])
                                      deleted))]
    (-> (ds/empty-db schema)
        (apply-tx entity-txs)
        (apply-tx ref-txs)
        (apply-tx delete-txs))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; the model: what each op must return, computed from the fixture alone

(defn- model-retract-owned-content
  [{:keys [content]} [_op attrs owners]]
  (let [owners (set owners)]
    (vec (for [a attrs
               v (->> content
                      (keep (fn [m] (get m a)))
                      (filter (fn [v] (and (vector? v) (seq v) (contains? owners (first v)))))
                      (distinct)
                      (sort))]
           [:db/retractEntity [a v]]))))

(defn- model-if-values
  [{:keys [nodes parents links deleted]} [_op [_ n] attr expected & txs]]
  (let [live (set (remove deleted nodes))
        actual (case attr
                 :node/parent (set (filter live (keep identity [(get parents n)])))
                 :node/links (set (filter live (get links n))))
        expected (map second expected)]
    (if (and (contains? live n)
             (every? live expected)
             (= actual (set expected)))
      (vec txs)
      [])))

(defn- gen-retract-owned-content [rng _fixture]
  [:sy/retract-owned-content
   (pick rng [[] [:html/id] [:text/id] [:html/id :text/id] [:text/id :html/id]])
   (shuffled rng (random-subset rng (conj owner-pool "G9")))])

(defn- gen-if-values [rng {:keys [nodes parents links deleted]} seed]
  (let [live (vec (remove deleted nodes))
        n (pick rng (concat live live live (vec deleted) ["n-missing"]))
        attr (pick rng [:node/parent :node/links])
        actual (vec (sort (case attr
                            :node/parent (filter (set live) (keep identity [(get parents n)]))
                            :node/links (filter (set live) (get links n)))))
        expected (case (rand-n rng 6)
                   0 actual
                   1 (vec (rest actual))
                   2 (conj actual (pick rng live))
                   3 (conj actual (or (pick rng (vec deleted)) "n-missing"))
                   4 []
                   5 (random-subset rng nodes))]
    (into [:sy/if-values [:node/uuid n] attr
           (mapv (fn [u] [:node/uuid u]) (shuffled rng expected))]
          [{:flag/uuid (str "flag" seed) :flag/on true}])))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(def comparison-seeds
  "Seeds 1 to 400: odd seeds test retract-owned-content, even if-values."
  (range 1 401))

(defn- run-case [seed]
  (let [rng (make-rng seed)
        fixture (gen-fixture rng)
        [f model tx] (if (odd? seed)
                       [g/retract-owned-content model-retract-owned-content
                        (gen-retract-owned-content rng fixture)]
                       [g/if-values model-if-values
                        (gen-if-values rng fixture seed)])
        db1 (build-db fixture (* 2 seed))
        db2 (build-db fixture (inc (* 2 seed)))
        expansion1 (f db1 tx)
        expansion2 (f db2 tx)
        expected (model fixture tx)]
    (when-not (and (= expected expansion1)
                   (= expected expansion2)
                   (= (db-value (apply-tx db1 expansion1))
                      (db-value (apply-tx db2 expansion2))))
      {:seed seed
       :tx tx
       :expected expected
       :expansion1 expansion1
       :expansion2 expansion2})))

(deftest guards-match-model-in-any-insertion-order-test
  (let [failures (vec (keep run-case comparison-seeds))]
    (is (= 400 (count comparison-seeds)))
    (is (empty? failures)
        (str "failing seeds: " (pr-str (map :seed failures))
             "\nfirst failure: " (pr-str (first failures))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(def small-db
  (-> (ds/empty-db schema)
      (apply-tx [{:html/id ["G1" "b"]}
                 {:html/id ["G10" "a"]}
                 {:html/id ["G1" "a"]}
                 {:html/id "G1"}
                 {:text/id ["G1" "x"]}
                 {:text/id ["G2" "x"]}
                 {:node/uuid "n1"}
                 {:node/uuid "n2"}
                 {:node/uuid "n3"}])
      (apply-tx [[:db/add [:node/uuid "n1"] :node/links [:node/uuid "n2"]]
                 [:db/add [:node/uuid "n1"] :node/links [:node/uuid "n3"]]
                 [:db/add [:node/uuid "n2"] :node/parent [:node/uuid "n1"]]])))

(deftest retract-owned-content-literal-test
  (is (= [[:db/retractEntity [:text/id ["G1" "x"]]]
          [:db/retractEntity [:html/id ["G1" "a"]]]
          [:db/retractEntity [:html/id ["G1" "b"]]]]
         (g/retract-owned-content small-db [:sy/retract-owned-content
                                            [:text/id :html/id] ["G1"]])))
  (is (= [[:db/retractEntity [:html/id ["G10" "a"]]]
          [:db/retractEntity [:text/id ["G2" "x"]]]]
         (g/retract-owned-content small-db [:sy/retract-owned-content
                                            [:html/id :text/id] #{"G2" "G10"}])))
  (is (= [] (g/retract-owned-content small-db [:sy/retract-owned-content [] ["G1"]])))
  (is (= [] (g/retract-owned-content small-db [:sy/retract-owned-content [:html/id] []])))
  (is (= [] (g/retract-owned-content small-db [:sy/retract-owned-content [:html/id] ["G9"]]))))

(deftest if-values-literal-test
  (let [tx {:flag/uuid "f" :flag/on true}
        guard (fn [n attr expected]
                (g/if-values small-db (into [:sy/if-values [:node/uuid n] attr
                                             (mapv (fn [u] [:node/uuid u]) expected)]
                                            [tx])))]
    (testing "cardinality many"
      (is (= [tx] (guard "n1" :node/links ["n3" "n2"])))
      (is (= [] (guard "n1" :node/links ["n2"])))
      (is (= [] (guard "n1" :node/links ["n1" "n2" "n3"]))))
    (testing "cardinality one"
      (is (= [tx] (guard "n2" :node/parent ["n1"])))
      (is (= [] (guard "n2" :node/parent ["n3"])))
      (is (= [] (guard "n2" :node/parent []))))
    (testing "empty expected refs pass only with no value"
      (is (= [tx] (guard "n2" :node/links [])))
      (is (= [] (guard "n1" :node/links []))))
    (testing "a missing entity or expected ref fails"
      (is (= [] (guard "n-missing" :node/links [])))
      (is (= [] (guard "n1" :node/links ["n2" "n3" "n-missing"]))))
    (testing "no txs gives []"
      (is (= [] (g/if-values small-db [:sy/if-values [:node/uuid "n2"] :node/links []]))))))
