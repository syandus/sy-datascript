(ns test.sequence
  (:require
   [clojure.test :as t :refer [is deftest testing]]
   [datascript.core :as ds]
   [sy-datascript.core :as sds]))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(def schema
  {:a/uuid {:db/unique :db.unique/identity}
   :b/uuid {:db/unique :db.unique/identity}
   :parent/uuid {:db/unique :db.unique/identity}
   :parent/child {:db/valueType :db.type/ref
                  :db/cardinality :db.cardinality/many}
   :child/uuid {:db/unique :db.unique/identity}
   :tag/uuid {:db/unique :db.unique/identity}
   :tag/ref {:db/valueType :db.type/ref}
   :tag/labels {:db/cardinality :db.cardinality/many}})

(defn- apply-tx [db tx-data]
  (:db-after (sds/with db tx-data)))

(defn- sequence-tx? [tx]
  (and (vector? tx) (= :sy/sequence (first tx))))

(defn- oracle
  "Applies `txs` by successive `sds/with` calls; a nested sequence is flattened."
  [db txs]
  (reduce (fn [db tx]
            (if (sequence-tx? tx)
              (oracle db (rest tx))
              (apply-tx db [tx])))
          db
          txs))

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

(defn- ex-type [f]
  (try
    (f)
    nil
    (catch #?(:clj Exception :cljs :default) e
      (:type (ex-data e)))))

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
    (nth xs (rand-n rng (count xs)))))

(defn- fresh-id [*counter prefix]
  (str prefix (swap! *counter inc)))

(def series-attrs {:a [:a/uuid :a/i]
                   :b [:b/uuid :b/i]})

(defn- series-ids [db id-attr]
  (->> (ds/q '[:find [?u ...] :in $ ?a :where [?e ?a ?u]] db id-attr)
       (sort)))

(defn- children-of [db p]
  (->> (ds/q '[:find [?cu ...]
               :in $ ?pu
               :where
               [?p :parent/uuid ?pu]
               [?p :parent/child ?c]
               [?c :child/uuid ?cu]]
             db p)
       (sort)))

(defn- attr-values [db lookup-ref a]
  (->> (ds/datoms db :eavt (ds/entid db lookup-ref) a)
       (map :v)
       (sort)))

(defn- gen-series-op [rng db *counter s]
  (let [[id-attr index-attr] (series-attrs s)
        ids (series-ids db id-attr)
        n (count ids)
        op (if (zero? n) 0 (rand-n rng 3))]
    (case op
      0 [:sy/new-item-in-series id-attr index-attr
         {id-attr (fresh-id *counter (name s)) :data (rand-n rng 3)}]
      1 [:sy/reorder-item-in-series id-attr index-attr
         (pick rng ids) (rand-n rng (inc n))]
      2 [:sy/delete-item-in-series id-attr index-attr
         (pick rng ids)])))

(defn- gen-parented-op [rng db *counter]
  (let [p (pick rng ["p1" "p2"])
        other (if (= "p1" p) "p2" "p1")
        children (children-of db p)
        n (count children)
        op (if (zero? n) 0 (rand-n rng 4))]
    (case op
      0 [:sy/new-item-in-parented-series [:parent/uuid p] :parent/child :child/uuid :child/i
         {:child/uuid (fresh-id *counter "c") :data (rand-n rng 3)}]
      1 [:sy/reorder-item-in-parented-series [:parent/uuid p] :parent/child :child/uuid :child/i
         (pick rng children) (rand-n rng (inc n))]
      2 [:sy/delete-item-in-parented-series [:parent/uuid p] :parent/child :child/uuid :child/i
         (pick rng children)]
      3 [:sy/migrate-item-across-parented-series [:parent/uuid p] [:parent/uuid other]
         :parent/child :child/uuid :child/i
         (pick rng children) (rand-n rng (inc (count (children-of db other))))])))

(defn- gen-plain-op
  "A plain datascript add or retract on what exists, or a new tag."
  [rng db *counter families]
  (let [items (concat (when (contains? families :a)
                        (map (fn [u] [:a/uuid u]) (series-ids db :a/uuid)))
                      (when (contains? families :b)
                        (map (fn [u] [:b/uuid u]) (series-ids db :b/uuid)))
                      (when (contains? families :parented)
                        (map (fn [u] [:child/uuid u]) (series-ids db :child/uuid))))
        tags (when (contains? families :tags)
               (map (fn [u] [:tag/uuid u]) (series-ids db :tag/uuid)))
        children (series-ids db :child/uuid)
        item (pick rng items)
        tag (pick rng tags)
        op (rand-n rng 8)]
    (cond
      (and (= 0 op) item) [:db/add item :data (rand-n rng 3)]
      (and (= 1 op) item) (let [v (pick rng (attr-values db item :data))]
                            (if (some? v)
                              [:db/retract item :data v]
                              [:db/add item :data (rand-n rng 3)]))
      (and (= 2 op) tag) [:db/add tag :tag/labels (rand-n rng 4)]
      (and (= 3 op) tag) (let [v (pick rng (attr-values db tag :tag/labels))]
                           (if (some? v)
                             [:db/retract tag :tag/labels v]
                             [:db/add tag :tag/labels (rand-n rng 4)]))
      (and (= 4 op) tag (seq children)) [:db/add tag :tag/ref [:child/uuid (pick rng children)]]
      (and (= 5 op) tag) [:db.fn/retractEntity tag]
      (and (= 6 op) item) {(first item) (second item) :data (rand-n rng 3)}
      (contains? families :tags) {:tag/uuid (fresh-id *counter "t") :tag/labels (rand-n rng 4)}
      item [:db/add item :data (rand-n rng 3)]
      :else nil)))

(defn- gen-op [rng db *counter families]
  (let [choices (cond-> [:plain]
                  (contains? families :a) (conj :a :a)
                  (contains? families :b) (conj :b :b)
                  (contains? families :parented) (conj :parented :parented :parented))
        choice (pick rng choices)]
    (or (case choice
          (:a :b) (gen-series-op rng db *counter choice)
          :parented (gen-parented-op rng db *counter)
          :plain (gen-plain-op rng db *counter families))
        (gen-op rng db *counter families))))

(def fixture-families
  [#{:a}
   #{:a :b}
   #{:parented}
   #{:a :parented :tags}
   #{:a :b :parented :tags}])

(defn- gen-fixture [rng *counter families]
  (let [db (apply-tx (ds/empty-db schema)
                     (if (contains? families :parented)
                       [{:parent/uuid "p1"} {:parent/uuid "p2"}]
                       []))
        creates (concat
                 (for [s [:a :b]
                       :when (contains? families s)
                       :let [[id-attr index-attr] (series-attrs s)]
                       _ (range (rand-n rng 5))]
                   [:sy/new-item-in-series id-attr index-attr
                    {id-attr (fresh-id *counter (name s)) :data (rand-n rng 3)}])
                 (for [p ["p1" "p2"]
                       :when (contains? families :parented)
                       _ (range (rand-n rng 4))]
                   [:sy/new-item-in-parented-series [:parent/uuid p] :parent/child
                    :child/uuid :child/i
                    {:child/uuid (fresh-id *counter "c") :data (rand-n rng 3)}])
                 (for [_ (range (if (contains? families :tags) (rand-n rng 3) 0))]
                   {:tag/uuid (fresh-id *counter "t") :tag/labels (rand-n rng 4)}))]
    (reduce (fn [db tx] (apply-tx db [tx])) db creates)))

(defn- nest
  "Wraps random runs of adjacent elements in nested :sy/sequence ops."
  [rng depth txs]
  (loop [txs txs
         out []]
    (if (empty? txs)
      out
      (let [run (+ 2 (rand-n rng 2))]
        (if (and (< depth 2) (<= run (count txs)) (= 0 (rand-n rng 4)))
          (recur (drop run txs)
                 (conj out (into [:sy/sequence] (nest rng (inc depth) (take run txs)))))
          (recur (rest txs) (conj out (first txs))))))))

(defn- gen-case
  "A fixture db and a sequence of txs that are valid when applied in order."
  [seed]
  (let [rng (make-rng seed)
        *counter (atom 0)
        families (pick rng fixture-families)
        db (gen-fixture rng *counter families)
        n (case (mod seed 10)
            0 0
            1 1
            (+ 2 (rand-n rng 7)))
        txs (loop [db* db
                   txs []]
              (if (= n (count txs))
                txs
                (let [tx (gen-op rng db* *counter families)]
                  (recur (apply-tx db* [tx]) (conj txs tx)))))]
    {:db db
     :txs (nest rng 0 txs)}))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(def comparison-seeds
  "Seeds 1 to 300; a failure prints its seed."
  (range 1 301))

(deftest sequence-matches-successive-with-test
  (let [failures
        (->> comparison-seeds
             (keep (fn [seed]
                     (let [{:keys [db txs]} (gen-case seed)
                           expected (db-value (oracle db txs))
                           actual (try
                                    (db-value (apply-tx db [(into [:sy/sequence] txs)]))
                                    (catch #?(:clj Exception :cljs :default) e
                                      {:thrown (ex-message e)}))]
                       (when (not= expected actual)
                         {:seed seed
                          :txs txs
                          :expected expected
                          :actual actual}))))
             (vec))]
    (is (= 300 (count comparison-seeds)))
    (is (empty? failures)
        (str "failing seeds: " (pr-str (map :seed failures))
             "\nfirst failure: " (pr-str (first failures))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defn- series-db [ids]
  (reduce (fn [db id]
            (apply-tx db [[:sy/new-item-in-series :a/uuid :a/i {:a/uuid id}]]))
          (ds/empty-db schema)
          ids))

(defn- indexes [db]
  (->> (ds/q '[:find ?u ?i :where [?e :a/uuid ?u] [?e :a/i ?i]] db)
       (sort-by second)
       (vec)))

(deftest two-deletes-in-one-sequence-test
  (let [db (series-db ["a1" "a2" "a3" "a4"])
        del (fn [id] [:sy/delete-item-in-series :a/uuid :a/i id])]
    (testing "one plain batch refuses two ops on one series"
      (is (= :sy-datascript/unsafe-series-batch
             (ex-type #(sds/with db [(del "a2") (del "a3")])))))
    (testing "a sequence applies them in order with contiguous indexes"
      (is (= [["a1" 0] ["a4" 1]]
             (indexes (apply-tx db [[:sy/sequence (del "a2") (del "a3")]]))))
      (is (= [["a2" 0] ["a3" 1]]
             (indexes (apply-tx db [[:sy/sequence (del "a1") (del "a4")]])))))))

(deftest one-element-sequence-test
  (let [db (-> (series-db ["a1" "a2" "a3"])
               (apply-tx [{:parent/uuid "p1"} {:parent/uuid "p2"}])
               (apply-tx [[:sy/new-item-in-parented-series [:parent/uuid "p1"] :parent/child
                           :child/uuid :child/i {:child/uuid "c1"}]])
               (apply-tx [[:sy/new-item-in-parented-series [:parent/uuid "p1"] :parent/child
                           :child/uuid :child/i {:child/uuid "c2"}]]))]
    (doseq [tx [[:sy/new-item-in-series :a/uuid :a/i {:a/uuid "a4" :data 1}]
                [:sy/reorder-item-in-series :a/uuid :a/i "a3" 0]
                [:sy/delete-item-in-series :a/uuid :a/i "a2"]
                [:sy/migrate-item-across-parented-series [:parent/uuid "p1"] [:parent/uuid "p2"]
                 :parent/child :child/uuid :child/i "c1" 0]
                [:sy/delete-item-in-parented-series [:parent/uuid "p1"] :parent/child
                 :child/uuid :child/i "c2"]
                {:tag/uuid "t1" :tag/ref [:child/uuid "c1"] :tag/labels 2}
                [:db/add [:a/uuid "a1"] :data 7]
                [:db.fn/retractEntity [:a/uuid "a1"]]]]
      (is (= (db-value (apply-tx db [tx]))
             (db-value (apply-tx db [[:sy/sequence tx]])))
          (pr-str tx)))))

(deftest literal-expansion-test
  (let [db (-> (ds/empty-db schema)
               (apply-tx [{:parent/uuid "p1"}])
               (apply-tx [[:sy/new-item-in-parented-series [:parent/uuid "p1"] :parent/child
                           :child/uuid :child/i {:child/uuid "c1"}]])
               (apply-tx [[:sy/new-item-in-parented-series [:parent/uuid "p1"] :parent/child
                           :child/uuid :child/i {:child/uuid "c2"}]]))
        tx [:sy/sequence
            [:sy/delete-item-in-parented-series [:parent/uuid "p1"] :parent/child
             :child/uuid :child/i "c1"]
            [:sy/new-item-in-parented-series [:parent/uuid "p1"] :parent/child
             :child/uuid :child/i {:child/uuid "c3"}]]
        c3 "sy.sequence/[:child/uuid \"c3\"]"]
    (is (= [[:db/retract 2 :child/i 0]
            [:db/retract 3 :child/i 1]
            [:db/retract 2 :child/uuid "c1"]
            [:db/retract 1 :parent/child 2]
            [:db/add 3 :child/i 0]
            [:db/add c3 :child/i 1]
            [:db/add c3 :child/uuid "c3"]
            [:db/add 1 :parent/child c3]]
           (sds/eval-ops-loop db [tx])))))

(deftest empty-sequence-test
  (let [db (series-db ["a1"])]
    (is (= [] (sds/eval-ops-loop db [[:sy/sequence]])))
    (is (= (db-value db) (db-value (apply-tx db [[:sy/sequence]]))))))

(deftest add-then-retract-nets-to-nothing-test
  (let [db (series-db ["a1"])]
    (is (= []
           (sds/eval-ops-loop db [[:sy/sequence
                                   [:db/add [:a/uuid "a1"] :data 1]
                                   [:db/retract [:a/uuid "a1"] :data 1]]])))
    (is (= []
           (sds/eval-ops-loop db [[:sy/sequence
                                   [:db/retract [:a/uuid "a1"] :a/i 0]
                                   [:db/add [:a/uuid "a1"] :a/i 0]]])))
    (is (= []
           (sds/eval-ops-loop db [[:sy/sequence
                                   {:a/uuid "x" :data 1}
                                   [:db.fn/retractEntity [:a/uuid "x"]]]])))))

(deftest tempids-refused-test
  (let [db (series-db ["a1"])]
    (doseq [tx [{:db/id "t" :a/uuid "x"}
                {:db/id -1 :a/uuid "x"}
                [:db/add "t" :a/uuid "x"]
                [:db/add -1 :a/uuid "x"]
                [:sy/new-item-in-series :a/uuid :a/i {:db/id "t" :a/uuid "x"}]
                [:sy/sequence [:db/add "t" :a/uuid "x"]]]]
      (is (= :sy-datascript/tempid-in-sequence
             (ex-type #(sds/with db [[:sy/sequence tx]])))
          (pr-str tx)))))

(deftest anonymous-entity-refused-test
  (let [db (series-db ["a1"])]
    (is (= :sy-datascript/anonymous-entity-in-sequence
           (ex-type #(sds/with db [[:sy/sequence {:data 1}]]))))
    (is (= :sy-datascript/anonymous-entity-in-sequence
           (ex-type #(sds/with db [[:sy/sequence {:a/uuid "a1" :tag/ref {:data 1}}]]))))))

(deftest same-identity-in-two-sequences-merges-test
  (let [db (series-db ["a1"])
        db* (apply-tx db [[:sy/sequence {:tag/uuid "x" :tag/labels 1}]
                          [:sy/sequence {:tag/uuid "x" :tag/labels 2}
                           [:db/add [:a/uuid "a1"] :data 3]]])]
    (is (= [1 2] (attr-values db* [:tag/uuid "x"] :tag/labels)))
    (is (= 1 (count (ds/datoms db* :avet :tag/uuid))))))

(deftest nested-sequence-test
  (let [db (series-db ["a1" "a2" "a3"])
        del (fn [id] [:sy/delete-item-in-series :a/uuid :a/i id])
        add (fn [id] [:sy/new-item-in-series :a/uuid :a/i {:a/uuid id}])
        db* (apply-tx db [[:sy/sequence
                           [:sy/sequence (del "a1") (add "a4")]
                           (del "a2")
                           [:sy/sequence [:sy/sequence (add "a5")] (del "a4")]]])]
    (is (= [["a3" 0] ["a5" 1]] (indexes db*)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; review findings

(defn- seq-name [ident]
  (str "sy.sequence/" (pr-str ident)))

(deftest ref-identity-names-test
  ;; a new entity named by a ref-valued identity is named through its
  ;; target's own name, never a simulated entity id
  (let [db (ds/empty-db {:target/id {:db/unique :db.unique/identity}
                         :owner/target {:db/valueType :db.type/ref
                                        :db/unique :db.unique/identity}})
        owners (fn [db]
                 (set (ds/q '[:find ?tid ?n
                              :where [?o :owner/target ?t] [?t :target/id ?tid] [?o :name ?n]]
                            db)))
        seq-of (fn [tid n]
                 [:sy/sequence {:target/id tid} {:owner/target [:target/id tid] :name n}])]
    (testing "two sequences each creating a target and its owner keep both owners"
      (is (= #{["A" "first"] ["B" "second"]}
             (owners (apply-tx db [(seq-of "A" "first") (seq-of "B" "second")])))))
    (testing "a new target's name is nested in the owner's name"
      (is (some #{(seq-name [:owner/target (seq-name [:target/id "A"])])}
                (map second (sds/eval-ops-loop db [(seq-of "A" "first")])))))
    (testing "an existing target is named by its own identity"
      (let [db (apply-tx db [{:target/id "A"}])]
        (is (= [[:db/add (seq-name [:owner/target [:target/id "A"]]) :name "first"]
                [:db/add (seq-name [:owner/target [:target/id "A"]]) :owner/target 1]]
               (sds/eval-ops-loop db [[:sy/sequence {:owner/target [:target/id "A"]
                                                     :name "first"}]])))))))

(deftest composite-tuple-identity-test
  (let [db (ds/empty-db {:part/a {}
                         :part/b {}
                         :tuple/id {:db/valueType :db.type/tuple
                                    :db/tupleAttrs [:part/a :part/b]
                                    :db/unique :db.unique/identity}})
        tx [:sy/sequence {:part/a "A" :part/b "B" :label "tuple"}]
        tuple-name (seq-name [:tuple/id ["A" "B"]])]
    (is (= [[:db/add tuple-name :label "tuple"]
            [:db/add tuple-name :part/a "A"]
            [:db/add tuple-name :part/b "B"]]
           (sds/eval-ops-loop db [tx]))
        "named by the tuple; the derived tuple datom stays out")
    (is (= "tuple" (:label (ds/entity (apply-tx db [tx]) [:tuple/id ["A" "B"]]))))))

(deftest new-means-no-datoms-in-input-test
  (let [db (ds/db-with (ds/empty-db) [{:db/id 10 :name "ahead"}])]
    (is (= :sy-datascript/anonymous-entity-in-sequence
           (ex-type #(sds/with db [[:sy/sequence [:db/add 5 :name "anonymous"]]]))))
    (is (= [[:db/retract 10 :name "ahead"] [:db/add 10 :name "x"]]
           (sds/eval-ops-loop db [[:sy/sequence [:db/add 10 :name "x"]]])))))

(deftest tempid-in-ref-value-test
  (let [db (ds/db-with (ds/empty-db {:key {:db/unique :db.unique/identity}
                                     :edge {:db/valueType :db.type/ref}
                                     :edges {:db/valueType :db.type/ref
                                             :db/cardinality :db.cardinality/many}})
                       [{:key "existing"} {:key "other"}])]
    (doseq [tx [{:key "existing" :edge -1}
                {:key "existing" :edge "t"}
                {:key "existing" :edges ["t1" "t2"]}
                {:key "existing" :edges #{-2}}
                {:key "existing" :edge {:key "nested" :edge -3}}
                {:key "existing" :_edge -4}
                [:db/add [:key "existing"] :edge -1]
                [:db/add [:key "existing"] :edge "t"]
                [:sy/sequence [:db/add [:key "existing"] :edge "t"]]]]
      (is (= :sy-datascript/tempid-in-sequence
             (ex-type #(sds/with db [[:sy/sequence tx]])))
          (pr-str tx)))
    (doseq [tx [{:key "existing" :name "t"}
                {:key "existing" :edge [:key "other"]}
                {:key "existing" :edges [[:key "other"]]}
                [:db/add [:key "existing"] :name -1]
                [:db/add [:key "existing"] :edge [:key "other"]]]]
      (is (nil? (ex-type #(sds/with db [[:sy/sequence tx]])))
          (pr-str tx)))))

(deftest ties-ordered-by-identity-test
  (let [schema {:a/uuid {:db/unique :db.unique/identity}}
        db-ab (ds/db-with (ds/empty-db schema) [{:a/uuid "A"} {:a/uuid "B"}])
        db-ba (ds/db-with (ds/empty-db schema) [{:a/uuid "B"} {:a/uuid "A"}])
        tx [:sy/sequence
            [:db/add [:a/uuid "B"] :flag true]
            [:db/add [:a/uuid "A"] :flag true]]
        entity-order (fn [db]
                       (mapv (fn [[_op e]] (:a/uuid (ds/entity db e)))
                             (sds/eval-ops-loop db [tx])))]
    (is (= ["A" "B"] (entity-order db-ab)))
    (is (= ["A" "B"] (entity-order db-ba)))))

(deftest composite-ref-identity-names-test
  ;; a composite identity with a ref component is named through the target's
  ;; own name, never a simulated entity id
  (let [db (ds/empty-db {:target/id {:db/unique :db.unique/identity}
                         :owner/target {:db/valueType :db.type/ref}
                         :owner/kind {}
                         :owner/tuple {:db/valueType :db.type/tuple
                                       :db/tupleAttrs [:owner/target :owner/kind]
                                       :db/unique :db.unique/identity}})
        owners (fn [db]
                 (set (ds/q '[:find ?tid ?n
                              :where [?o :owner/target ?t] [?t :target/id ?tid] [?o :name ?n]]
                            db)))
        seq-of (fn [tid n]
                 [:sy/sequence
                  {:target/id tid}
                  {:owner/target [:target/id tid] :owner/kind "peer" :name n}])]
    (testing "two sequences each creating a target and its owner keep both owners"
      (is (= #{["A" "first"] ["B" "second"]}
             (owners (apply-tx db [(seq-of "A" "first") (seq-of "B" "second")])))))
    (testing "the ref component is written as the target's name"
      (is (some #{(seq-name [:owner/tuple [(seq-name [:target/id "A"]) "peer"]])}
                (map second (sds/eval-ops-loop db [(seq-of "A" "first")])))))
    (testing "an existing target is written as its own identity"
      (let [db (apply-tx db [{:target/id "A"}])]
        (is (some #{(seq-name [:owner/tuple [[:target/id "A"] "peer"]])}
                  (map second (sds/eval-ops-loop
                               db [[:sy/sequence {:owner/target [:target/id "A"]
                                                  :owner/kind "peer"}]]))))))))

(deftest scalar-attr-maps-are-data-test
  (let [db (ds/db-with (ds/empty-db {:key {:db/unique :db.unique/identity}
                                     :edge {:db/valueType :db.type/ref}})
                       [{:key "existing"}])
        tx {:key "existing" :settings {:edge "channel-name" :db/id "x"}}]
    (is (nil? (ex-type #(sds/with db [[:sy/sequence tx]]))))
    (is (= {:edge "channel-name" :db/id "x"}
           (:settings (ds/entity (apply-tx db [[:sy/sequence tx]]) [:key "existing"]))))))

(deftest list-lookup-refs-test
  (let [db (ds/db-with (ds/empty-db {:key {:db/unique :db.unique/identity}
                                     :edge {:db/valueType :db.type/ref}
                                     :edges {:db/valueType :db.type/ref
                                             :db/cardinality :db.cardinality/many}})
                       [{:key "existing"} {:key "target"}])
        target (ds/entid db [:key "target"])
        edge-of (fn [tx]
                  (let [e (ds/entity (apply-tx db [[:sy/sequence tx]]) [:key "existing"])]
                    [(some-> (:edge e) :db/id) (set (map :db/id (:edges e)))]))]
    (is (= [target #{}] (edge-of {:key "existing" :edge (list :key "target")})))
    (is (= [target #{}] (edge-of [:db/add [:key "existing"] :edge (list :key "target")])))
    (is (= [nil #{target}] (edge-of {:key "existing" :edges (list :key "target")})))
    (is (= [nil #{target}] (edge-of {:key "existing" :edges [(list :key "target")]})))
    (is (= [target #{}] (edge-of {:db/id (list :key "existing") :edge (list :key "target")})))))
