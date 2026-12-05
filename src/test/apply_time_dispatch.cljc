(ns test.apply-time-dispatch
  (:require
   #?(:clj [clojure.edn :as edn]
      :cljs [cljs.reader :as edn])
   [clojure.test :as t :refer [is deftest testing]]
   [datascript.core :as ds]
   [sy-datascript.core :as sds]))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(def schema
  {:a/uuid {:db/unique :db.unique/identity}
   :parent/uuid {:db/unique :db.unique/identity}
   :parent/child {:db/valueType :db.type/ref
                  :db/cardinality :db.cardinality/many}
   :child/uuid {:db/unique :db.unique/identity}
   :html/id {:db/unique :db.unique/identity}
   :flag/uuid {:db/unique :db.unique/identity}})

(defn- apply-tx [db tx-data]
  (:db-after (sds/with db tx-data)))

(defn- ex-type [f]
  (try
    (f)
    nil
    (catch #?(:clj Exception :cljs :default) e
      (:type (ex-data e)))))

(defn- children
  "[[child-uuid j] ...] of parent `p`, ordered by j then uuid."
  [db p]
  (->> (ds/q '[:find ?cu ?j
               :in $ ?pu
               :where
               [?p :parent/uuid ?pu]
               [?p :parent/child ?c]
               [?c :child/uuid ?cu]
               [(get-else $ ?c :j -1) ?j]]
             db p)
       (sort-by (juxt second first))
       (vec)))

(defn- contiguous? [db p]
  (= (range (count (children db p)))
     (map second (children db p))))

(defn- parents-of [db c]
  (->> (ds/q '[:find [?pu ...]
               :in $ ?cu
               :where
               [?c :child/uuid ?cu]
               [?p :parent/child ?c]
               [?p :parent/uuid ?pu]]
             db c)
       (sort)
       (vec)))

(def new-child
  (fn [p c]
    [:sy/new-item-in-parented-series [:parent/uuid p] :parent/child :child/uuid :j
     {:child/uuid c :data 1}]))

(def fixture
  "p1 holds c1 c2 c3 (:j 0 1 2), p2 holds d1 d2 (:j 0 1); series a1 a2 a3 with
  :i 0 5 2; content of c1."
  (reduce (fn [db tx] (apply-tx db [tx]))
          (ds/empty-db schema)
          [{:parent/uuid "p1"}
           {:parent/uuid "p2"}
           (new-child "p1" "c1")
           (new-child "p1" "c2")
           (new-child "p1" "c3")
           (new-child "p2" "d1")
           (new-child "p2" "d2")
           {:a/uuid "a1" :i 0}
           {:a/uuid "a2" :i 5}
           {:a/uuid "a3" :i 2}
           {:html/id ["c1" "title"]}
           {:html/id ["c2" "title"]}]))

(def detach (fn [c] [:sy/detach-everywhere :parent/child :child/uuid :j c]))
(def migrate (fn [c from to idx]
               [:sy/migrate-item-across-parented-series [:parent/uuid from] [:parent/uuid to]
                :parent/child :child/uuid :j c idx]))
(def renumber-children (fn [p] [:sy/renumber-children [:parent/uuid p] :parent/child
                                :child/uuid :j]))
(def renumber-series [:sy/renumber-series :a/uuid :i])
(def delete-a (fn [id] [:sy/delete-item-in-series :a/uuid :i id]))
(def flag {:flag/uuid "f" :flag/on true})

(defn- flagged? [db]
  (some? (ds/entid db [:flag/uuid "f"])))

(defn- a-series [db]
  (->> (ds/q '[:find ?u ?i :where [?e :a/uuid ?u] [?e :i ?i]] db)
       (sort-by second)
       (vec)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(deftest each-op-through-with-test
  (testing "detach-everywhere"
    (let [db (apply-tx fixture [(detach "c2")])]
      (is (= [["c1" 0] ["c3" 1]] (children db "p1")))
      (is (= [] (parents-of db "c2")))
      (is (nil? (:j (ds/entity db [:child/uuid "c2"]))))))
  (testing "renumber-series"
    (is (= [["a1" 0] ["a3" 1] ["a2" 2]]
           (a-series (apply-tx fixture [renumber-series])))))
  (testing "renumber-children"
    (let [db (apply-tx fixture [[:db/add [:child/uuid "c1"] :j 7]
                                [:db/add [:child/uuid "c2"] :j 3]])]
      (is (= [["c3" 0] ["c2" 1] ["c1" 2]]
             (children (apply-tx db [(renumber-children "p1")]) "p1")))))
  (testing "retract-attr-of-children"
    (let [db (apply-tx fixture [[:sy/retract-attr-of-children [:parent/uuid "p1"]
                                 :parent/child :child/uuid :data]])]
      (is (= [nil nil nil]
             (map (fn [c] (:data (ds/entity db [:child/uuid c]))) ["c1" "c2" "c3"])))
      (is (= 1 (:data (ds/entity db [:child/uuid "d1"]))))))
  (testing "retract-owned-content"
    (let [db (apply-tx fixture [[:sy/retract-owned-content [:html/id] ["c1"]]])]
      (is (nil? (ds/entid db [:html/id ["c1" "title"]])))
      (is (some? (ds/entid db [:html/id ["c2" "title"]])))))
  (testing "if-values"
    (is (flagged? (apply-tx fixture [[:sy/if-values [:parent/uuid "p2"] :parent/child
                                      [[:child/uuid "d2"] [:child/uuid "d1"]] flag]])))
    (is (not (flagged? (apply-tx fixture [[:sy/if-values [:parent/uuid "p2"] :parent/child
                                           [[:child/uuid "d1"]] flag]]))))))

(deftest each-op-inside-sequence-test
  (testing "detach after a migrate in the same sequence"
    (let [db (apply-tx fixture [[:sy/sequence (migrate "c2" "p1" "p2" 0) (detach "c2")]])]
      (is (= [["c1" 0] ["c3" 1]] (children db "p1")))
      (is (= [["d1" 0] ["d2" 1]] (children db "p2")))
      (is (= [] (parents-of db "c2")))))
  (testing "renumber-children after a delete"
    (let [db (apply-tx fixture [[:sy/sequence
                                 [:db.fn/retractEntity [:child/uuid "c1"]]
                                 (renumber-children "p1")]])]
      (is (= [["c2" 0] ["c3" 1]] (children db "p1")))))
  (testing "renumber-series after a delete with no renumbering"
    (let [db (apply-tx fixture [[:sy/sequence
                                 [:db.fn/retractEntity [:a/uuid "a1"]]
                                 renumber-series]])]
      (is (= [["a3" 0] ["a2" 1]] (a-series db)))))
  (testing "retract-owned-content after a content write"
    (let [db (apply-tx fixture [[:sy/sequence
                                 {:html/id ["c1" "body"]}
                                 [:sy/retract-owned-content [:html/id] ["c1"]]]])]
      (is (nil? (ds/entid db [:html/id ["c1" "title"]])))
      (is (nil? (ds/entid db [:html/id ["c1" "body"]])))
      (is (some? (ds/entid db [:html/id ["c2" "title"]])))))
  (testing "retract-attr-of-children after a migrate into the parent"
    (let [db (apply-tx fixture [[:sy/sequence
                                 (migrate "d1" "p2" "p1" 0)
                                 [:sy/retract-attr-of-children [:parent/uuid "p1"]
                                  :parent/child :child/uuid :data]]])]
      (is (nil? (:data (ds/entity db [:child/uuid "d1"]))))
      (is (= 1 (:data (ds/entity db [:child/uuid "d2"]))))))
  (testing "if-values after the guarded ref changes"
    (let [guard (fn [expected]
                  [:sy/if-values [:parent/uuid "p1"] :parent/child
                   (mapv (fn [c] [:child/uuid c]) expected) flag])]
      (is (not (flagged? (apply-tx fixture [[:sy/sequence
                                             (migrate "c1" "p1" "p2" 0)
                                             (guard ["c1" "c2" "c3"])]]))))
      (is (flagged? (apply-tx fixture [[:sy/sequence
                                        (migrate "c1" "p1" "p2" 0)
                                        (guard ["c2" "c3"])]]))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(def unsafe :sy-datascript/unsafe-series-batch)

(deftest unsafe-batches-test
  (doseq [[label pair]
          [["renumber-series and a delete on that series"
            [renumber-series (delete-a "a1")]]
           ["renumber-children and a new item under that parent"
            [(renumber-children "p1") (new-child "p1" "c4")]]
           ["detach and an op on that series under another parent"
            [(detach "c1") [:sy/reorder-item-in-parented-series [:parent/uuid "p2"]
                            :parent/child :child/uuid :j "d1" 1]]]
           ["detach and renumber-children under any parent"
            [(renumber-children "p2") (detach "c1")]]
           ["two detaches on one series"
            [(detach "c1") (detach "d1")]]
           ["a sequence and a plain op on one series"
            [[:sy/sequence (delete-a "a1")] (delete-a "a2")]]
           ["two sequences on one series"
            [[:sy/sequence (delete-a "a1")] [:sy/sequence renumber-series]]]
           ["a nested sequence holding a detach and a plain parented op"
            [[:sy/sequence [:sy/sequence (detach "c1")]] (renumber-children "p2")]]]]
    (testing label
      (is (= unsafe (ex-type #(sds/with fixture pair))))
      (is (nil? (ex-type #(sds/with fixture [(into [:sy/sequence] pair)])))
          "the same pair inside one sequence is allowed"))))

(deftest safe-batches-test
  (testing "ops on different series or parents pass"
    (doseq [batch [[renumber-series (renumber-children "p1")]
                   [(renumber-children "p1") (renumber-children "p2")]
                   [(detach "c1") (delete-a "a1")]
                   [(detach "c1") [:sy/detach-everywhere :parent/child :child/uuid :k "d1"]]
                   [[:sy/sequence (delete-a "a1") renumber-series] (renumber-children "p1")]
                   [[:sy/sequence] (delete-a "a1")]
                   [(detach "c1")
                    [:sy/retract-owned-content [:html/id] ["c1"]]
                    [:sy/retract-attr-of-children [:parent/uuid "p1"]
                     :parent/child :child/uuid :data]]]]
      (is (nil? (ex-type #(sds/with fixture batch))) (pr-str batch))))
  (testing "batches of the existing ops only behave as before"
    (is (nil? (ex-type #(sds/with fixture [(new-child "p1" "c4") (new-child "p2" "d3")]))))
    (is (= unsafe (ex-type #(sds/with fixture [(new-child "p1" "c4") (new-child "p1" "c5")]))))
    (is (= unsafe (ex-type #(sds/with fixture [(delete-a "a1") (delete-a "a2")]))))
    (is (= unsafe (ex-type #(sds/with fixture [(migrate "c1" "p1" "p2" 0)
                                               (new-child "p2" "d3")]))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(deftest replay-detach-after-unseen-move-test
  ;; the author saves a detach of c2 built while c2 sat in p1; another
  ;; author's move of c2 to p2 lands first; the saved op replays on that db
  (let [saved [(detach "c2")]
        shared (apply-tx fixture [(migrate "c2" "p1" "p2" 1)])
        _ (is (= [["d1" 0] ["c2" 1] ["d2" 2]] (children shared "p2")))
        db (apply-tx shared saved)]
    (is (= [["c1" 0] ["c3" 1]] (children db "p1")))
    (is (= [["d1" 0] ["d2" 1]] (children db "p2")))
    (is (contiguous? db "p1"))
    (is (contiguous? db "p2"))
    (is (= [] (parents-of db "c2")))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(deftest guards-do-not-hide-conflicts-test
  ;; a1 has no :parent/child, so an if-values expecting none passes
  (let [guard (fn [tx] [:sy/if-values [:a/uuid "a1"] :parent/child [] tx])
        cas (fn [tx] [:sy/compare-and-swap [:a/uuid "a1"] :cas 0 tx])
        only (fn [tx] [:sy/only-if-exists :a/uuid "a1" tx])]
    (testing "a guarded op and a sequence on one series throw"
      (doseq [pair [[(guard (delete-a "a2")) [:sy/sequence (delete-a "a3")]]
                    [(guard (guard (delete-a "a2"))) (delete-a "a3")]
                    [(cas (delete-a "a2")) [:sy/sequence (delete-a "a3")]]
                    [(only (delete-a "a2")) [:sy/sequence (delete-a "a3")]]
                    [(cas (guard (delete-a "a2"))) (delete-a "a3")]
                    [(only (delete-a "a2")) (delete-a "a3") [:sy/sequence]]]]
        (is (= unsafe (ex-type #(sds/with fixture pair))) (pr-str pair))))
    (testing "the same pair inside one sequence applies in order"
      ;; renumber first: the older delete op assumes contiguous indexes and
      ;; the fixture's series has a gap
      (is (= [["a1" 0]]
             (a-series (apply-tx fixture [[:sy/sequence
                                           renumber-series
                                           (guard (delete-a "a2"))
                                           [:sy/sequence (delete-a "a3")]]])))))
    (testing "batches of the older ops only keep their result"
      (is (nil? (sds/series-targets (cas (delete-a "a2")))))
      (is (nil? (sds/series-targets (only (delete-a "a2")))))
      (is (= [[:series :a/uuid :i]] (sds/series-targets (cas (delete-a "a2")) true)))
      (is (nil? (ex-type #(sds/with fixture [(cas (delete-a "a2")) (delete-a "a3")]))))
      (is (nil? (ex-type #(sds/with fixture [(only (delete-a "a2")) (delete-a "a3")])))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defn- referrers-guard
  "Applies `txs` only when the parents holding child `c` are exactly `ps`."
  [c ps & txs]
  (into [:sy/if-referrers :parent/child [:child/uuid c]
         (mapv (fn [p] [:parent/uuid p]) ps)]
        txs))

(deftest if-referrers-through-with-test
  (testing "the guard alone"
    (is (flagged? (apply-tx fixture [(referrers-guard "c1" ["p1"] flag)])))
    (is (not (flagged? (apply-tx fixture [(referrers-guard "c1" ["p2"] flag)]))))
    (is (not (flagged? (apply-tx fixture [(referrers-guard "c1" [] flag)])))))
  (testing "it reads the db before its batch"
    (is (flagged? (apply-tx fixture [[:db/add [:parent/uuid "p2"] :parent/child [:child/uuid "c1"]]
                                     (referrers-guard "c1" ["p1"] flag)]))))
  (testing "nested in if-values"
    (let [outer (fn [expected inner]
                  [:sy/if-values [:parent/uuid "p2"] :parent/child
                   (mapv (fn [c] [:child/uuid c]) expected) inner])]
      (is (flagged? (apply-tx fixture [(outer ["d1" "d2"] (referrers-guard "c1" ["p1"] flag))])))
      (is (not (flagged? (apply-tx fixture [(outer ["d1" "d2"] (referrers-guard "c1" ["p2"] flag))]))))
      (is (not (flagged? (apply-tx fixture [(outer ["d1"] (referrers-guard "c1" ["p1"] flag))]))))
      (is (flagged? (apply-tx fixture [(referrers-guard "c1" ["p1"]
                                                        (outer ["d1" "d2"] flag))])))))
  (testing "inside a sequence it sees the earlier elements"
    (is (flagged? (apply-tx fixture [[:sy/sequence
                                      (migrate "c1" "p1" "p2" 0)
                                      (referrers-guard "c1" ["p2"] flag)]])))
    (is (not (flagged? (apply-tx fixture [[:sy/sequence
                                           (migrate "c1" "p1" "p2" 0)
                                           (referrers-guard "c1" ["p1"] flag)]]))))
    (is (flagged? (apply-tx fixture [[:sy/sequence
                                      [:db.fn/retractEntity [:child/uuid "c1"]]
                                      (referrers-guard "c2" ["p1"] flag)]])))
    (is (not (flagged? (apply-tx fixture [[:sy/sequence
                                           [:db.fn/retractEntity [:parent/uuid "p1"]]
                                           (referrers-guard "c2" ["p1"] flag)]])))))
  (testing "the carried txs apply when it passes"
    (let [db (apply-tx fixture [(referrers-guard "a1" [] (delete-a "a1"))])]
      ;; no parent holds a :child/uuid "a1": the target does not resolve
      (is (= [["a1" 0] ["a3" 2] ["a2" 5]] (a-series db))))
    (let [db (apply-tx fixture [(referrers-guard "c2" ["p1"] (detach "c2"))])]
      (is (= [["c1" 0] ["c3" 1]] (children db "p1")))
      (is (= [] (parents-of db "c2"))))))

(deftest if-referrers-batch-checks-test
  (testing "a plain batch with a series op on the series it carries throws"
    (doseq [pair [[(referrers-guard "c1" ["p1"] (delete-a "a2")) (delete-a "a3")]
                  [(referrers-guard "c1" ["p1"] (detach "c2")) (renumber-children "p2")]
                  [(referrers-guard "c1" ["p1"] (new-child "p1" "c4")) (new-child "p1" "c5")]
                  [(referrers-guard "c1" ["p1"] (delete-a "a2")) [:sy/sequence (delete-a "a3")]]]]
      (is (= unsafe (ex-type #(sds/with fixture pair))) (pr-str pair))
      (is (nil? (ex-type #(sds/with fixture [(into [:sy/sequence] pair)])))
          "the same pair inside one sequence is allowed")))
  (testing "it claims the union of its carried txs' targets"
    (is (= [[:series :a/uuid :i]
            [:parented [:parent/uuid "p1"] :parent/child :child/uuid :j]]
           (sds/series-targets (referrers-guard "c1" ["p1"] (delete-a "a2") (new-child "p1" "c4")))))
    (is (empty? (sds/series-targets (referrers-guard "c1" ["p1"] flag))))
    (is (nil? (ex-type #(sds/with fixture [(referrers-guard "c1" ["p1"] (delete-a "a2"))
                                           (renumber-children "p1")])))))
  (testing "a tempid in its carried txs inside a sequence throws"
    (doseq [tx [(referrers-guard "c1" ["p1"] {:db/id "t" :flag/uuid "x"})
                (referrers-guard "c1" ["p1"] [:db/add -1 :flag/uuid "x"])]]
      (is (= :sy-datascript/tempid-in-sequence
             (ex-type #(sds/with fixture [[:sy/sequence tx]])))
          (pr-str tx))
      (is (nil? (ex-type #(sds/with fixture [tx]))) "outside a sequence it is allowed"))))

(def tagged
  "The fixture with an unindexed string attr :tag on c1 and c2."
  (apply-tx fixture [{:child/uuid "c1" :tag "x"} {:child/uuid "c2" :tag "x"}]))

(deftest if-referrers-round-trip-test
  (doseq [tx [(referrers-guard "c1" ["p1"] flag (detach "c2"))
              (referrers-guard "c1" [] flag)
              (into [:sy/if-referrers :parent/child 3.0 []] [flag])
              (into [:sy/if-referrers :parent/child 3.5 []] [flag])
              [:sy/if-referrers :child/uuid "c1" [[:child/uuid "c1"]] flag]
              [:sy/if-referrers :tag "x" [[:child/uuid "c2"] [:child/uuid "c1"]] flag]
              [:sy/if-referrers :tag "x" [[:child/uuid "c1"]] flag]
              [:sy/if-referrers :tag :x [] flag]]]
    (let [read-tx (edn/read-string (pr-str tx))]
      (is (= tx read-tx))
      (is (= (sds/eval-ops-loop tagged [tx])
             (sds/eval-ops-loop tagged [read-tx]))
          (pr-str tx))))
  (is (= [flag] (sds/eval-ops-loop tagged [[:sy/if-referrers :tag "x"
                                            [[:child/uuid "c1"] [:child/uuid "c2"]]
                                            flag]]))
      "an unindexed value attr through the dispatch")
  (doseq [tx [[:sy/if-referrers :data 1 [] flag]
              [:sy/if-referrers :html/id ["c1" "title"] [] flag]]]
    (is (= :sy-datascript/unsupported-referrer-target
           (ex-type #(sds/with tagged [tx]))
           (ex-type #(sds/with tagged [(edn/read-string (pr-str tx))])))
        (pr-str tx))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; eval-ops-loop and its series check before they took deep nesting: the
;; oracle for the comparison test below

(def ^:private old-apply-time-ops
  #{:sy/sequence :sy/detach-everywhere :sy/renumber-series :sy/renumber-children
    :sy/retract-attr-of-children :sy/retract-owned-content :sy/if-values
    :sy/if-referrers})

(defn- old-inner-txs [tx]
  (when (vector? tx)
    (case (first tx)
      :sy/sequence (rest tx)
      (:sy/if-values :sy/if-referrers :sy/compare-and-swap) (drop 4 tx)
      :sy/only-if-exists (when (< 3 (count tx)) [(nth tx 3)])
      nil)))

(defn- old-holds-apply-time-op? [tx]
  (and (vector? tx)
       (or (contains? old-apply-time-ops (first tx))
           (boolean (some old-holds-apply-time-op? (old-inner-txs tx))))))

(defn- old-series-targets [tx guarded?]
  (when (vector? tx)
    (let [[op] tx
          carried (fn [] (vec (distinct (mapcat #(old-series-targets % guarded?)
                                                (old-inner-txs tx)))))]
      (case op
        (:sy/new-item-in-series :sy/reorder-item-in-series :sy/delete-item-in-series
                                :sy/renumber-series)
        (let [[_op id-attr index-attr] tx]
          [[:series id-attr index-attr]])

        (:sy/new-item-in-parented-series :sy/reorder-item-in-parented-series
                                         :sy/delete-item-in-parented-series :sy/insert-item-into-parented-series
                                         :sy/remove-item-in-parented-series :sy/renumber-children)
        (let [[_op parent-lookup-ref parent-child-attr id-attr index-attr] tx]
          [[:parented parent-lookup-ref parent-child-attr id-attr index-attr]])

        :sy/migrate-item-across-parented-series
        (let [[_op src dst parent-child-attr id-attr index-attr] tx]
          (distinct [[:parented src parent-child-attr id-attr index-attr]
                     [:parented dst parent-child-attr id-attr index-attr]]))

        :sy/detach-everywhere
        (let [[_op parent-child-attr id-attr index-attr] tx]
          [[:parented-any parent-child-attr id-attr index-attr]])

        (:sy/sequence :sy/if-values :sy/if-referrers) (carried)
        (:sy/compare-and-swap :sy/only-if-exists) (when guarded? (carried))
        nil))))

(defn- old-parented-any-target [target]
  (case (first target)
    :parented (let [[_ _p parent-child-attr id-attr index-attr] target]
                [:parented-any parent-child-attr id-attr index-attr])
    :parented-any target
    nil))

(defn- old-assert-safe-series-batch [tx-data]
  (let [guarded? (boolean (some old-holds-apply-time-op? tx-data))
        by-target (reduce
                   (fn [acc [tx-index tx]]
                     (reduce (fn [acc target]
                               (update acc target (fnil conj [])
                                       {:tx-index tx-index :op (first tx) :tx tx}))
                             acc
                             (old-series-targets tx guarded?)))
                   {}
                   (map-indexed vector tx-data))]
    (when-let [[target ops] (->> by-target
                                 (filter (fn [[_target ops]] (< 1 (count ops))))
                                 (first))]
      (throw (ex-info "Unsafe batched sy-datascript series operations"
                      {:type :sy-datascript/unsafe-series-batch :target target :ops ops})))
    (when-let [[target ops]
               (->> (keys by-target)
                    (filter (fn [target] (= :parented-any (first target))))
                    (sort-by pr-str)
                    (keep (fn [wildcard]
                            (let [ops (->> by-target
                                           (filter (fn [[target _ops]]
                                                     (= wildcard (old-parented-any-target target))))
                                           (mapcat second)
                                           (sort-by :tx-index)
                                           (reduce (fn [acc op]
                                                     (if (= (:tx-index (peek acc)) (:tx-index op))
                                                       acc
                                                       (conj acc op)))
                                                   []))]
                              (when (< 1 (count ops))
                                [wildcard ops]))))
                    (first))]
      (throw (ex-info "Unsafe batched sy-datascript series operations"
                      {:type :sy-datascript/unsafe-series-batch :target target :ops ops})))))

(defn- old-eval-ops-loop [db input-tx-data]
  (-> (loop [tx-data input-tx-data]
        (if (some sds/sy-op? tx-data)
          (do
            (old-assert-safe-series-batch tx-data)
            (recur (->> (map (partial sds/eval-tx db) tx-data)
                        (mapcat identity))))
          tx-data))
      (vec)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defn- rng
  "Park-Miller: exact in doubles, so clj and cljs draw alike."
  [seed]
  (volatile! (inc (mod seed 2147483646))))

(defn- draw! [r n]
  (let [x (mod (* 48271 @r) 2147483647)]
    (vreset! r x)
    (mod x n)))

(defn- pick! [r xs]
  (nth xs (draw! r (count xs))))

(defn- random-leaf [r]
  (let [p (pick! r ["p1" "p2"])
        c (pick! r ["c1" "c2" "c3" "d1" "d2"])
        pl [:parent/uuid p]
        c* (pick! r ["c1" "c2" "c3" "d1" "d2" "absent"])]
    (case (draw! r 24)
      22 [:sy/detach-everywhere :parent/child :child/uuid (pick! r [:j :k :zzz]) c*]
      23 [:sy/renumber-children pl :parent/child :child/uuid (pick! r [:k :zzz])]
      12 [:sy/new-item-in-series :a/uuid :i {:a/uuid (str "e" (draw! r 2))}]
      13 [:sy/reorder-item-in-series :a/uuid :i (pick! r ["a1" "a2" "a3"]) (draw! r 3)]
      14 [:sy/reorder-item-in-parented-series pl :parent/child :child/uuid :j c* (draw! r 3)]
      15 [:sy/delete-item-in-parented-series pl :parent/child :child/uuid :j c*]
      16 [:sy/insert-item-into-parented-series pl :parent/child :child/uuid :j c* (draw! r 3)]
      17 [:sy/remove-item-in-parented-series pl :parent/child :child/uuid :j c*]
      18 [:sy/add-time-in-seconds :stamp {:flag/uuid (str "t" (draw! r 2))}]
      19 [:db/add -1 :flag/uuid "explicit"]
      20 {:db/id "t1" :flag/uuid "explicit-map"}
      21 [:db/retract [:child/uuid c*] :data (draw! r 3)]
      0 flag
      1 {:flag/uuid (str "g" (draw! r 3)) :n (draw! r 5)}
      2 [:db/add [:child/uuid c] :data (draw! r 5)]
      3 (delete-a (pick! r ["a1" "a2" "a3"]))
      4 renumber-series
      5 (renumber-children p)
      6 (detach c)
      7 (new-child p (str "n" (draw! r 3)))
      8 (migrate c (pick! r ["p1" "p2"]) (pick! r ["p1" "p2"]) (draw! r 2))
      9 [:sy/retract-owned-content [:html/id] [c]]
      10 [:sy/retract-attr-of-children [:parent/uuid p] :parent/child :child/uuid :data]
      11 [:db.fn/retractEntity [:child/uuid c]])))

(defn- random-wrapper
  "[f n]: f wraps n txs in a guard or sequence that holds on the fixture,
  unless a draw of `fail-in` comes up 0."
  [r fail-in]
  (let [hold? (pos? (draw! r fail-in))]
    (case (draw! r 6)
      ;; add-time on a guard of 5 elements appends the time as a carried
      ;; tx: the output is a guard its carrier did not carry
      5 [(fn [[tx]] [:sy/add-time-in-seconds 5
                     [:sy/if-values [:a/uuid "a1"] :parent/child
                      (if hold? [] [[:a/uuid "a2"]]) tx]])
         1]
      0 [(fn [txs] (into [:sy/if-values [:parent/uuid "p2"] :parent/child
                          (if hold?
                            [[:child/uuid "d1"] [:child/uuid "d2"]]
                            [[:child/uuid "d1"]])]
                         txs))
         nil]
      1 [(fn [txs] (apply referrers-guard "c1" (if hold? ["p1"] ["p2"]) txs)) nil]
      2 [(fn [txs] (into [:sy/compare-and-swap [:a/uuid "a1"] :cas (if hold? 0 5)] txs)) nil]
      3 [(fn [[tx]] [:sy/only-if-exists :a/uuid (if hold? "a1" "zz") tx]) 1]
      4 [(fn [txs] (into [:sy/sequence] txs)) nil])))

(def ^:private ^:dynamic *leaf-pool*
  "The leaves drawn so far in this batch, or nil."
  nil)

(defn- leaf!
  "A new random leaf, or sometimes one drawn earlier in this batch, the same
  object: one op at several positions is several ops."
  [r]
  (let [pool *leaf-pool*]
    (if (and pool (seq @pool) (zero? (draw! r 5)))
      (pick! r @pool)
      (let [leaf (random-leaf r)]
        (when pool (vswap! pool conj leaf))
        leaf))))

(defn- random-tx [r depth]
  (if (or (<= depth 0) (zero? (draw! r 7)))
    (leaf! r)
    (let [[wrap n] (random-wrapper r 2)
          n (or n (pick! r [1 1 1 1 1 1 1 1 1 2 3]))]
      (wrap (vec (repeatedly n #(random-tx r (dec depth))))))))

(defn- random-chain
  "`depth` wrappers that mostly hold, one inside the other, some beside a leaf."
  [r depth]
  (loop [i 0
         tx (random-tx r 3)]
    (if (< i depth)
      (let [[wrap n] (random-wrapper r 20)]
        (recur (inc i)
               (wrap (if (or n (pos? (draw! r 4)))
                       [tx]
                       (pick! r [[tx (leaf! r)] [(leaf! r) tx]])))))
      tx)))

(defn- random-wide
  "A holding guard carrying 1 to 6 add-time ops, each emitting a guard (holding
  or failing) it did not carry, and a holding guard that keeps the pass
  guarded: one pass of several fresh ops with different carriers."
  [r]
  (into [:sy/if-values [:a/uuid "a1"] :parent/child []]
        (conj (vec (repeatedly (inc (draw! r 6))
                               #(vector :sy/add-time-in-seconds 5
                                        [:sy/if-values [:a/uuid "a1"] :parent/child
                                         (pick! r [[] [[:a/uuid "a2"]]])
                                         (random-tx r 2)])))
              [:sy/if-values [:a/uuid "a1"] :parent/child [] (leaf! r)])))

(defn- random-batch
  "1 to 3 txs, each nested at most 50 deep or wide in fresh ops; sometimes one
  of them again, the same object, at the end."
  [r]
  (binding [*leaf-pool* (volatile! [])]
    (let [depth (inc (draw! r 50))
          batch (vec (repeatedly (pick! r [1 1 1 2 3])
                                 #(case (draw! r 4)
                                    0 (random-chain r (- depth 3))
                                    1 (random-wide r)
                                    (random-tx r depth))))]
      (if (zero? (draw! r 4))
        (conj batch (pick! r batch))
        batch))))

(defn- outcome [f]
  (try
    {:ok (f)}
    (catch #?(:clj Exception :cljs :default) e
      {:throw [(type e) (ex-message e) (ex-data e)]})))

(def ^:private empty-queue
  #?(:clj clojure.lang.PersistentQueue/EMPTY
     :cljs (.-EMPTY cljs.core/PersistentQueue)))

(defn- as-input
  "`batch` as the i'th of a vector, list, lazy seq and queue."
  [i batch]
  (case (mod i 4)
    0 batch
    1 (apply list batch)
    2 (map identity batch)
    3 (into empty-queue batch)))

(def comparison-seeds [7 2026 48271])
(def comparison-batches 300)

(deftest eval-ops-loop-matches-old-loop-test
  ;; the oracle's nested sequences go through the old loop too
  (doseq [seed comparison-seeds
          :let [r (rng seed)]
          i (range comparison-batches)]
    (let [batch (as-input i (random-batch r))
          [expected actual]
          (binding [sds/*unix-timestamp* 1700000000]
            [(with-redefs [sds/eval-ops-loop old-eval-ops-loop]
               (outcome #(sds/eval-ops-loop fixture batch)))
             (outcome #(sds/eval-ops-loop fixture batch))])]
      (is (= expected actual) (str "seed " seed " batch " i)))))

(deftest failing-guard-carrying-conflict-test
  (let [failing (fn [& txs] (into [:sy/if-values [:a/uuid "a1"] :parent/child
                                   [[:a/uuid "a2"]]]
                                  txs))
        holding (fn [& txs] (into [:sy/if-values [:a/uuid "a1"] :parent/child []] txs))]
    (testing "a failing guard and a sibling on one series throw before it is evaluated"
      (is (= unsafe (ex-type #(sds/eval-ops-loop fixture [(failing (delete-a "a2"))
                                                          (delete-a "a3")])))))
    (testing "a lone guard's carried txs meet only once it passes"
      (is (= [] (sds/eval-ops-loop fixture [(failing (delete-a "a2") (delete-a "a3"))])))
      (is (= [] (sds/eval-ops-loop fixture [(holding (failing (delete-a "a2") (delete-a "a3")))])))
      (is (= unsafe (ex-type #(sds/eval-ops-loop fixture [(holding (delete-a "a2")
                                                                   (delete-a "a3"))])))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(def deep 10000)

(defn- nest
  "`deep` guards around `tx`, the innermost built by `innermost`, the rest by
  `outer`. Built in a loop: deep =, hash and pr-str would recurse."
  [outer innermost tx]
  (loop [i 1
         tx (innermost tx)]
    (if (< i deep)
      (recur (inc i) (outer tx))
      tx)))

(deftest deeply-nested-if-values-test
  (let [guard (fn [expected]
                (fn [tx] [:sy/if-values [:parent/uuid "p2"] :parent/child
                          (mapv (fn [c] [:child/uuid c]) expected) tx]))
        holds (guard ["d1" "d2"])]
    (testing "every guard holding"
      (is (flagged? (apply-tx fixture [(nest holds holds flag)]))))
    (testing "only the innermost failing"
      (is (= [] (sds/eval-ops-loop fixture [(nest holds (guard ["d1"]) flag)]))))))

(deftest deeply-nested-if-referrers-test
  (let [guard (fn [ps] (fn [tx] (referrers-guard "c1" ps tx)))
        holds (guard ["p1"])]
    (testing "every guard holding"
      (is (flagged? (apply-tx fixture [(nest holds holds flag)]))))
    (testing "only the innermost failing"
      (is (= [] (sds/eval-ops-loop fixture [(nest holds (guard ["p2"]) flag)]))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defn- chain
  "`n` wrappers around `tx`, (f i tx) the i'th from the inside. A loop: deep
  =, hash and pr-str would recurse."
  [n f tx]
  (loop [i 0
         tx tx]
    (if (< i n)
      (recur (inc i) (f i tx))
      tx)))

(defn- holding-guard
  "Guard kind (mod `kind` 4) holding on the fixture around `tx`."
  [kind tx]
  (case (mod kind 4)
    0 [:sy/if-values [:parent/uuid "p2"] :parent/child
       [[:child/uuid "d1"] [:child/uuid "d2"]] tx]
    1 (referrers-guard "c1" ["p1"] tx)
    2 [:sy/compare-and-swap [:a/uuid "a1"] :cas 0 tx]
    3 [:sy/only-if-exists :a/uuid "a1" tx]))

(deftest sequence-around-deep-guards-test
  (testing "one sequence around 12,000 holding if-values"
    (is (flagged? (apply-tx fixture [[:sy/sequence (chain 12000 (fn [_ tx] (holding-guard 0 tx)) flag)]]))))
  (testing "one sequence around 12,000 guards of the four types in turn"
    (is (flagged? (apply-tx fixture [[:sy/sequence (chain 12000 holding-guard flag)]]))))
  (testing "a tempid under 12,000 guards in a sequence still throws"
    (is (= :sy-datascript/tempid-in-sequence
           (ex-type #(sds/with fixture [[:sy/sequence
                                         (chain 12000 holding-guard
                                                [:db/add -1 :flag/uuid "x"])]]))))))

(defn- hold [& txs]
  (into [:sy/if-values [:a/uuid "a1"] :parent/child []] txs))

(defn- renumber-chain
  "`n` holding guards, each carrying a renumber of its own parent (none
  exists but p1 and p2) and the next guard."
  [n prefix]
  (chain n (fn [i tx] (hold (renumber-children (str prefix i)) tx)) flag))

(defn- failing-outer [tx]
  [:sy/if-values [:a/uuid "a1"] :parent/child [[:a/uuid "a2"]] tx])

(defn- now-ms []
  #?(:clj (System/currentTimeMillis)
     :cljs (js/Date.now)))

(defn- merged-count
  "Targets copied into claim sets while evaluating `batch`."
  [batch]
  (let [merged (volatile! 0)
        merge-claims @#'sds/merge-claims]
    (with-redefs [sds/merge-claims
                  (fn [claims]
                    (let [sizes (map (comp count first) claims)]
                      (vswap! merged + (- (reduce + 0 sizes) (reduce max 0 sizes))))
                    (merge-claims claims))]
      (sds/eval-ops-loop fixture batch))
    @merged))

(deftest deep-series-check-linear-test
  (testing "the review's shape, 2,000 renumbers under one failing guard, within 10 s"
    (let [start (now-ms)]
      (is (= [] (sds/eval-ops-loop fixture [(failing-outer (renumber-chain 2000 "p"))])))
      (is (< (- (now-ms) start) 10000))))
  (testing "targets copied grow linearly from 1,000 to 2,000"
    (doseq [shape [(fn [n] [(failing-outer (renumber-chain n "p")) renumber-series])
                   (fn [n] [(renumber-chain n "p")])
                   (fn [n] [(renumber-chain n "q") (renumber-chain n "r")])]]
      (let [at-1000 (merged-count (shape 1000))
            at-2000 (merged-count (shape 2000))]
        (is (< 0 at-1000))
        (is (<= at-2000 (+ 10 (* 2 at-1000))) (str at-1000 " then " at-2000)))))
  (testing "a series shared deep in two chains still throws"
    (is (= unsafe (ex-type #(sds/eval-ops-loop
                             fixture
                             [(failing-outer (chain 2000 (fn [_ tx] (hold tx)) (delete-a "a2")))
                              (delete-a "a3")]))))
    (is (= unsafe (ex-type #(sds/eval-ops-loop
                             fixture
                             [(hold (renumber-chain 2000 "q")
                                    (chain 2000 (fn [_ tx] (hold tx)) (renumber-children "q7")))]))))))

(deftest plain-txs-evaluated-once-test
  (let [n 2000
        tx (chain n (fn [i tx] (hold [:db/add [:a/uuid "a1"] :probe/value (- (dec n) i)] tx)) flag)
        calls (volatile! 0)
        eval-tx sds/eval-tx
        result (with-redefs [sds/eval-tx (fn [db tx] (vswap! calls inc) (eval-tx db tx))]
                 (sds/eval-ops-loop fixture [tx]))]
    (is (= n @calls))
    (is (= (inc n) (count result)))
    (is (= (with-redefs [old-assert-safe-series-batch (fn [_] nil)]
             (old-eval-ops-loop fixture [tx]))
           result)
        "the old loop, its check (which overflows at this depth) left out")))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defn- old-outcome
  "The outcome of `batch` on the loop and check before deep nesting."
  [batch]
  (with-redefs [sds/eval-ops-loop old-eval-ops-loop]
    (outcome #(sds/eval-ops-loop fixture batch))))

(deftest reused-op-occurrences-test
  (doseq [[label batch]
          [["one renumber op twice" (let [op [:sy/renumber-series :a/uuid :i]] [op op])]
           ["one delete op twice" (let [op (delete-a "a2")] [op op])]
           ["one delete op twice under one holding guard"
            (let [op (delete-a "a2")] [(hold op op)])]
           ["one guard twice" (let [op (hold (delete-a "a2"))] [op op])]]]
    (testing label
      (let [actual (outcome #(sds/with fixture batch))]
        (is (= unsafe (:type (nth (:throw actual) 2))))
        (is (= (old-outcome batch) (outcome #(sds/eval-ops-loop fixture batch))))
        (is (= (outcome #(sds/eval-ops-loop fixture (edn/read-string (pr-str batch))))
               (outcome #(sds/eval-ops-loop fixture batch)))
            "as two separately allocated equal ops")))))

(deftest tempid-scan-stops-at-first-test
  (let [late {:parent/child (lazy-seq (throw (ex-info "ref stream failed" {:type :later-ref})))}
        tx (apply hold (concat [[:db/add -1 :flag/uuid "explicit"]]
                               (repeat 64 flag)
                               [late]))
        data (try
               (sds/eval-ops-loop fixture [[:sy/sequence tx]])
               nil
               (catch #?(:clj Exception :cljs :default) e
                 (ex-data e)))]
    (is (= :sy-datascript/tempid-in-sequence (:type data)))
    (is (= -1 (:tempid data)))))

(defn- balanced
  "A tree of holding guards, two children each, over `n` renumbers of
  distinct parents."
  [n]
  (loop [level (mapv #(renumber-children (str "p" %)) (range n))]
    (if (= 1 (count level))
      (first level)
      (recur (mapv (fn [[left right]] (hold left right)) (partition 2 level))))))

(deftest balanced-tree-copies-test
  ;; small-to-large merging copies (n / 2) log2(n) targets for n balanced
  ;; leaves; at most n log2(n) keeps a regression to quadratic visible
  (doseq [[n log2] [[1024 10] [2048 11] [4096 12]]]
    (let [batch [(failing-outer (balanced n)) (renumber-children "outside")]]
      (is (<= (merged-count batch) (* n log2)) (str n " leaves"))
      (is (= [] (sds/eval-ops-loop fixture batch))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defn- target-visits
  "Calls of parented-any-target while running `f`."
  [f]
  (let [visits (volatile! 0)
        parented-any-target @#'sds/parented-any-target]
    (with-redefs [sds/parented-any-target (fn [target]
                                            (vswap! visits inc)
                                            (parented-any-target target))]
      (f))
    @visits))

(defn- wildcard-batch
  "A failing guard over `n` detaches with distinct index attrs and one more
  on :zzz, beside a renumber that conflicts with the :zzz one only."
  [n]
  (let [detach (fn [index-attr]
                 [:sy/detach-everywhere :parent/child :child/uuid index-attr "c1"])]
    [(failing-outer (apply hold (concat (map #(detach (keyword (str "i" %))) (range n))
                                        [(detach :zzz)])))
     [:sy/renumber-children [:parent/uuid "p1"] :parent/child :child/uuid :zzz]]))

(deftest wildcard-fallback-linear-test
  (doseq [[n log2] [[128 7] [256 8] [512 9]]]
    (let [batch (wildcard-batch n)
          actual (volatile! nil)
          visits (target-visits #(vreset! actual (outcome (fn [] (sds/eval-ops-loop fixture batch)))))]
      (is (<= visits (* n log2)) (str n " wildcards: " visits " visits"))
      (is (= [:parented-any :parent/child :child/uuid :zzz] (:target (nth (:throw @actual) 2))))
      (is (= (old-outcome batch) @actual)))))

(defn- fresh-batch
  "One sequence holding two `n`-deep renumber chains and an `n`-deep chain
  whose every level emits, through add-time, a failing guard it did not
  carry."
  [n]
  (let [fresh (chain n (fn [_ tx]
                         (hold [:sy/add-time-in-seconds 5
                                (failing-outer (renumber-children "synthetic"))]
                               tx))
                     flag)]
    [[:sy/sequence (hold (renumber-chain n "q") (renumber-chain n "r") fresh)]]))

(deftest fresh-guard-check-linear-test
  ;; the input holds m = 3n series ops: n renumbers in each chain and one
  ;; under each emitted guard
  (binding [sds/*unix-timestamp* 1700000000]
    (doseq [[n log2-m] [[128 8.585] [256 9.585] [512 10.585]]]
      (let [batch (fresh-batch n)
            actual (volatile! nil)
            visits (target-visits #(vreset! actual (outcome (fn [] (sds/eval-ops-loop fixture batch)))))]
        (is (<= visits (* 3 n log2-m)) (str "depth " n ": " visits " visits"))
        (is (= 2 (count (:ok @actual))) "the two chains' flags")
        (when (= 128 n)
          ;; the old loop is quadratic here: compare at the smallest depth
          (is (= (old-outcome batch) @actual)))))))

(defn- wide-fresh-batch
  "One holding guard carrying `n` add-time ops, each emitting a failing guard
  over a renumber of its own parent, beside a holding guard that keeps the
  pass guarded: the next pass holds `n` fresh ops of different carriers."
  [n]
  (let [ops (mapv (fn [i]
                    [:sy/add-time-in-seconds 5
                     (failing-outer (renumber-children (str "fresh" i)))])
                  (range n))]
    [(apply hold (conj ops (hold flag)))]))

(deftest wide-fresh-check-linear-test
  ;; the input holds m = n series ops, one renumber per add-time op
  (binding [sds/*unix-timestamp* 1700000000]
    (doseq [[n log2] [[128 7] [256 8] [512 9]]]
      (let [batch (wide-fresh-batch n)
            actual (volatile! nil)
            visits (target-visits #(vreset! actual (outcome (fn [] (sds/eval-ops-loop fixture batch)))))]
        (is (<= visits (* n log2)) (str n " fresh ops: " visits " visits"))
        (is (= (old-outcome batch) @actual))))))
