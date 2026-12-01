(ns test.apply-time-dispatch
  (:require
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
