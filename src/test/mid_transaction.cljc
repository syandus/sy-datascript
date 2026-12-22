(ns test.mid-transaction
  "since datascript 1.8 a transaction edits its indexes in place on the jvm, so
  a lazy seq over a db in the middle of a transaction throws when realized
  after a later edit. these tests fail if an op's output still reads the db"
  (:require
   [clojure.test :as t :refer [is deftest testing]]
   [datascript.core :as ds]
   [sy-datascript.core :as sds]))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(def schema
  {:parent/id {:db/unique :db.unique/identity}
   :parent/child {:db/valueType :db.type/ref
                  :db/cardinality :db.cardinality/many}
   :child/id {:db/unique :db.unique/identity}
   :html/id {:db/unique :db.unique/identity}
   :link/target {:db/valueType :db.type/ref}
   :link/id {:db/valueType :db.type/tuple
             :db/tupleAttrs [:link/target :link/kind]
             :db/unique :db.unique/identity}})

;; more datoms per index than one leaf of the sorted set holds (512)
(def child-count 600)

(defn- child-id [i]
  (str "c" i))

(def fixture
  "parent p holds c0 .. c599 with even indexes, q holds none; c0 to c2 own
  html content, and two links point to c0"
  (:db-after
   (ds/with (ds/empty-db schema)
            (-> [{:parent/id "p"} {:parent/id "q"}]
                (into (mapcat (fn [i]
                                [{:child/id (child-id i) :j (* 2 i) :data i}
                                 [:db/add [:parent/id "p"] :parent/child
                                  [:child/id (child-id i)]]]))
                      (range child-count))
                (into (map (fn [i] {:html/id [(child-id i) "title"]}))
                      (range 3))
                (into [{:link/target [:child/id "c0"] :link/kind "a"}
                       {:link/target [:child/id "c0"] :link/kind "b"}])))))

(defn- eav [db]
  (mapv (juxt :e :a :v) (ds/datoms db :eavt)))

(defn- eid [db ref]
  (ds/entid db ref))

(def edit-before
  "edits every index an op below reads, ahead of it in the same transaction"
  [[:db/add [:child/id "c5"] :j 9999]
   [:db/add [:child/id "c7"] :data "edited"]
   [:db/retractEntity [:child/id "c9"]]])

(def edit-after
  [[:db/add [:child/id "c11"] :j 7777]
   [:db/add [:child/id "c11"] :data "edited"]])

(defn- apply-time-op-cases [db]
  (let [marks (mapv (fn [i] [:db/add [:child/id (child-id i)] :data "mark"])
                    (range child-count))
        marks (into [] (remove #(= [:child/id "c9"] (second %))) marks)]
    [[:sy/renumber-series :child/id :j]
     [:sy/renumber-children [:parent/id "p"] :parent/child :child/id :j]
     [:sy/detach-everywhere :parent/child :child/id :j "c3"]
     [:sy/retract-attr-of-children [:parent/id "p"] :parent/child :child/id :data]
     [:sy/retract-owned-content [:html/id] ["c0" "c2"]]
     ;; a tuple attr whose first component is a ref
     [:sy/retract-owned-content [:link/id] [(eid db [:child/id "c0"])]]
     (into [:sy/if-values [:parent/id "q"] :parent/child []] marks)
     (into [:sy/if-referrers :parent/child [:child/id "c1"] [[:parent/id "p"]]] marks)]))

(deftest op-output-does-not-read-a-later-edited-db-test
  (doseq [op (apply-time-op-cases fixture)
          [label expand] [["eval-tx" sds/eval-tx]
                          ["eval-ops-loop" (fn [db op] (sds/eval-ops-loop db [op]))]]]
    (testing (str label " " (first op) " " (second op))
      (let [edited (:db-after (ds/with fixture edit-before))
            output (vec (expand edited op))
            expected (:db-after (ds/with edited (into output edit-after)))
            before (eav fixture)
            report (ds/with fixture
                            (-> edit-before
                                (conj [:db.fn/call expand op])
                                (into edit-after)))]
        (is (seq output))
        (is (= (eav expected) (eav (:db-after report))))
        (is (= before (eav fixture)))))))

(deftest lazy-value-over-the-db-test
  (testing "a caller's lazy value reads the db before the batch, whatever the batch edited first"
    (let [children (fn []
                     (map (fn [d] (:e d)) (ds/datoms fixture :aevt :data)))
          report (sds/with fixture
                           [[:db/add [:child/id "c5"] :data "edited"]
                            [:db/retractEntity [:child/id "c9"]]
                            {:parent/id "q" :parent/child (children)}])
          q (eid fixture [:parent/id "q"])]
      (is (= (set (children))
             (into #{} (map :v) (ds/datoms (:db-after report) :eavt q :parent/child)))))))

(deftest sequence-leaves-its-input-db-test
  (testing "each element edits its own copy: the input db, and seqs held over it, stay as they were"
    (let [held (map :v (ds/datoms fixture :aevt :j))
          before (eav fixture)
          txs [[:sy/detach-everywhere :parent/child :child/id :j "c3"]
               [:sy/renumber-series :child/id :j]
               [:sy/retract-owned-content [:html/id] ["c0"]]
               [:sy/if-referrers :parent/child [:child/id "c3"] []
                [:db/retractEntity [:child/id "c3"]]]]
          stepwise (reduce (fn [db tx] (:db-after (sds/with db [tx]))) fixture txs)
          in-sequence (:db-after (sds/with fixture [(into [:sy/sequence] txs)]))]
      (is (= (eav stepwise) (eav in-sequence)))
      (is (nil? (eid in-sequence [:child/id "c3"])))
      (is (= before (eav fixture)))
      (is (= (map #(* 2 %) (range child-count)) held)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; tuples

(deftest guards-refuse-tuple-lookups-with-ref-slots-test
  (testing "datascript 1.8 resolves lookup refs, idents and tempids in a tuple's
            ref slots; no guard may reach that through a lookup on a tuple attr"
    (let [c0 (eid fixture [:child/id "c0"])
          mark [:db/add [:child/id "c1"] :data "mark"]]
      (doseq [value [[c0 "a"] [[:child/id "c0"] "a"] [[:child/id "none"] "a"]
                     [:some/ident "a"] ["tempid" "a"] [-1 "a"] [nil "a"]
                     [c0 "a" "extra"] [c0]]]
        (testing (pr-str value)
          (is (= [] (sds/eval-tx fixture [:sy/if-values [:link/id value] :link/target
                                          [[:child/id "c0"]] mark])))
          (is (= [] (sds/eval-tx fixture [:sy/if-values [:parent/id "q"] :parent/child
                                          [[:link/id value]] mark])))
          (is (= :sy-datascript/unsupported-referrer-target
                 (try
                   (sds/eval-tx fixture [:sy/if-referrers :link/target [:link/id value]
                                         [] mark])
                   nil
                   (catch #?(:clj Exception :cljs :default) e
                     (:type (ex-data e)))))))))))

(deftest tuple-follows-its-components-inside-sequence-test
  (testing "the ops after a component's change see the new tuple, not the old one"
    (let [c0 (eid fixture [:child/id "c0"])
          c1 (eid fixture [:child/id "c1"])
          link (eid fixture [:link/id [c0 "a"]])
          links (fn [db] (mapv :v (ds/datoms db :aevt :link/id)))
          run (fn [owner]
                (links (:db-after
                        (sds/with fixture
                                  [[:sy/sequence
                                    [:db/add link :link/target [:child/id "c1"]]
                                    [:sy/retract-owned-content [:link/id] [owner]]]]))))]
      (is (= [[c0 "a"] [c0 "b"]] (links fixture)))
      (is (= [[c1 "a"]] (run c0)))
      (is (= [[c0 "b"]] (run c1))))))
