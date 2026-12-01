(ns test.apply-time-series
  (:require
   [clojure.test :as t :refer [is deftest testing]]
   [datascript.core :as ds]
   [sy-datascript.apply-time-series :as ats]
   [sy-datascript.core :as sds :refer [transact!]]))

(def schema
  {:parent/uuid {:db/unique :db.unique/identity}
   :parent/child {:db/valueType :db.type/ref
                  :db/cardinality :db.cardinality/many}
   :child/uuid {:db/unique :db.unique/identity}
   ;; a ref-valued child id: the child is named by its target
   :child/ref {:db/valueType :db.type/ref
               :db/unique :db.unique/identity}
   :target/name {:db/unique :db.unique/identity}
   ;; a target named only by its aliases: a many-valued unique ref to leaves
   :target/alias {:db/valueType :db.type/ref
                  :db/unique :db.unique/identity
                  :db/cardinality :db.cardinality/many}
   :leaf/name {:db/unique :db.unique/identity}})

;; every fixture entity holds exactly one of these; :parent/name and :child/tag
;; are not unique, so such entities have no lookup ref
(def identity-attrs [:parent/uuid :parent/name :child/uuid :child/ref :child/tag
                     :target/name :target/alias :leaf/name])

(def child-id-attrs #{:child/uuid :child/ref})

(defn attr-value
  [db e attr]
  (:v (first (ds/datoms db :eavt e attr))))

(defn identity-of
  "[attr value] naming e; a :child/ref value as its target's identity, and a
  target's :target/alias as the set of its leaves' identities"
  [db e]
  (some (fn [a]
          (if (= :target/alias a)
            (when-let [datoms (seq (ds/datoms db :eavt e a))]
              [a (set (map #(identity-of db (:v %)) datoms))])
            (when-some [v (attr-value db e a)]
              [a (if (= :child/ref a) (identity-of db v) v)])))
        identity-attrs))

(defn eid-of
  "the entity holding [a v]; a vector v is an identity, resolved first"
  [db [a v]]
  (when-some [v (if (vector? v) (eid-of db v) v)]
    (some (fn [d] (when (= v (:v d)) (:e d))) (ds/datoms db :aevt a))))

(defn db-value
  "the db by value: identity -> set of [attr value], refs as identities"
  [db]
  (->> (ds/datoms db :eavt)
       (group-by :e)
       (map (fn [[e datoms]]
              [(identity-of db e)
               (->> datoms
                    (map (fn [d]
                           [(:a d) (if (#{:parent/child :child/ref :target/alias} (:a d))
                                     (identity-of db (:v d))
                                     (:v d))]))
                    (set))]))
       (into {})))

(defn normalize
  "replaces an entity id in entity position by that entity's identity, and the
  target id in a [:child/ref id] lookup ref by the target's identity"
  [db expansion]
  (let [ref-lookup (fn [x]
                     (if (and (vector? x) (= :child/ref (first x)) (number? (second x)))
                       [:child/ref (identity-of db (second x))]
                       x))]
    (mapv (fn [[op e & more]]
            (into [op (if (number? e) (identity-of db e) (ref-lookup e))]
                  (map ref-lookup more)))
          expansion)))

(defn children-indexes
  [db p]
  (->> (ds/datoms db :eavt p :parent/child)
       (keep (fn [d]
               (when (some #(some? (attr-value db (:v d) %)) child-id-attrs)
                 (attr-value db (:v d) :i))))
       (sort)))

(defn parents-of
  [db e]
  (ds/q '[:find [?p ...] :in $ ?c :where [?p :parent/child ?c]] db e))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; named cases

;; p1 holds a(:i 2) b(:i 0) c(no :i) d(:i 0) and g (no :child/uuid, :i 0);
;; p2 holds a and e(:i 5); f(:i 1) has no parent
(defn small-db
  []
  (ds/db-with
   (ds/empty-db schema)
   [{:child/uuid "a" :i 2}
    {:child/uuid "b" :i 0}
    {:child/uuid "c"}
    {:child/uuid "d" :i 0}
    {:child/uuid "e" :i 5}
    {:child/uuid "f" :i 1}
    {:db/id -1 :child/tag "g" :i 0}
    {:parent/uuid "p1"
     :parent/child [[:child/uuid "a"] [:child/uuid "b"] [:child/uuid "c"]
                    [:child/uuid "d"] -1]}
    {:parent/uuid "p2"
     :parent/child [[:child/uuid "a"] [:child/uuid "e"]]}]))

(deftest detach-everywhere-expansion-test
  (let [db (small-db)]
    (is (= [[:db.fn/retractAttribute [:child/uuid "a"] :i]
            [:db/retract [:parent/uuid "p1"] :parent/child [:child/uuid "a"]]
            [:db/add [:child/uuid "b"] :i 0]
            [:db/add [:child/uuid "d"] :i 1]
            [:db/add [:child/uuid "c"] :i 2]
            [:db/retract [:parent/uuid "p2"] :parent/child [:child/uuid "a"]]
            [:db/add [:child/uuid "e"] :i 0]]
           (ats/detach-everywhere
            db [:sy/detach-everywhere :parent/child :child/uuid :i "a"])))
    (is (= [[:db.fn/retractAttribute [:child/uuid "f"] :i]]
           (ats/detach-everywhere
            db [:sy/detach-everywhere :parent/child :child/uuid :i "f"])))
    (is (= []
           (ats/detach-everywhere
            db [:sy/detach-everywhere :parent/child :child/uuid :i "missing"])))))

(deftest renumber-series-expansion-test
  (is (= [[:db/add [:child/uuid "b"] :i 0]
          [:db/add [:child/uuid "d"] :i 1]
          [:db/add [:child/uuid "f"] :i 2]
          [:db/add [:child/uuid "a"] :i 3]
          [:db/add [:child/uuid "e"] :i 4]]
         (ats/renumber-series (small-db) [:sy/renumber-series :child/uuid :i])))
  (is (= []
         (ats/renumber-series (ds/empty-db schema)
                              [:sy/renumber-series :child/uuid :i]))))

(deftest renumber-children-expansion-test
  (let [db (small-db)]
    (is (= [[:db/add [:child/uuid "b"] :i 0]
            [:db/add [:child/uuid "d"] :i 1]
            [:db/add [:child/uuid "a"] :i 2]
            [:db/add [:child/uuid "c"] :i 3]]
           (ats/renumber-children
            db [:sy/renumber-children [:parent/uuid "p1"] :parent/child :child/uuid :i])))
    (is (= []
           (ats/renumber-children
            db [:sy/renumber-children [:parent/uuid "missing"]
                :parent/child :child/uuid :i])))))

(deftest retract-attr-of-children-expansion-test
  (let [db (small-db)]
    (is (= [[:db.fn/retractAttribute [:child/uuid "a"] :i]
            [:db.fn/retractAttribute [:child/uuid "b"] :i]
            [:db.fn/retractAttribute [:child/uuid "c"] :i]
            [:db.fn/retractAttribute [:child/uuid "d"] :i]]
           (ats/retract-attr-of-children
            db [:sy/retract-attr-of-children [:parent/uuid "p1"]
                :parent/child :child/uuid :i])))
    (is (= []
           (ats/retract-attr-of-children
            db [:sy/retract-attr-of-children [:parent/uuid "missing"]
                :parent/child :child/uuid :i])))))

(deftest detach-after-unseen-move-test
  ;; an author saw a in p1 and saved a detach; before it applies another
  ;; author moves a to p2
  (let [*db (ds/create-conn schema)]
    (ds/transact! *db [{:child/uuid "a" :i 0}
                       {:child/uuid "b" :i 1}
                       {:child/uuid "c" :i 2}
                       {:child/uuid "d" :i 0}
                       {:child/uuid "e" :i 1}
                       {:parent/uuid "p1"
                        :parent/child [[:child/uuid "a"] [:child/uuid "b"]
                                       [:child/uuid "c"]]}
                       {:parent/uuid "p2"
                        :parent/child [[:child/uuid "d"] [:child/uuid "e"]]}])
    (transact! *db [[:sy/migrate-item-across-parented-series
                     [:parent/uuid "p1"] [:parent/uuid "p2"] :parent/child
                     :child/uuid :i "a" 2]])
    (let [expansion (ats/detach-everywhere
                     @*db [:sy/detach-everywhere :parent/child :child/uuid :i "a"])
          _ (ds/transact! *db expansion)
          db @*db
          index-of (fn [id] (attr-value db (ds/entid db [:child/uuid id]) :i))]
      (is (= [[:db.fn/retractAttribute [:child/uuid "a"] :i]
              [:db/retract [:parent/uuid "p2"] :parent/child [:child/uuid "a"]]
              [:db/add [:child/uuid "d"] :i 0]
              [:db/add [:child/uuid "e"] :i 1]]
             expansion))
      (is (= [0 1] (children-indexes db (ds/entid db [:parent/uuid "p1"]))))
      (is (= [0 1] (children-indexes db (ds/entid db [:parent/uuid "p2"]))))
      (is (= [0 1 0 1] (mapv index-of ["b" "c" "d" "e"])))
      (is (nil? (index-of "a")))
      (is (empty? (parents-of db (ds/entid db [:child/uuid "a"])))))))

(deftest detach-uuid-parent-order-test
  ;; uuids order by their string on clj and cljs alike, also inside lookup
  ;; refs; clj's native order (signed longs) would put 8000... first
  (let [lo #uuid "00000000-0000-0000-0000-000000000001"
        hi #uuid "80000000-0000-0000-0000-000000000001"
        db (ds/db-with
            (ds/empty-db schema)
            [{:child/uuid "x" :i 0}
             {:child/uuid "y" :i 1}
             {:child/uuid "z" :i 1}
             {:parent/uuid hi
              :parent/child [[:child/uuid "x"] [:child/uuid "y"]]}
             {:parent/uuid lo
              :parent/child [[:child/uuid "x"] [:child/uuid "z"]]}])]
    (is (= [[:db.fn/retractAttribute [:child/uuid "x"] :i]
            [:db/retract [:parent/uuid lo] :parent/child [:child/uuid "x"]]
            [:db/add [:child/uuid "z"] :i 0]
            [:db/retract [:parent/uuid hi] :parent/child [:child/uuid "x"]]
            [:db/add [:child/uuid "y"] :i 0]]
           (ats/detach-everywhere
            db [:sy/detach-everywhere :parent/child :child/uuid :i "x"])))))

(deftest detach-tied-parent-keys-test
  ;; two parents with no lookup ref, the same sole child and no scalar attrs
  ;; differ only by the lookup refs of their :parent/group targets
  (let [group-schema (assoc schema
                            :group/id {:db/unique :db.unique/identity}
                            :parent/group {:db/valueType :db.type/ref})
        build (fn [groups]
                (let [db (ds/db-with (ds/empty-db group-schema)
                                     (into [{:child/uuid "x" :i 0}]
                                           (map (fn [g] {:group/id g}) groups)))]
                  (ds/db-with db (mapv (fn [g]
                                         {:parent/group [:group/id g]
                                          :parent/child [[:child/uuid "x"]]})
                                       groups))))
        emitted-groups (fn [db]
                         (->> (ats/detach-everywhere
                               db [:sy/detach-everywhere
                                   :parent/child :child/uuid :i "x"])
                              (filter #(= :db/retract (first %)))
                              (mapv (fn [[_op p]]
                                      (attr-value db (attr-value db p :parent/group)
                                                  :group/id)))))]
    (is (= ["A" "B"] (emitted-groups (build ["A" "B"]))))
    (is (= ["A" "B"] (emitted-groups (build ["B" "A"]))))))

(deftest detach-shared-surviving-child-test
  ;; outside detach-everywhere's precondition: s survives in p1 and p2, so it
  ;; has one :i for two series. parents go in value order and p2's index wins,
  ;; leaving p1 with two children at 0
  (let [*db (ds/create-conn schema)]
    (ds/transact! *db [{:child/uuid "x" :i 0}
                       {:child/uuid "t" :i 2}
                       {:child/uuid "s" :i 3}
                       {:parent/uuid "p1"
                        :parent/child [[:child/uuid "x"] [:child/uuid "t"]
                                       [:child/uuid "s"]]}
                       {:parent/uuid "p2"
                        :parent/child [[:child/uuid "x"] [:child/uuid "s"]]}])
    (let [expansion (ats/detach-everywhere
                     @*db [:sy/detach-everywhere :parent/child :child/uuid :i "x"])]
      (is (= [[:db.fn/retractAttribute [:child/uuid "x"] :i]
              [:db/retract [:parent/uuid "p1"] :parent/child [:child/uuid "x"]]
              [:db/add [:child/uuid "t"] :i 0]
              [:db/add [:child/uuid "s"] :i 1]
              [:db/retract [:parent/uuid "p2"] :parent/child [:child/uuid "x"]]
              [:db/add [:child/uuid "s"] :i 0]]
             expansion))
      (ds/transact! *db expansion)
      (is (= [0 0] (children-indexes @*db (ds/entid @*db [:parent/uuid "p1"]))))
      (is (= [0] (children-indexes @*db (ds/entid @*db [:parent/uuid "p2"])))))))

(deftest detach-unvisited-holder-test
  ;; outside detach-everywhere's precondition: s survives in p1, which holds
  ;; x, and in p2, which does not, so p2 is not visited. renumbering p1 moves
  ;; s to 0 and leaves p2 with two children at 0
  (let [*db (ds/create-conn schema)]
    (ds/transact! *db [{:child/uuid "x" :i 0}
                       {:child/uuid "t" :i 0}
                       {:child/uuid "s" :i 1}
                       {:parent/uuid "p1"
                        :parent/child [[:child/uuid "x"] [:child/uuid "s"]]}
                       {:parent/uuid "p2"
                        :parent/child [[:child/uuid "t"] [:child/uuid "s"]]}])
    (let [expansion (ats/detach-everywhere
                     @*db [:sy/detach-everywhere :parent/child :child/uuid :i "x"])]
      (is (= [[:db.fn/retractAttribute [:child/uuid "x"] :i]
              [:db/retract [:parent/uuid "p1"] :parent/child [:child/uuid "x"]]
              [:db/add [:child/uuid "s"] :i 0]]
             expansion))
      (ds/transact! *db expansion)
      (is (= [0] (children-indexes @*db (ds/entid @*db [:parent/uuid "p1"]))))
      (is (= [0 0] (children-indexes @*db (ds/entid @*db [:parent/uuid "p2"])))))))

(deftest detach-ref-identity-parent-order-test
  ;; two parents with no lookup ref and the same sole child x differ only by
  ;; :parent/group; each group is named only by the unique ref :group/link to
  ;; a target A or B. the order follows the targets' ids, not their entity ids
  (let [ref-schema (assoc schema
                          :target/id {:db/unique :db.unique/identity}
                          :group/link {:db/valueType :db.type/ref
                                       :db/unique :db.unique/identity}
                          :parent/group {:db/valueType :db.type/ref})
        build (fn [target-order]
                (let [db (ds/db-with (ds/empty-db ref-schema)
                                     (into [{:child/uuid "x" :i 0}]
                                           (map (fn [t] {:target/id t}) target-order)))
                      db (ds/db-with db (mapv (fn [t] {:group/link [:target/id t]})
                                              ["A" "B"]))]
                  (ds/db-with db (mapv (fn [t]
                                         {:parent/group [:group/link [:target/id t]]
                                          :parent/child [[:child/uuid "x"]]})
                                       ["A" "B"]))))
        target-of (fn [db p]
                    (->> (attr-value db p :parent/group)
                         (#(attr-value db % :group/link))
                         (#(attr-value db % :target/id))))
        emitted (fn [db]
                  (->> (ats/detach-everywhere
                        db [:sy/detach-everywhere :parent/child :child/uuid :i "x"])
                       (filter #(= :db/retract (first %)))
                       (mapv (fn [[_op p]] (target-of db p)))))]
    (is (= ["A" "B"] (emitted (build ["A" "B"]))))
    (is (= ["A" "B"] (emitted (build ["B" "A"]))))))

;; a ref-valued child id orders by its target's value, not the target's
;; entity id: X at 0, A and B tied at 7, the targets A and B allocated in
;; either order
(deftest ref-valued-child-id-order-test
  (let [schema {:parent/uuid {:db/unique :db.unique/identity}
                :parent/child {:db/valueType :db.type/ref
                               :db/cardinality :db.cardinality/many}
                :target/id {:db/unique :db.unique/identity}
                :child/id {:db/valueType :db.type/ref
                           :db/unique :db.unique/identity}}
        build (fn [target-order]
                (-> (ds/empty-db schema)
                    (ds/db-with (mapv (fn [t] {:target/id t}) target-order))
                    (ds/db-with [{:target/id "X"}])
                    (ds/db-with [{:child/id [:target/id "X"] :i 0}
                                 {:child/id [:target/id "A"] :i 7}
                                 {:child/id [:target/id "B"] :i 7}])
                    (ds/db-with [{:parent/uuid "P"
                                  :parent/child [[:child/id [:target/id "X"]]
                                                 [:child/id [:target/id "A"]]
                                                 [:child/id [:target/id "B"]]]}])))
        indexes (fn [db]
                  (->> (ds/q '[:find ?tid ?i
                               :where
                               [?p :parent/uuid "P"]
                               [?p :parent/child ?c]
                               [?c :child/id ?t]
                               [?t :target/id ?tid]
                               [?c :i ?i]]
                             db)
                       (sort-by second)
                       (vec)))
        detach (fn [db]
                 (ds/db-with db (ats/detach-everywhere
                                 db [:sy/detach-everywhere :parent/child :child/id :i
                                     (ds/entid db [:target/id "X"])])))
        renumber (fn [db]
                   (let [db (ds/db-with db [[:db/retract [:parent/uuid "P"] :parent/child
                                             [:child/id (ds/entid db [:target/id "X"])]]])]
                     (ds/db-with db (ats/renumber-children
                                     db [:sy/renumber-children [:parent/uuid "P"]
                                         :parent/child :child/id :i]))))]
    (doseq [order [["A" "B"] ["B" "A"]]]
      (testing (str "targets allocated " order)
        (is (= [["A" 0] ["B" 1]] (indexes (detach (build order)))))
        (is (= [["A" 0] ["B" 1]] (indexes (renumber (build order)))))))))

(deftest multivalued-target-key-order-test
  ;; a target named by a many-valued unique ref sorts by its smallest alias
  ;; by value: {A, Z} before {M}, whatever order the leaves were allocated in
  (let [schema {:leaf/name {:db/unique :db.unique/identity}
                :target/tag {}
                :target/alias {:db/valueType :db.type/ref
                               :db/unique :db.unique/identity
                               :db/cardinality :db.cardinality/many}
                :child/id {:db/valueType :db.type/ref
                           :db/unique :db.unique/identity}
                :parent/id {:db/unique :db.unique/identity}
                :parent/children {:db/valueType :db.type/ref
                                  :db/cardinality :db.cardinality/many}}
        result (fn [leaf-order]
                 (let [db (ds/db-with (ds/empty-db schema)
                                      (mapv (fn [n] {:leaf/name n}) leaf-order))
                       leaf #(ds/entid db [:leaf/name %])
                       db (ds/db-with db [{:db/id -1 :target/tag "first"
                                           :target/alias [(leaf "A") (leaf "Z")]}
                                          {:db/id -2 :target/tag "second"
                                           :target/alias [(leaf "M")]}
                                          {:parent/id "P"
                                           :parent/children [{:child/id -1 :i 7}
                                                             {:child/id -2 :i 7}]}])
                       db-after (ds/db-with
                                 db (ats/renumber-children
                                     db [:sy/renumber-children [:parent/id "P"]
                                         :parent/children :child/id :i]))]
                   (->> (ds/q '[:find ?tag ?i
                                :where
                                [?c :child/id ?target]
                                [?target :target/tag ?tag]
                                [?c :i ?i]]
                              db-after)
                        (sort)
                        (vec))))]
    (is (= [["first" 0] ["second" 1]] (result ["A" "M" "Z"])))
    (is (= [["first" 0] ["second" 1]] (result ["Z" "M" "A"])))))

(deftest tuple-ref-child-id-order-test
  ;; a composite tuple id with a ref component orders by the target's value:
  ;; children sharing name "same" and index 7 sort A before B, whichever
  ;; target was allocated first
  (let [schema {:parent/uuid {:db/unique :db.unique/identity}
                :parent/child {:db/valueType :db.type/ref
                               :db/cardinality :db.cardinality/many}
                :target/id {:db/unique :db.unique/identity}
                :child/target {:db/valueType :db.type/ref}
                :child/name {}
                :child/tid {:db/valueType :db.type/tuple
                            :db/tupleAttrs [:child/target :child/name]
                            :db/unique :db.unique/identity}}
        build (fn [target-order]
                (let [db (ds/db-with (ds/empty-db schema)
                                     (mapv (fn [t] {:target/id t}) target-order))]
                  (ds/db-with db [{:db/id -1 :child/target [:target/id "A"]
                                   :child/name "same" :i 7}
                                  {:db/id -2 :child/target [:target/id "B"]
                                   :child/name "same" :i 7}
                                  {:parent/uuid "P" :parent/child [-1 -2]}])))
        targets (fn [db expansion]
                  (mapv (fn [[_op [_a [t _name]]]] (attr-value db t :target/id))
                        expansion))]
    (doseq [order [["B" "A"] ["A" "B"]]
            :let [db (build order)]]
      (testing (str "targets allocated " order)
        (is (= ["A" "B"]
               (targets db (ats/renumber-children
                            db [:sy/renumber-children [:parent/uuid "P"]
                                :parent/child :child/tid :i]))))
        (is (= ["A" "B"]
               (targets db (ats/renumber-series
                            db [:sy/renumber-series :child/tid :i]))))
        (is (= ["A" "B"]
               (targets db (ats/retract-attr-of-children
                            db [:sy/retract-attr-of-children [:parent/uuid "P"]
                                :parent/child :child/tid :i]))))
        (is (= [0 1]
               (mapv last (ats/renumber-children
                           db [:sy/renumber-children [:parent/uuid "P"]
                               :parent/child :child/tid :i]))))))))

;; a scalar child id with parents named by many-valued ref aliases: each
;; parent is named, and the parents ordered, by its alias whose target sorts
;; first by value (A of {A, Z}, then M), whatever order the leaves were
;; allocated in (Z, M, A here)
(deftest detach-scalar-id-alias-parents-expansion-test
  (let [schema {:leaf/name {:db/unique :db.unique/identity}
                :child/id {:db/unique :db.unique/identity}
                :parent/alias {:db/unique :db.unique/identity
                               :db/valueType :db.type/ref
                               :db/cardinality :db.cardinality/many}
                :parent/child {:db/valueType :db.type/ref
                               :db/cardinality :db.cardinality/many}}
        db (ds/db-with (ds/empty-db schema)
                       [{:leaf/name "Z"} {:leaf/name "M"} {:leaf/name "A"}
                        {:child/id "X" :i 0} {:child/id "U" :i 7} {:child/id "V" :i 7}])
        leaf #(ds/entid db [:leaf/name %])
        db (ds/db-with db [{:parent/alias [(leaf "A") (leaf "Z")]
                            :parent/child [[:child/id "X"] [:child/id "U"]]}
                           {:parent/alias [(leaf "M")]
                            :parent/child [[:child/id "X"] [:child/id "V"]]}])]
    (is (= [3 2] [(leaf "A") (leaf "M")]))
    (is (= [[:db.fn/retractAttribute [:child/id "X"] :i]
            [:db/retract [:parent/alias 3] :parent/child [:child/id "X"]]
            [:db/add [:child/id "U"] :i 0]
            [:db/retract [:parent/alias 2] :parent/child [:child/id "X"]]
            [:db/add [:child/id "V"] :i 0]]
           (ats/detach-everywhere db [:sy/detach-everywhere :parent/child :child/id :i "X"])))))

(defn- now-ms []
  #?(:clj (System/currentTimeMillis)
     :cljs (.now js/Date)))

;; layers of two entities, each pointing through its own many-valued unique ref
;; alias at both entities of the layer below: every path down reaches the same
;; targets, so a key computed once per path would cost 2^layers
(deftest shared-alias-targets-key-once-test
  (let [many-ref {:db/unique :db.unique/identity
                  :db/valueType :db.type/ref
                  :db/cardinality :db.cardinality/many}
        schema {:alias/left many-ref
                :alias/right many-ref
                :child/id {:db/unique :db.unique/identity
                           :db/valueType :db.type/ref}
                :leaf/name {:db/unique :db.unique/identity}}
        layers 20
        leaves (ds/with (ds/empty-db schema)
                        [{:db/id -1 :leaf/name "A"} {:db/id -2 :leaf/name "B"}])
        [db targets] (reduce (fn [[db targets] _]
                               (let [r (ds/with db [{:db/id -1 :alias/left targets}
                                                    {:db/id -2 :alias/right targets}])]
                                 [(:db-after r) (mapv (:tempids r) [-1 -2])]))
                             [(:db-after leaves) (mapv (:tempids leaves) [-1 -2])]
                             (range layers))
        db (ds/db-with db [{:child/id (first targets) :i 7}])
        start (now-ms)
        expansion (ats/renumber-series db [:sy/renumber-series :child/id :i])
        elapsed (- (now-ms) start)]
    (println "shared-alias-targets-key-once-test:" layers "layers," elapsed "ms")
    (is (= [[:db/add [:child/id (first targets)] :i 0]] expansion))
    (is (< elapsed 1000) (str elapsed " ms"))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; comparison: one logical db built in different orders gives one result

;; park-miller: every product stays below 2^53, so clj and cljs agree
(defn rng
  [seed]
  (atom (inc (mod seed 2147483646))))

(defn rand-int!
  [r n]
  (let [x (mod (* @r 48271) 2147483647)]
    (reset! r x)
    (mod x n)))

(defn shuffle!
  [r xs]
  (loop [v (vec xs)
         i (dec (count v))]
    (if (pos? i)
      (let [j (rand-int! r (inc i))]
        (recur (assoc v i (v j) j (v i)) (dec i)))
      v)))

(defn target-name
  "the c<k> name in a fixture target ident"
  [[_a v]]
  (if (vector? v) (second v) v))

(defn target-ident
  "the ident of the fixture's ref-id target named n"
  [{:keys [alias-ids?]} n]
  (if alias-ids?
    [:target/alias [:leaf/name n]]
    [:target/name n]))

(defn gen-fixture
  "parents (some with no lookup ref), children with missing, duplicate and
  gapped indexes, some with no id, each held by 0-3 parents. On every third
  seed the child id is the ref :child/ref to a :target/name target, so its
  order must come from the target's value, not its entity id. On every sixth
  seed the target is named only by :target/alias, a many-valued unique ref to
  leaves, and some targets get a second alias a<k> or z<k> that sorts before
  or after every c<k>."
  [seed]
  (let [r (rng seed)
        ref-ids? (zero? (mod seed 3))
        alias-ids? (zero? (mod seed 6))
        id-attr (if ref-ids? :child/ref :child/uuid)
        fixture-target-ident (if alias-ids?
                               (fn [n] [:target/alias [:leaf/name n]])
                               (fn [n] [:target/name n]))
        child-ident (fn [k]
                      (if ref-ids?
                        [:child/ref (fixture-target-ident (str "c" k))]
                        [:child/uuid (str "c" k)]))
        named-parents? (zero? (rand-int! r 4))
        n-parents (rand-int! r 4)
        n-children (rand-int! r 7)
        parents (mapv (fn [k]
                        (if named-parents?
                          [:parent/name (str "p" k)]
                          [:parent/uuid (str "p" k)]))
                      (range n-parents))
        children (mapv (fn [k]
                         (let [anonymous? (zero? (rand-int! r 8))
                               index (rand-int! r 6)
                               extra (when alias-ids? (rand-int! r 3))]
                           {:ident (if anonymous?
                                     [:child/tag (str "t" k)]
                                     (child-ident k))
                            :index (when (< index 5) index)
                            :aliases (into [(str "c" k)]
                                           (case extra
                                             1 [(str "a" k)]
                                             2 [(str "z" k)]
                                             []))}))
                       (range n-children))
        links (vec
               (mapcat (fn [{:keys [ident]}]
                         (let [n (min n-parents (rand-int! r 4))]
                           (map (fn [p] [p ident])
                                (take n (shuffle! r parents)))))
                       children))
        child-ids (->> children
                       (map :ident)
                       (filter #(child-id-attrs (first %)))
                       (map (fn [[_a v]] (if ref-ids? (target-name v) v)))
                       (into ["missing"]))
        parent-idents (conj parents [:parent/uuid "missing"])]
    {:seed seed
     :id-attr id-attr
     :ref-ids? ref-ids?
     :alias-ids? alias-ids?
     :parents parents
     :children children
     :links links
     :child-id (nth child-ids (rand-int! r (count child-ids)))
     :parent-ident (nth parent-idents (rand-int! r (count parent-idents)))}))

(defn build-db
  "the fixture inserted entity by entity, then link by link, in an order drawn
  from order-seed, so entity ids differ between orders; :child/ref targets
  (with an extra unused one) go first, in their own drawn order"
  [{:keys [parents children links ref-ids? alias-ids?]} order-seed]
  (let [r (rng order-seed)
        ref-children (cons {:aliases ["unused"]}
                           (filter (fn [{[a] :ident}] (= :child/ref a)) children))
        leaves (when alias-ids?
                 (for [{:keys [aliases]} ref-children
                       n aliases]
                   {:leaf/name n}))
        targets (when ref-ids?
                  (map (fn [{:keys [aliases]}]
                         (if alias-ids?
                           {:target/alias (mapv (fn [n] [:leaf/name n]) aliases)}
                           {:target/name (first aliases)}))
                       ref-children))
        entities (concat (map (fn [[a v]] {a v}) parents)
                         (map (fn [{[a v] :ident index :index}]
                                (cond-> {a v} index (assoc :i index)))
                              children))
        db (reduce (fn [db e] (ds/db-with db [e]))
                   (ds/empty-db schema)
                   (concat (shuffle! r leaves) (shuffle! r targets)
                           (shuffle! r entities)))]
    (reduce (fn [db [p c]]
              (ds/db-with db [[:db/add (eid-of db p) :parent/child (eid-of db c)]]))
            db
            (shuffle! r links))))

(defn fixture-ops
  [db {:keys [child-id parent-ident id-attr ref-ids?] :as fixture}]
  ;; a parent with no lookup ref is named by its entity id in this db, and so
  ;; is a :child/ref id's target (the "missing" one resolves to nil)
  (let [parent-ref (if (= :parent/uuid (first parent-ident))
                     parent-ident
                     (or (eid-of db parent-ident) [:parent/uuid "missing"]))
        id (if ref-ids? (eid-of db (target-ident fixture child-id)) child-id)]
    {:detach-everywhere
     [ats/detach-everywhere
      [:sy/detach-everywhere :parent/child id-attr :i id]]
     :renumber-series
     [ats/renumber-series [:sy/renumber-series id-attr :i]]
     :renumber-children
     [ats/renumber-children
      [:sy/renumber-children parent-ref :parent/child id-attr :i]]
     :retract-attr-of-children
     [ats/retract-attr-of-children
      [:sy/retract-attr-of-children parent-ref :parent/child id-attr :i]]}))

(defn run-op
  [fixture order-seed op-key]
  (let [db (build-db fixture order-seed)
        [f tx] (get (fixture-ops db fixture) op-key)
        expansion (f db tx)
        db-after (ds/db-with db expansion)]
    {:expansion (normalize db expansion)
     :db-after db-after
     :value (db-value db-after)}))

(defn check-invariant
  [{:keys [child-id parent-ident id-attr ref-ids?] :as fixture} op-key
   {:keys [db-after] :as run} msg]
  (case op-key
    :detach-everywhere
    (when-let [c (eid-of db-after [id-attr (if ref-ids? (target-ident fixture child-id) child-id)])]
      (is (nil? (attr-value db-after c :i)) msg)
      (is (empty? (parents-of db-after c)) msg)
      ;; the last former parent (the last :db/retract, in value order) always
      ;; ends contiguous: its writes are final for every child it holds. the
      ;; others do too when the precondition of detach-everywhere holds (no
      ;; surviving child of a former parent held by any other parent);
      ;; detach-shared-surviving-child-test and detach-unvisited-holder-test
      ;; pin the cases where it does not
      (let [child-ref [id-attr (if ref-ids? (target-ident fixture child-id) child-id)]
            former (filter (fn [[_p c]] (= child-ref c)) (:links fixture))
            former-set (set (map first former))
            holders (reduce (fn [m [p c]] (update m c (fnil conj #{}) p))
                            {}
                            (:links fixture))
            shared? (some (fn [[p c]]
                            (and (former-set p)
                                 (child-id-attrs (first c))
                                 (not= child-ref c)
                                 (< 1 (count (holders c)))))
                          (:links fixture))
            contiguous? (fn [p-e]
                          (= (range (count (children-indexes db-after p-e)))
                             (children-indexes db-after p-e)))
            last-parent (->> (:expansion run)
                             (filter #(= :db/retract (first %)))
                             (last)
                             (second))]
        (when last-parent
          (is (contiguous? (eid-of db-after last-parent)) msg))
        (when-not shared?
          (doseq [[p _c] former]
            (is (contiguous? (eid-of db-after p)) msg)))))

    :renumber-series
    (let [indexes (->> (ds/datoms db-after :aevt id-attr)
                       (keep #(attr-value db-after (:e %) :i))
                       (sort))]
      (is (= (range (count indexes)) indexes) msg))

    :renumber-children
    (when-let [p (eid-of db-after parent-ident)]
      (is (= (range (count (children-indexes db-after p)))
             (children-indexes db-after p))
          msg))

    :retract-attr-of-children
    (when-let [p (eid-of db-after parent-ident)]
      (is (empty? (children-indexes db-after p)) msg))))

(def comparison-seeds (range 1 201))

(deftest comparison-test
  (doseq [seed comparison-seeds
          :let [fixture (gen-fixture seed)]
          op-key [:detach-everywhere :renumber-series
                  :renumber-children :retract-attr-of-children]]
    (let [order-seeds [(+ (* seed 1000) 1) (+ (* seed 1000) 2) (+ (* seed 1000) 3)]
          [first-run & runs] (map #(run-op fixture % op-key) order-seeds)
          msg (str "seed " seed ", op " op-key ", order seeds " order-seeds)]
      (check-invariant fixture op-key first-run msg)
      (doseq [run runs]
        (is (= (:expansion first-run) (:expansion run)) msg)
        (is (= (:value first-run) (:value run)) msg)))))
