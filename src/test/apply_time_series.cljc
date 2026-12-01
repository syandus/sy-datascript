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
   :child/uuid {:db/unique :db.unique/identity}})

;; every fixture entity holds exactly one of these; :parent/name and :child/tag
;; are not unique, so such entities have no lookup ref
(def identity-attrs [:parent/uuid :parent/name :child/uuid :child/tag])

(defn attr-value
  [db e attr]
  (:v (first (ds/datoms db :eavt e attr))))

(defn identity-of
  [db e]
  (some (fn [a] (when-some [v (attr-value db e a)] [a v])) identity-attrs))

(defn eid-of
  [db [a v]]
  (some (fn [d] (when (= v (:v d)) (:e d))) (ds/datoms db :aevt a)))

(defn db-value
  "the db by value: identity -> set of [attr value], refs as identities"
  [db]
  (->> (ds/datoms db :eavt)
       (group-by :e)
       (map (fn [[e datoms]]
              [(identity-of db e)
               (->> datoms
                    (map (fn [d]
                           [(:a d) (if (= :parent/child (:a d))
                                     (identity-of db (:v d))
                                     (:v d))]))
                    (set))]))
       (into {})))

(defn normalize
  "replaces an entity id in entity position by that entity's identity"
  [db expansion]
  (mapv (fn [[op e & more :as tx]]
          (if (number? e)
            (into [op (identity-of db e)] more)
            tx))
        expansion))

(defn children-indexes
  [db p]
  (->> (ds/datoms db :eavt p :parent/child)
       (keep (fn [d]
               (when (some? (attr-value db (:v d) :child/uuid))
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

(defn gen-fixture
  "parents (some with no lookup ref), children with missing, duplicate and
  gapped indexes, some with no :child/uuid, each held by 0-3 parents"
  [seed]
  (let [r (rng seed)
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
                               index (rand-int! r 6)]
                           {:ident (if anonymous?
                                     [:child/tag (str "t" k)]
                                     [:child/uuid (str "c" k)])
                            :index (when (< index 5) index)}))
                       (range n-children))
        links (vec
               (mapcat (fn [{:keys [ident]}]
                         (let [n (min n-parents (rand-int! r 4))]
                           (map (fn [p] [p ident])
                                (take n (shuffle! r parents)))))
                       children))
        child-ids (->> children
                       (map :ident)
                       (filter #(= :child/uuid (first %)))
                       (map second)
                       (into ["missing"]))
        parent-idents (conj parents [:parent/uuid "missing"])]
    {:seed seed
     :parents parents
     :children children
     :links links
     :child-id (nth child-ids (rand-int! r (count child-ids)))
     :parent-ident (nth parent-idents (rand-int! r (count parent-idents)))}))

(defn build-db
  "the fixture inserted entity by entity, then link by link, in an order drawn
  from order-seed, so entity ids differ between orders"
  [{:keys [parents children links]} order-seed]
  (let [r (rng order-seed)
        entities (concat (map (fn [[a v]] {a v}) parents)
                         (map (fn [{[a v] :ident index :index}]
                                (cond-> {a v} index (assoc :i index)))
                              children))
        db (reduce (fn [db e] (ds/db-with db [e]))
                   (ds/empty-db schema)
                   (shuffle! r entities))]
    (reduce (fn [db [p c]]
              (ds/db-with db [[:db/add (eid-of db p) :parent/child (eid-of db c)]]))
            db
            (shuffle! r links))))

(defn fixture-ops
  [db {:keys [child-id parent-ident]}]
  ;; a parent with no lookup ref is named by its entity id in this db
  (let [parent-ref (if (= :parent/uuid (first parent-ident))
                     parent-ident
                     (or (eid-of db parent-ident) [:parent/uuid "missing"]))]
    {:detach-everywhere
     [ats/detach-everywhere
      [:sy/detach-everywhere :parent/child :child/uuid :i child-id]]
     :renumber-series
     [ats/renumber-series [:sy/renumber-series :child/uuid :i]]
     :renumber-children
     [ats/renumber-children
      [:sy/renumber-children parent-ref :parent/child :child/uuid :i]]
     :retract-attr-of-children
     [ats/retract-attr-of-children
      [:sy/retract-attr-of-children parent-ref :parent/child :child/uuid :i]]}))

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
  [{:keys [child-id parent-ident] :as fixture} op-key {:keys [db-after] :as run} msg]
  (case op-key
    :detach-everywhere
    (when-let [c (eid-of db-after [:child/uuid child-id])]
      (is (nil? (attr-value db-after c :i)) msg)
      (is (empty? (parents-of db-after c)) msg)
      ;; the last former parent (the last :db/retract, in value order) always
      ;; ends contiguous: its writes are final for every child it holds. the
      ;; others do too when the precondition of detach-everywhere holds (no
      ;; surviving child of a former parent held by any other parent);
      ;; detach-shared-surviving-child-test and detach-unvisited-holder-test
      ;; pin the cases where it does not
      (let [child-ref [:child/uuid child-id]
            former (filter (fn [[_p c]] (= child-ref c)) (:links fixture))
            former-set (set (map first former))
            holders (reduce (fn [m [p c]] (update m c (fnil conj #{}) p))
                            {}
                            (:links fixture))
            shared? (some (fn [[p c]]
                            (and (former-set p)
                                 (= :child/uuid (first c))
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
    (let [indexes (->> (ds/datoms db-after :aevt :child/uuid)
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
