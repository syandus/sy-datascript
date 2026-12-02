(ns test.apply-time-guards
  (:require
   #?(:clj [clojure.edn :as edn]
      :cljs [cljs.reader :as edn])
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
   :flag/uuid {:db/unique :db.unique/identity}
   ;; a unique tuple attr, which lookup refs in the guards must not use
   :node/tuple {:db/valueType :db.type/tuple
                :db/tupleAttrs [:node/uuid :flag/uuid]
                :db/unique :db.unique/identity}})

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
        deleted (set (take (rand-n rng 3) (shuffled rng nodes)))
        ;; refs stored as integral doubles, as a jvm writer may store them
        doubles (set (filter (fn [_] (= 0 (rand-n rng 3)))
                             (concat (for [[n p] parents] [n :node/parent p])
                                     (for [[n ls] links l (sort ls)] [n :node/links l]))))
        ;; a fractional value stored under a ref attr, naming no entity
        garbage (when (= 0 (rand-n rng 3))
                  {(pick rng nodes) (pick rng [:node/parent :node/links])})]
    {:content content
     :nodes nodes
     :parents parents
     :links links
     :deleted deleted
     :doubles doubles
     :garbage garbage}))

(def garbage-ref
  "A fractional ref value far above every entity id of a fixture."
  1000.5)

(defn- build-db
  "Inserts the fixture in an order drawn from `order-seed`: entities, then
  refs, then deletes, each a shuffled batch, so entity ids differ between
  orders."
  [{:keys [content nodes parents links deleted doubles garbage]} order-seed]
  (let [rng (make-rng order-seed)
        entity-txs (shuffled rng (concat content
                                         (map (fn [n] {:node/uuid n}) nodes)))
        db (apply-tx (ds/empty-db schema) entity-txs)
        ref (fn [n a target]
              (if (contains? doubles [n a target])
                (* 1.0 (ds/entid db [:node/uuid target]))
                [:node/uuid target]))
        ref-txs (shuffled rng (concat
                               (for [[n p] parents]
                                 [:db/add [:node/uuid n] :node/parent (ref n :node/parent p)])
                               (for [[n ls] links
                                     l ls]
                                 [:db/add [:node/uuid n] :node/links (ref n :node/links l)])))
        garbage-txs (for [[n a] garbage]
                      [:db/add [:node/uuid n] a garbage-ref])
        delete-txs (shuffled rng (map (fn [n] [:db.fn/retractEntity [:node/uuid n]])
                                      deleted))]
    (-> db
        (apply-tx ref-txs)
        (apply-tx garbage-txs)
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

(defn- spec-node
  "The node a ref spec names, by the id rule stated here and not by the
  guard's resolver: a lookup by a live node's uuid, and its id as a long or as
  an integral double, name it; a lookup of a deleted or missing node, a
  fractional id (e + 0.5, e - 0.5), the id of no entity, a lookup whose
  value is a number, tuple or nil, and a two-element ref whose first element
  is not a :db/unique attr keyword or is a tuple attr name nothing. A lookup
  list names what the lookup vector names."
  [live [kind n]]
  (case kind
    (:lookup :list :eid :double) (when (contains? live n) n)
    nil))

(defn- model-if-values
  "Stored refs as integral doubles are their entities; a stored fractional
  value matches no expected ref."
  [{:keys [nodes parents links deleted garbage]} [_op entity-spec attr expected & txs]]
  (let [live (set (remove deleted nodes))
        n (spec-node live entity-spec)
        actual (case attr
                 :node/parent (if (= :node/parent (get garbage n))
                                #{:garbage}
                                (set (filter live (keep identity [(get parents n)]))))
                 :node/links (cond-> (set (filter live (get links n)))
                               (= :node/links (get garbage n)) (conj :garbage)))
        expected (map (fn [spec] (spec-node live spec)) expected)]
    (if (and (some? n)
             (every? some? expected)
             (= actual (set expected)))
      (vec txs)
      [])))

(defn- spec-ref
  "The ref form of a ref spec in `db`."
  [db [kind n]]
  (let [e (fn [] (ds/entid db [:node/uuid n]))]
    (case kind
      :lookup [:node/uuid n]
      :list (list :node/uuid n)
      :eid (e)
      :double (* 1.0 (e))
      :frac+ (+ (e) 0.5)
      :frac- (- (e) 0.5)
      :no-entity (+ n (:max-eid db))
      :bad-lookup [:node/uuid n]
      :malformed n)))

(defn- materialize
  "The if-values tx of `spec-tx` in `db`: each ref spec as its form there,
  since entity ids differ between insertion orders."
  [db spec-tx]
  (if (= :sy/if-values (first spec-tx))
    (let [[op entity-spec attr expected & txs] spec-tx]
      (into [op (spec-ref db entity-spec) attr (mapv (fn [spec] (spec-ref db spec)) expected)]
            txs))
    spec-tx))

(defn- gen-retract-owned-content [rng _fixture]
  [:sy/retract-owned-content
   (pick rng [[] [:html/id] [:text/id] [:html/id :text/id] [:text/id :html/id]])
   (shuffled rng (random-subset rng (conj owner-pool "G9")))])

(defn- gen-spec
  "A ref spec for node `n` in `mode`: :lookup, a lookup by uuid; :exact, a
  live node's id as a long, an integral double, a lookup vector or a lookup
  list; :faulty, those or
  a fractional neighbour of a live id, the id of no entity, or a lookup whose
  value the guard refuses, or a malformed two-element ref."
  [rng mode live n]
  (let [exact (fn []
                (if (contains? live n)
                  (pick rng [[:eid n] [:double n] [:lookup n] [:list n]])
                  [:lookup n]))]
    (case mode
      :lookup [:lookup n]
      :exact (exact)
      :faulty (case (rand-n rng 9)
                0 (if (contains? live n) [:frac+ n] [:lookup n])
                1 (if (contains? live n) [:frac- n] [:lookup n])
                2 [:no-entity (inc (rand-n rng 3))]
                3 [:bad-lookup (pick rng [7 7.0 nil ["n0"] [:node/uuid "n0"]])]
                4 [:malformed (pick rng [[42 "n0"] [:node/parent "n0"] [:node/links "n0"]
                                         [:no/attr "n0"] ["node/uuid" "n0"] [nil "n0"]
                                         [:content/body "n0"] [:node/tuple "n0"]
                                         (list :node/tuple "n0") [:node/tuple ["n0" nil]]
                                         [:node/tuple true] [:node/tuple :x]])]
                (exact)))))

(defn- gen-if-values [rng {:keys [nodes parents links deleted]} seed]
  (let [live (vec (remove deleted nodes))
        live? (set live)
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
                   5 (random-subset rng nodes))
        mode (pick rng [:lookup :exact :exact :faulty])]
    (into [:sy/if-values (gen-spec rng mode live? n) attr
           (mapv (fn [u] (gen-spec rng mode live? u))
                 (shuffled rng expected))]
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
        expansion1 (f db1 (materialize db1 tx))
        expansion2 (f db2 (materialize db2 tx))
        expected (model fixture tx)]
    (when-not (and (= expected expansion1)
                   (= expected expansion2)
                   (= (db-value (apply-tx db1 expansion1))
                      (db-value (apply-tx db2 expansion2))))
      {:seed seed
       :tx tx
       :tx1 (materialize db1 tx)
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

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; :sy/if-referrers

(def referrer-schema
  "The three shapes of referrer: a ref attr (an event's block), a
  cardinality-many ref attr (a link's orb sets) and an unindexed string attr
  (a decision's zone uuid)."
  {:block/uuid {:db/unique :db.unique/identity}
   :event/uuid {:db/unique :db.unique/identity}
   :event/block {:db/valueType :db.type/ref}
   :set/uuid {:db/unique :db.unique/identity}
   :link/uuid {:db/unique :db.unique/identity}
   :link/sets {:db/valueType :db.type/ref
               :db/cardinality :db.cardinality/many}
   :zone/uuid {:db/unique :db.unique/identity}
   :decision/uuid {:db/unique :db.unique/identity}
   :decision/zone {}
   :flag/uuid {:db/unique :db.unique/identity}})

(def referrer-db
  "b1 <- e1 e2, b2 <- e3; s1 <- l1 l2, s2 <- l1; zone z1 <- d1 d2, z2 <- d3;
  b3, s3 and z3 have no referrers."
  (-> (ds/empty-db referrer-schema)
      (apply-tx [{:block/uuid "b1"} {:block/uuid "b2"} {:block/uuid "b3"}
                 {:set/uuid "s1"} {:set/uuid "s2"} {:set/uuid "s3"}
                 {:zone/uuid "z1"} {:zone/uuid "z2"} {:zone/uuid "z3"}])
      (apply-tx [{:event/uuid "e1" :event/block [:block/uuid "b1"]}
                 {:event/uuid "e2" :event/block [:block/uuid "b1"]}
                 {:event/uuid "e3" :event/block [:block/uuid "b2"]}
                 {:event/uuid "e4"}
                 {:link/uuid "l1" :link/sets [[:set/uuid "s1"] [:set/uuid "s2"]]}
                 {:link/uuid "l2" :link/sets [[:set/uuid "s1"]]}
                 {:link/uuid "l3"}
                 {:decision/uuid "d1" :decision/zone "z1"}
                 {:decision/uuid "d2" :decision/zone "z1"}
                 {:decision/uuid "d3" :decision/zone "z2"}
                 {:decision/uuid "d4"}])))

(def referrer-flag {:flag/uuid "f" :flag/on true})

(defn- referrer-guard [attr target expected]
  (into [:sy/if-referrers attr target expected] [referrer-flag]))

(defn- guard-passes? [db tx]
  (= [referrer-flag] (g/if-referrers db tx)))

(defn- guard-throw-type
  "The :type of what the guard throws, or nil when it returns."
  [db tx]
  (try
    (g/if-referrers db tx)
    nil
    (catch #?(:clj Exception :cljs :default) e
      (or (:type (ex-data e)) :untyped))))

(def referrer-cases
  "Per shape: the attr, the target, its referrers, a referrer to add after
  planning (an id attr and value), a target with no referrers and an
  unresolved target."
  [{:label "ref attr: an event retargeted onto a block being deleted"
    :attr :event/block
    :target [:block/uuid "b1"]
    :expected [[:event/uuid "e1"] [:event/uuid "e2"]]
    :add [:db/add [:event/uuid "e3"] :event/block [:block/uuid "b1"]]
    :remove [:db/retract [:event/uuid "e2"] :event/block [:block/uuid "b1"]]
    :quiet [:block/uuid "b3"]
    :unresolved [:block/uuid "b-missing"]}
   {:label "cardinality-many ref attr: a new link to an orb set being deleted"
    :attr :link/sets
    :target [:set/uuid "s1"]
    :expected [[:link/uuid "l1"] [:link/uuid "l2"]]
    :add [:db/add [:link/uuid "l3"] :link/sets [:set/uuid "s1"]]
    :remove [:db/retract [:link/uuid "l2"] :link/sets [:set/uuid "s1"]]
    :quiet [:set/uuid "s3"]
    :unresolved [:set/uuid "s-missing"]}
   {:label "unindexed string attr: a decision made for a zone being deleted"
    :attr :decision/zone
    :target "z1"
    :expected [[:decision/uuid "d1"] [:decision/uuid "d2"]]
    :add [:db/add [:decision/uuid "d4"] :decision/zone "z1"]
    :remove [:db/retract [:decision/uuid "d2"] :decision/zone "z1"]
    :quiet "z3"
    :unresolved nil}])

(deftest if-referrers-cases-test
  (doseq [{:keys [label attr target expected add remove quiet unresolved]} referrer-cases]
    (testing label
      (let [guard (referrer-guard attr target expected)]
        (testing "the exact set passes, in any order"
          (is (guard-passes? referrer-db guard))
          (is (guard-passes? referrer-db (referrer-guard attr target (vec (reverse expected))))))
        (testing "a part or a superset of the set fails"
          (is (not (guard-passes? referrer-db (referrer-guard attr target (vec (rest expected))))))
          (is (not (guard-passes? referrer-db (referrer-guard attr target [])))))
        (testing "a referrer added after planning fails"
          (is (not (guard-passes? (apply-tx referrer-db [add]) guard))))
        (testing "a referrer removed after planning fails"
          (is (not (guard-passes? (apply-tx referrer-db [remove]) guard))))
        (testing "an expected referrer deleted fails"
          (is (not (guard-passes? (apply-tx referrer-db [[:db/retractEntity (second expected)]])
                                  guard))))
        (testing "an expected ref that does not resolve fails"
          (is (not (guard-passes? referrer-db (referrer-guard attr target
                                                              (conj expected [:event/uuid "e-missing"]))))))
        (testing "empty expected refs with no referrers pass"
          (is (guard-passes? referrer-db (referrer-guard attr quiet [])))
          (is (not (guard-passes? referrer-db (referrer-guard attr quiet expected)))))
        (testing "an unresolved target fails"
          (if (some? unresolved)
            (do
              (is (not (guard-passes? referrer-db (referrer-guard attr unresolved []))))
              (is (not (guard-passes? referrer-db (referrer-guard attr unresolved expected)))))
            ;; a value attr's target is a plain value: one nobody holds has
            ;; no referrers
            (do
              (is (guard-passes? referrer-db (referrer-guard attr "z-missing" [])))
              (is (not (guard-passes? referrer-db (referrer-guard attr "z-missing" expected))))
              (is (= :sy-datascript/unsupported-referrer-target
                     (guard-throw-type referrer-db (referrer-guard attr nil []))))
              (is (= :sy-datascript/unsupported-referrer-target
                     (guard-throw-type referrer-db (referrer-guard attr nil expected)))))))))))

(deftest if-referrers-literal-test
  (testing "a deleted target fails even with no referrers expected"
    (is (not (guard-passes? (apply-tx referrer-db [[:db/retractEntity [:block/uuid "b3"]]])
                            (referrer-guard :event/block [:block/uuid "b3"] [])))))
  (testing "an entity id works as target and as expected ref"
    (let [b1 (ds/entid referrer-db [:block/uuid "b1"])
          e1 (ds/entid referrer-db [:event/uuid "e1"])]
      (is (guard-passes? referrer-db (referrer-guard :event/block b1 [e1 [:event/uuid "e2"]])))
      (is (not (guard-passes? referrer-db (referrer-guard :event/block (+ 1000 b1) []))))))
  (testing "a repeated expected ref counts once"
    (is (guard-passes? referrer-db (referrer-guard :event/block [:block/uuid "b1"]
                                                   [[:event/uuid "e1"] [:event/uuid "e2"]
                                                    [:event/uuid "e1"]]))))
  (testing "no txs gives []"
    (is (= [] (g/if-referrers referrer-db [:sy/if-referrers :event/block [:block/uuid "b3"] []])))
    (is (= [] (g/if-referrers referrer-db [:sy/if-referrers :event/block [:block/uuid "b1"] []]))))
  (testing "txs come back in order"
    (is (= [{:a 1} {:a 2}]
           (g/if-referrers referrer-db [:sy/if-referrers :event/block [:block/uuid "b3"] []
                                        {:a 1} {:a 2}])))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; the review's three findings, with decisions written out so the jvm and node
;; must both reach them

(def unsupported :sy-datascript/unsupported-referrer-target)

(def mixed-values
  "Stored values of mixed types, among them values datascript's index orders
  inconsistently and numbers whose = differs between clj and cljs."
  [{:k 1} (sorted-map :k 1) '(:k) [:k] 1 1.0 2.5 -1 "1"
   9007199254740992 9007199254740993 9007199254740992.0])

(deftest if-referrers-mixed-type-index-test
  ;; finding 1: an :avet slice over mixed types can miss an equal value; value
  ;; attrs are now always scanned and collection targets are refused
  (doseq [schema [{:v {:db/index true}} {:v {}}]]
    (let [db (ds/db-with (ds/empty-db schema)
                         (concat
                          [[:db/add 1 :v (sorted-map :k 1)]
                           [:db/add 2 :v '(:k)]]
                          (map-indexed (fn [i v] [:db/add (+ 10 i) :v v]) mixed-values)
                          [[:db/add 30 :v "a"]
                           [:db/add 31 :v :a]
                           [:db/add 32 :v true]
                           [:db/add 33 :v false]
                           [:db/add 34 :v #uuid "00000000-0000-0000-0000-000000000001"]
                           [:db/add 35 :v "a"]
                           [:db/add 36 :v ""]]))
          guard (fn [target expected] (referrer-guard :v target expected))]
      (testing (pr-str schema)
        (is (guard-passes? db (guard "a" [35 30])))
        (is (not (guard-passes? db (guard "a" [30]))))
        (is (guard-passes? db (guard "1" [18])))
        (is (guard-passes? db (guard :a [31])))
        (is (guard-passes? db (guard :k [])))
        (is (guard-passes? db (guard true [32])))
        (is (guard-passes? db (guard false [33])))
        (is (guard-passes? db (guard #uuid "00000000-0000-0000-0000-000000000001" [34])))
        (is (guard-passes? db (guard "" [36])))
        (is (guard-passes? db (guard "b" [])))
        (doseq [target [{:k 1} (sorted-map :k 1) '(:k) [:k] [] #{} nil]]
          (is (= unsupported (guard-throw-type db (guard target []))) (pr-str target)))))))

(deftest if-referrers-numeric-target-test
  ;; finding 2: stored 1.0 and target 1, read from edn, are distinct on the
  ;; jvm and equal on node; a numeric target is now refused on both
  (doseq [schema [{:v {:db/index true}} {:v {}}]]
    (let [db (ds/db-with (ds/empty-db schema)
                         [[:db/add 1 :v (edn/read-string "1.0")]
                          [:db/add 2 :v (edn/read-string "1")]
                          [:db/add 3 :v 9007199254740993]])]
      (testing (pr-str schema)
        (doseq [text ["1" "1.0" "2" "9007199254740992" "9007199254740993" "-1" "0.5"]]
          (is (= unsupported
                 (guard-throw-type db (referrer-guard :v (edn/read-string text) [])))
              text)
          (is (= unsupported
                 (guard-throw-type (ds/empty-db schema)
                                   (referrer-guard :v (edn/read-string text) [])))
              text))
        (is (= unsupported (guard-throw-type db (referrer-guard :v #inst "2020-01-01" []))))
        (is (guard-passes? db (referrer-guard :v "1" [])))))))

(deftest if-referrers-exact-ref-id-test
  ;; finding 3: a fractional id was truncated to an existing entity on the
  ;; jvm; a numeric ref must now be an integral id from 1 to the highest
  (let [schema {:event/block {:db/valueType :db.type/ref}
                :block/name {:db/unique :db.unique/identity}}
        db (ds/db-with (ds/empty-db schema)
                       [[:db/add 1 :block/name "real"]
                        [:db/add 2 :event/block 1]])
        guard (fn [target expected] (referrer-guard :event/block target expected))]
    (testing "a target that names no entity fails, without a throw"
      (doseq [target [1.5 (edn/read-string "1.5") 0.5 1.0000001 ##NaN ##Inf ##-Inf 0 -1 3 2147483648
                      9007199254740992 9007199254740993
                      [:block/name "missing"]]]
        (is (nil? (guard-throw-type db (guard target []))) (pr-str target))
        (is (not (guard-passes? db (guard target []))) (pr-str target))
        (is (not (guard-passes? db (guard target [2]))) (pr-str target))))
    (testing "an integral value names that entity, whatever its number type"
      (doseq [target [1 (edn/read-string "1.0") [:block/name "real"]]]
        (is (guard-passes? db (guard target [2])) (pr-str target))
        (is (not (guard-passes? db (guard target []))) (pr-str target))))
    (testing "the same rule holds for expected refs"
      (is (guard-passes? db (guard 1 [(edn/read-string "2.0")])))
      (is (not (guard-passes? db (guard 1 [2.5]))))
      (is (not (guard-passes? db (guard 1 [2 1.5]))))
      (is (not (guard-passes? db (guard 1 [2 0]))))
      (is (not (guard-passes? db (guard 1 [2 ##NaN]))))
      (is (not (guard-passes? db (guard 1 [2 2147483648])))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; the re-review's findings: the same edn read on the jvm and on node must
;; decide the same, so every decision below is written out

(defn- rd [text]
  (edn/read-string text))

(defn- char-of
  "The edn character literal `c` as this runtime reads it: a Character on the
  jvm, a one-letter string on node."
  [c]
  (rd (str "\\" c)))

(deftest if-referrers-character-test
  ;; finding 1: node reads the edn character \x as the string "x"; the jvm now
  ;; takes a Character as its one-letter string wherever a value is compared
  (doseq [schema [{:v {:db/index true}} {:v {}}]]
    (let [db (ds/db-with (ds/empty-db schema)
                         (rd "[[:db/add 1 :v \\x] [:db/add 2 :v \"x\"] [:db/add 3 :v \"xy\"]
                               [:db/add 4 :v \\é] [:db/add 5 :v :x]]"))
          guard (fn [target expected] (referrer-guard :v target expected))]
      (testing (pr-str schema)
        (testing "the reviewer's case: a stored character is found by its string"
          (let [db (ds/db-with (ds/empty-db schema) (rd "[[:db/add 1 :v \\x]]"))]
            (is (= [] (g/if-referrers db (rd "[:sy/if-referrers :v \"x\" [] [:db/add 100 :flag true]]"))))
            (is (= (rd "[[:db/add 100 :flag true]]")
                   (g/if-referrers db (rd "[:sy/if-referrers :v \"x\" [1] [:db/add 100 :flag true]]"))))))
        (testing "stored characters and strings are one value"
          (is (not (guard-passes? db (guard "x" []))))
          (is (not (guard-passes? db (guard "x" [2]))))
          (is (guard-passes? db (guard "x" [1 2])))
          (is (guard-passes? db (guard "é" [4])))
          (is (guard-passes? db (guard "xy" [3]))))
        (testing "a character target is supported and is its string"
          (doseq [target [(char-of "x") (rd "\\x")]]
            (is (guard-passes? db (guard target [2 1])) (pr-str target)))
          (is (guard-passes? db (guard (char-of "é") [4])))
          (is (guard-passes? db (guard (char-of "y") [])))
          (is (not (guard-passes? db (guard (char-of "y") [1])))))
        (testing "the reviewer's case: a character target on an empty db applies"
          (is (= (rd "[[:db/add 100 :flag true]]")
                 (g/if-referrers (ds/empty-db schema)
                                 (rd "[:sy/if-referrers :v \\x [] [:db/add 100 :flag true]]")))))))))

(deftest if-referrers-character-lookup-ref-test
  ;; finding 1, lookup refs: a character stored under a unique key and a
  ;; one-letter string name the same entity, either way round
  (let [schema {:key {:db/unique :db.unique/identity}
                :r {:db/valueType :db.type/ref}
                :tag {}}
        db (ds/db-with (ds/empty-db schema)
                       (rd "[[:db/add 1 :key \\x] [:db/add 2 :key \"y\"] [:db/add 3 :key \"xy\"]
                             [:db/add 10 :r 1] [:db/add 11 :r 2]
                             [:db/add 1 :tag \"t\"] [:db/add 2 :tag \"t\"]]"))]
    (testing "as the target"
      (doseq [text ["\\x" "\"x\""]]
        (is (guard-passes? db (referrer-guard :r [:key (rd text)] [10])) text)
        (is (not (guard-passes? db (referrer-guard :r [:key (rd text)] []))) text))
      (doseq [text ["\\y" "\"y\""]]
        (is (guard-passes? db (referrer-guard :r [:key (rd text)] [11])) text))
      (is (not (guard-passes? db (referrer-guard :r [:key (char-of "z")] [])))))
    (testing "as expected refs"
      (is (guard-passes? db (referrer-guard :tag "t" [[:key "x"] [:key "y"]])))
      (is (guard-passes? db (referrer-guard :tag "t" [[:key (char-of "x")] [:key (char-of "y")]])))
      (is (not (guard-passes? db (referrer-guard :tag "t" [[:key "x"]])))))
    (testing "the reviewer's case, read from edn"
      (is (= (rd "[[:db/add 100 :flag true]]")
             (g/if-referrers db (rd "[:sy/if-referrers :r [:key \"x\"] [10] [:db/add 100 :flag true]]")))))))

(def lookup-schema
  {:key {:db/unique :db.unique/identity}
   :v {:db/valueType :db.type/ref}
   :tag {}})

(def lookup-db
  "Entity e (1 to 6) has a supported :key, a :tag \"t<e>\" and one referrer
  20+e through :v; 7 and 8 have unsupported keys."
  (ds/db-with (ds/empty-db lookup-schema)
              (concat
               [[:db/add 1 :key "s"]
                [:db/add 2 :key :k]
                [:db/add 3 :key #uuid "00000000-0000-0000-0000-000000000003"]
                [:db/add 4 :key true]
                [:db/add 5 :key false]
                [:db/add 6 :key (char-of "c")]
                [:db/add 7 :key 7]
                [:db/add 8 :key [:k]]]
               (for [e (range 1 9)]
                 [:db/add (+ 20 e) :v e])
               (for [e (range 1 9)]
                 [:db/add e :tag (str "t" e)]))))

(def supported-lookups
  "Supported lookup values and the entity each names in `lookup-db`."
  [["s" 1] [:k 2] [#uuid "00000000-0000-0000-0000-000000000003" 3]
   [true 4] [false 5] [(char-of "c") 6] ["c" 6]])

(def unsupported-lookups
  "Lookup values the guard refuses, as edn text: numbers of every kind, nil,
  collections and instants."
  ["7" "7.0" "7N" "7M" "14/2" "9007199254740992" "9007199254740993" "-1" "0.5"
   "nil" "[:k]" "(:k)" "{:k 1}" "#{}" "#{:k}" "[[:k]]" "#inst \"2020-01-01\""])

(deftest if-referrers-lookup-ref-value-test
  ;; finding 2: a lookup ref's value must pass the value-target rule, so
  ;; numbers never select an entity on one runtime only
  (testing "the reviewer's case: 2^53 neighbours in a lookup ref throw"
    (let [db (ds/db-with (ds/empty-db lookup-schema)
                         (rd "[[:db/add 1 :key 9007199254740992] [:db/add 2 :key 7] [:db/add 2 :v 1]]"))]
      (doseq [text ["[:sy/if-referrers :v [:key 9007199254740993] [2] [:db/add 100 :flag true]]"
                    "[:sy/if-referrers :v [:key 9007199254740992] [2] [:db/add 100 :flag true]]"
                    "[:sy/if-referrers :v 1 [[:key 7]] [:db/add 100 :flag true]]"]]
        (is (= unsupported (guard-throw-type db (rd text))) text))))
  (testing "each supported value type names its entity"
    (doseq [[value e] supported-lookups]
      (is (guard-passes? lookup-db (referrer-guard :v [:key value] [(+ 20 e)])) (pr-str value))
      (is (not (guard-passes? lookup-db (referrer-guard :v [:key value] []))) (pr-str value))
      (is (guard-passes? lookup-db (referrer-guard :tag (str "t" e) [[:key value]])) (pr-str value))))
  (testing "a supported value nobody holds names nothing"
    (doseq [value ["missing" :missing (char-of "z") #uuid "00000000-0000-0000-0000-000000000009"]]
      (is (nil? (guard-throw-type lookup-db (referrer-guard :v [:key value] []))) (pr-str value))
      (is (not (guard-passes? lookup-db (referrer-guard :v [:key value] []))) (pr-str value))))
  (testing "each unsupported value type throws, as target or expected ref, whatever the db holds"
    (doseq [text unsupported-lookups
            :let [ref [:key (rd text)]]
            db [lookup-db (ds/empty-db lookup-schema)]
            tx [(referrer-guard :v ref [])
                (referrer-guard :v ref [21])
                (referrer-guard :v 1 [21 ref])
                (referrer-guard :v [:key "missing"] [ref])
                (referrer-guard :tag "t1" [ref])
                (referrer-guard :tag "missing" [1 ref])]]
      (is (= unsupported (guard-throw-type db tx)) (pr-str tx))))
  (testing "an ident still resolves through datascript"
    (is (not (guard-passes? lookup-db (referrer-guard :v :no-such-ident []))))))

(deftest if-referrers-big-number-id-test
  ;; finding 3: node reads every edn number as a double, so a numeric id is
  ;; taken at its double value on the jvm too; these decisions are node's
  (let [schema {:v {:db/valueType :db.type/ref} :name {}}
        db (ds/db-with (ds/empty-db schema)
                       [[:db/add 1 :name "one"]
                        [:db/add 2 :name "two"]
                        [:db/add 3 :v 2]
                        [:db/add 2147483647 :name "max"]])
        flag (rd "[:db/add 100 :flag true]")
        expand (fn [target expected]
                 (g/if-referrers db [:sy/if-referrers :v (rd target) (mapv rd expected) flag]))]
    (testing "the reviewer's two BigDecimal ids round to live entities"
      (is (= [flag] (expand "1.0000000000000000000000000001M" [])))
      (is (= [flag] (expand "2147483647.000000000000000000000001M" []))))
    (testing "BigDecimal, BigInt and ratio ids take their double value"
      (doseq [text ["2" "2.0" "2M" "2.0M" "2N" "4/2" "2.0000000000000000000001M"
                    "1.99999999999999999999M"]]
        (is (= [flag] (expand text ["3"])) text)
        (is (= [] (expand text [])) text))
      (doseq [text ["3" "3M" "3N" "6/2" "3.0000000000000000000001M"]]
        (is (= [flag] (expand "2" [text])) text)))
    (testing "a double value that is not an integral live id names nothing"
      (doseq [text ["1.5M" "3/2" "2147483648N" "2147483648M" "2147483647.5M" "0M" "0N"
                    "-1N" "0.9999999M" "4N" "9007199254740993N"]]
        (is (= [] (expand text [])) text)
        (is (= [] (expand "2" ["3" text])) text)))))

(deftest if-referrers-ratio-id-test
  ;; node reads a ratio's two terms as doubles and divides them, so
  ;; 9007199254740992/9007199254740993 is 1.0 there; the exact quotient
  ;; rounds to 0.9999999999999999. These decisions are node's.
  (let [schema {:v {:db/valueType :db.type/ref} :name {}}
        db (ds/db-with (ds/empty-db schema)
                       [[:db/add 1 :name "live"]
                        [:db/add 2 :v 1]
                        [:db/add 3 :v 2]])
        flag (rd "[:db/add 101 :flag true]")
        expand (fn [db target expected]
                 (g/if-referrers db [:sy/if-referrers :v (rd target) (mapv rd expected) flag]))]
    (testing "the reviewer's ratio as target names entity 1"
      (is (= [flag] (expand db "9007199254740992/9007199254740993" ["2"])))
      (is (= [] (expand db "9007199254740992/9007199254740993" []))))
    (testing "a ratio as expected ref names its node value"
      (is (= [flag] (expand db "1" ["18014398509481984/9007199254740993"])))
      ;; 27021597764222977 rounds to 3 * 2^53 on node
      (is (= [flag] (expand db "2" ["27021597764222977/9007199254740993"])))
      (is (= [flag] (expand db "18014398509481984/9007199254740993"
                            ["27021597764222977/9007199254740993"])))
      (is (= [flag] (expand db "1" ["9007199254740993/4503599627370496"]))))
    (testing "a ratio whose node value is not an integral live id names nothing"
      (doseq [text ["3/2" "1/9007199254740993" "9007199254740992/3" "2147483648/1"
                    "36028797018963968/9007199254740993" "-9007199254740992/9007199254740993"]]
        (is (= [] (expand db text [])) text)
        (is (= [] (expand db "1" ["2" text])) text)))
    (testing "a ratio stored as a ref value is outside the contract: the runtimes store different datoms"
      (let [db (ds/db-with (ds/empty-db schema)
                           [[:db/add 1 :name "live"]
                            [:db/add 2 :v (rd "9007199254740992/9007199254740993")]])]
        (is (= #?(:clj [flag] :cljs []) (expand db "1" [])))))
    (testing "a ratio whose terms pass 2^53 and share a factor is outside the contract: clj reduces it first"
      ;; clj reads 2^53/(2^53+1), which node would read as 1; node reads the
      ;; written terms as 3 * 2^53 and 3 * 2^53 + 4
      (is (= #?(:clj [flag] :cljs [])
             (expand db "27021597764222976/27021597764222979" ["2"]))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; comparison: the guard against a plain :aevt scan

(def scan-schema
  {:r/uuid {:db/unique :db.unique/identity}
   :r/key {:db/unique :db.unique/identity}
   :r/one {:db/valueType :db.type/ref}
   :r/many {:db/valueType :db.type/ref
            :db/cardinality :db.cardinality/many}
   :r/idx {:db/index true}
   :r/plain {}
   :r/noise {}
   :r/noise-ref {:db/valueType :db.type/ref}
   ;; a unique tuple attr, which lookup refs in the guards must not use
   :r/tuple {:db/valueType :db.type/tuple
             :db/tupleAttrs [:r/uuid :r/key]
             :db/unique :db.unique/identity}})

(def scan-attrs [:r/one :r/many :r/idx :r/plain])

(defn- portable
  "`x` as node reads it: a jvm Character is its one-letter string."
  [x]
  #?(:clj (if (char? x) (str x) x)
     :cljs x))

(def target-values
  "Supported value targets, characters among them, and Unicode strings."
  ["z1" "z2" "" :z1 :z2 true false "c" "d" "é" "日本" "😀"
   (char-of "c") (char-of "e") (char-of "é")
   #uuid "00000000-0000-0000-0000-000000000001"
   #uuid "00000000-0000-0000-0000-000000000002"])

(def widened-values
  "Stored values of other types: sets, nested vectors, instants."
  [#{1 2} #{"z1"} [[1 "a"] [:b]] [["z1"]] #inst "2020-01-01" #inst "2021-06-01T12:00:00.000-00:00"])

(def unsupported-targets
  "Value targets the guard refuses."
  [1 1.0 2.5 9007199254740993 nil {:k 1} (sorted-map :k 1) '(:k) [:k] ["z1"] #{}
   #{"z1"} [[1 "a"] [:b]] #inst "2020-01-01" (rd "1N") (rd "1M")])

(def key-values
  "Values of the unique :r/key, distinct as node reads them: supported ones,
  characters, and two numbers a lookup must refuse."
  ["k1" "k2" :k1 #uuid "00000000-0000-0000-0000-000000000001" true false
   (char-of "f") "g" 7 9007199254740992])

(def unsupported-lookup-values
  "Lookup ref values the guard refuses."
  [7 7.0 9007199254740992 9007199254740993 (rd "7N") (rd "7M") nil [:k] {:k 1}
   #{} #inst "2020-01-01"])

(defn- gen-scan-fixture
  "Entities n0.. with random refs, values and unique keys. Stored values come
  from the supported targets; one fixture in three mixes in values of other
  types (maps, lists, sorted maps, longs, doubles, 2^53 neighbours, sets,
  nested vectors, instants), kept rare as they slow datascript's index."
  [rng]
  (let [nodes (mapv (fn [k] (str "n" k)) (range (+ 3 (rand-n rng 10))))
        pool (if (= 0 (rand-n rng 3))
               (into target-values (concat mixed-values widened-values))
               target-values)
        keys (zipmap nodes (shuffled rng key-values))
        entity (fn [n]
                 (cond-> {:r/uuid n}
                   (= 0 (rand-n rng 2)) (assoc :r/idx (pick rng pool))
                   (= 0 (rand-n rng 2)) (assoc :r/plain (pick rng pool))
                   (and (contains? keys n) (< 0 (rand-n rng 3))) (assoc :r/key (get keys n))
                   true (assoc :r/noise (rand-n rng 1000))))
        junk (for [k (range (rand-n rng 20))]
               (cond-> {:r/noise k}
                 (= 0 (rand-n rng 3)) (assoc :r/idx (pick rng pool))))
        refs (concat
              (for [n nodes
                    :when (< 0 (rand-n rng 3))]
                [:db/add [:r/uuid n] :r/one [:r/uuid (pick rng nodes)]])
              (for [n nodes
                    m (random-subset rng nodes)]
                [:db/add [:r/uuid n] :r/many [:r/uuid m]])
              (for [n nodes
                    :when (= 0 (rand-n rng 2))]
                [:db/add [:r/uuid n] :r/noise-ref [:r/uuid (pick rng nodes)]]))
        deleted (take (rand-n rng 3) (shuffled rng nodes))]
    {:nodes nodes
     :db (-> (ds/empty-db scan-schema)
             (apply-tx (shuffled rng (concat (map entity nodes) junk)))
             (apply-tx (shuffled rng refs))
             (apply-tx (map (fn [n] [:db/retractEntity [:r/uuid n]]) deleted)))}))

(defn- oracle-referrers
  "The entities with a datom [e attr v], by a plain :aevt scan, a Character
  taken as its string."
  [db attr v]
  (set (for [d (ds/datoms db :aevt attr)
             :when (= (portable v) (portable (:v d)))]
         (:e d))))

(defn- uuid-eids
  "Node name to entity id for every live node, by a plain scan."
  [db]
  (into {} (map (fn [d] [(:v d) (:e d)])) (ds/datoms db :aevt :r/uuid)))

(defn- key-eids
  "Each live :r/key value, as node reads it, to its entity, by a plain scan."
  [db]
  (into {} (map (fn [d] [(portable (:v d)) (:e d)])) (ds/datoms db :aevt :r/key)))

(defn- other-spelling
  "A one-letter string as an edn character and back; else the value."
  [x]
  (let [p (portable x)]
    (if (and (string? p) (= 1 (count p)))
      (if (= x p) (char-of p) p)
      x)))

(defn- ratio-of
  "A ratio form node reads as `e`, with a denominator past 2^53 that node
  rounds to 2^53, and its entity: the clj reader keeps it a ratio when `e`
  shares no factor with 2^53+1 (3, 107 or 28059810762433), else a plain
  ratio it reduces to `e`."
  [e]
  (if (and (not= 0 (mod e 3)) (not= 0 (mod e 107)))
    [(rd (str (* e 9007199254740992) "/9007199254740993")) e]
    [(rd (str (* 2 e) "/2")) e]))

(defn- gen-ref
  "A ref form and what it must resolve to: an entity id, nil for none, or
  :throw. Lookup refs of live, deleted and missing nodes, by :r/uuid and by
  :r/key (each value type, characters in either spelling, refused values),
  live ids as longs, doubles, BigDecimals, BigInts and ratios (terms past
  2^53 too), fractional ids and ids out of range, lookup lists, and lookups
  on the tuple attr :r/tuple, which throw."
  [rng nodes eids keys]
  (let [n (pick rng nodes)
        e (get eids n)]
    (case (rand-n rng 20)
      0 [[:r/uuid "n-missing"] nil]
      1 (if e [e e] [100000 nil])
      2 (if e [(* 1.0 e) e] [0 nil])
      3 (if e [(+ e 0.5) nil] [-1 nil])
      4 [(pick rng [0 -1 2147483648 1.5 (rd "1.5M") (rd "2147483648N")]) nil]
      5 (if e [(rd (str e "M")) e] [(rd "0M") nil])
      6 (if e [(rd (str e "N")) e] [(rd "0N") nil])
      7 (if e [(rd (str e ".0000000000000000000000001M")) e] [(rd "-1M") nil])
      8 (if e [(rd (str e ".5M")) nil] [(rd "0.5M") nil])
      9 (let [k (pick rng (concat key-values ["k-missing" :k-missing (char-of "z")]))
            p (portable k)]
          (if (or (string? p) (keyword? p) (uuid? p) (boolean? p))
            [[:r/key (if (= 0 (rand-n rng 2)) k (other-spelling k))] (get keys p)]
            [[:r/key k] :throw]))
      10 [[:r/key (pick rng unsupported-lookup-values)] :throw]
      13 (if e (ratio-of e) [(rd "1/9007199254740993") nil])
      14 (if e [(rd (str (inc (* 2 e)) "/2")) nil] [(rd "9007199254740992/3") nil])
      15 [(pick rng [[:r/tuple n] [:r/tuple true] [:r/tuple :x] [:r/tuple [n nil]]
                     (list :r/tuple n)])
          :throw]
      16 [(list :r/uuid n) e]
      (11 12) (let [k (pick rng ["f" "g"])]
                [[:r/key (if (= 0 (rand-n rng 2)) k (char-of k))] (get keys k)])
      [[:r/uuid n] e])))

(defn- gen-scan-case
  "The tx, and the model's answer: :throw, or the referrers' expected
  value and the expected refs' resolutions."
  [rng {:keys [nodes db]} seed]
  (let [eids (uuid-eids db)
        keys (key-eids db)
        attr (pick rng scan-attrs)
        ref? (contains? #{:r/one :r/many} attr)
        unsupported? (and (not ref?) (= 0 (rand-n rng 5)))
        [target v] (cond
                     ref? (gen-ref rng nodes eids keys)
                     unsupported? [(pick rng unsupported-targets) :throw]
                     :else (let [t (pick rng (conj target-values "z-missing"))]
                             [t t]))
        actual (if (and (some? v) (not= :throw v))
                 (vec (sort (oracle-referrers db attr v)))
                 [])
        refs (case (rand-n rng 10)
               0 (mapv (fn [e] [e e]) actual)
               1 (mapv (fn [e] [e e]) actual)
               2 (mapv (fn [e] [e e]) (rest actual))
               3 (conj (mapv (fn [e] [e e]) actual) (gen-ref rng nodes eids keys))
               4 []
               5 (mapv (fn [e] [(* 1.0 e) e]) actual)
               6 (conj (mapv (fn [e] [e e]) actual) [(+ (or (first actual) 1) 0.5) nil])
               7 (mapv (fn [e] [(rd (str e "M")) e]) actual)
               8 (conj (mapv (fn [e] [e e]) actual) (gen-ref rng nodes eids keys)
                       (gen-ref rng nodes eids keys))
               9 (mapv ratio-of actual))
        refs (shuffled rng refs)
        resolved (map second refs)]
    {:attr attr
     :v v
     :tx (into [:sy/if-referrers attr target (mapv first refs)]
               [{:flag/n seed}])
     :model (cond
              (or (= :throw v) (some #{:throw} resolved)) :throw
              (and (some? v)
                   (every? some? resolved)
                   (= (set resolved) (set actual)))
              [{:flag/n seed}]
              :else [])}))

(def referrer-comparison-seeds
  "Seeds 1 to 600, one case each."
  (range 1 601))

(defn- run-referrer-case [seed]
  (let [rng (make-rng seed)
        fixture (gen-scan-fixture rng)
        db (:db fixture)
        {:keys [attr v tx model]} (gen-scan-case rng fixture seed)
        v (when (not= :throw v) v)
        oracle (if (some? v) (oracle-referrers db attr v) #{})
        found (if (some? v) (g/referrers db attr v) #{})
        expansion (try
                    (g/if-referrers db tx)
                    (catch #?(:clj Exception :cljs :default) e
                      (if (= unsupported (:type (ex-data e))) :throw e)))]
    (when-not (and (= oracle found)
                   (= model expansion))
      {:seed seed
       :tx tx
       :oracle oracle
       :found found
       :model model
       :expansion expansion})))

(deftest if-referrers-matches-scan-test
  (let [failures (vec (keep run-referrer-case referrer-comparison-seeds))]
    (is (<= 600 (count referrer-comparison-seeds)))
    (is (empty? failures)
        (str "failing seeds: " (pr-str (map :seed failures))
             "\nfirst failure: " (pr-str (first failures))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; :sy/if-values resolves ids as :sy/if-referrers does

(deftest if-values-exact-id-test
  ;; on the jvm ds/entid took 1.5 as entity 1 while node found nothing; ids
  ;; now follow the if-referrers rule on both, with these decisions
  (let [eid (fn [n] (ds/entid small-db [:node/uuid n]))
        [n1 n2 n3] (map eid ["n1" "n2" "n3"])
        flag {:flag/uuid "f" :flag/on true}
        guard (fn [entity-ref attr expected]
                (g/if-values small-db (into [:sy/if-values entity-ref attr expected] [flag])))]
    (testing "an id as a long or an integral double (read from edn) passes alike"
      (doseq [as [identity (fn [e] (rd (str e ".0"))) (fn [e] (* 1.0 e))]]
        (is (= [flag] (guard (as n1) :node/links [(as n2) (as n3)])))
        (is (= [flag] (guard (as n1) :node/links [[:node/uuid "n2"] (as n3)])))
        (is (= [flag] (guard [:node/uuid "n2"] :node/parent [(as n1)])))
        (is (= [] (guard (as n1) :node/links [(as n2)])))))
    (testing "a fractional id fails as entity ref and as expected ref"
      (doseq [f [(fn [e] (+ e 0.5)) (fn [e] (- e 0.5)) (fn [e] (rd (str e ".5")))]]
        (is (= [] (guard (f n1) :node/links [n2 n3])))
        (is (= [] (guard (f n2) :node/links [])))
        (is (= [] (guard n1 :node/links [n2 (f n3)])))
        (is (= [] (guard [:node/uuid "n2"] :node/parent [(f n1)])))))
    (testing "the reviewer's case: 1.5 as entity ref and as expected ref"
      (let [db (ds/db-with (ds/empty-db schema)
                           [[:db/add 1 :node/uuid "a"]
                            [:db/add 2 :node/uuid "b"]
                            [:db/add 2 :node/parent 1]])]
        (is (= [flag] (g/if-values db (into [:sy/if-values 2 :node/parent [1]] [flag]))))
        (is (= [flag] (g/if-values db (into [:sy/if-values (rd "2.0") :node/parent [(rd "1.0")]] [flag]))))
        (is (= [] (g/if-values db (into [:sy/if-values 1.5 :node/links []] [flag]))))
        (is (= [] (g/if-values db (into [:sy/if-values 2 :node/parent [1.5]] [flag]))))
        (is (= [] (g/if-values db (into [:sy/if-values 2.5 :node/parent [1]] [flag]))))))
    (testing "anything else names nothing, without a throw"
      (doseq [ref [##NaN ##Inf ##-Inf 0 -1 0.5 2147483648 9007199254740993 nil "n1" (rd "\\a")
                   :no-such-ident [:node/uuid] [:node/uuid "n1" "x"] #{}]]
        (is (= [] (guard ref :node/links [])) (pr-str ref))
        (is (= [] (guard n2 :node/links [ref])) (pr-str ref))))))

(deftest if-values-lookup-value-test
  ;; the consumer's lookup refs are [<kind>/uuid v] with a UUID or uuid
  ;; string; other value types fail the guard and never throw
  (let [schema {:kind/uuid {:db/unique :db.unique/identity}
                :key {:db/unique :db.unique/identity}
                :to {:db/valueType :db.type/ref
                     :db/cardinality :db.cardinality/many}}
        db (ds/db-with (ds/empty-db schema)
                       [[:db/add 1 :kind/uuid #uuid "00000000-0000-0000-0000-000000000001"]
                        [:db/add 2 :kind/uuid "00000000-0000-0000-0000-000000000002"]
                        [:db/add 3 :key 7]
                        [:db/add 4 :key [:k]]
                        [:db/add 5 :key (char-of "x")]
                        [:db/add 6 :key "y"]
                        [:db/add 7 :key 9007199254740992]
                        [:db/add 1 :to 2]
                        [:db/add 2 :to 3]
                        [:db/add 3 :to 4]
                        [:db/add 6 :to 5]
                        [:db/add 6 :to 1]])
        flag {:flag/uuid "f" :flag/on true}
        guard (fn [entity-ref expected]
                (g/if-values db (into [:sy/if-values entity-ref :to expected] [flag])))
        u1 [:kind/uuid #uuid "00000000-0000-0000-0000-000000000001"]
        u2 [:kind/uuid "00000000-0000-0000-0000-000000000002"]]
    (testing "a UUID and a uuid-string lookup pass"
      (is (= [flag] (guard u1 [u2])))
      (is (= [flag] (guard u1 [(rd "[:kind/uuid \"00000000-0000-0000-0000-000000000002\"]")])))
      (is (= [flag] (guard (rd "[:kind/uuid #uuid \"00000000-0000-0000-0000-000000000001\"]") [2])))
      (is (= [] (guard u1 []))))
    (testing "numeric lookup values give [], though an entity holds the value"
      (doseq [text ["7" "7.0" "7N" "7M" "14/2" "9007199254740992" "9007199254740993"]]
        (is (= [] (guard [:key (rd text)] [])) text)
        (is (= [] (guard [:key (rd text)] [4])) text)
        (is (= [] (guard u2 [[:key (rd text)]])) text)))
    (testing "tuple and other collection lookup values give []"
      (doseq [text ["[:k]" "(:k)" "{:k 1}" "#{}" "nil" "#inst \"2020-01-01\""]]
        (is (= [] (guard [:key (rd text)] [])) text)
        (is (= [] (guard 3 [[:key (rd text)]])) text)))
    (testing "a Character lookup value counts as its one-letter string, as node reads it"
      ;; entity 5 holds the Character \x on the jvm and "x" on node
      (is (= [flag] (guard [:key "y"] [[:key (rd "\\x")] u1])))
      (is (= [flag] (guard [:key (rd "\\y")] [[:key "x"] u1])))
      (is (= [] (guard [:key (rd "\\z")] [])))
      (is (= [] (guard u1 [[:key (rd "\\z")]]))))))

(deftest reducible-ratio-out-of-contract-test
  ;; outside the portability contract: 9007199254740993/3002399751580331 is 3
  ;; exactly, so clj reads 3; node reads the terms as 2^53 and
  ;; 3002399751580331 and divides to 2.9999999999999996. Pinned as each
  ;; runtime decides.
  (let [db (ds/db-with (ds/empty-db {:v {:db/valueType :db.type/ref} :name {}})
                       [[:db/add 1 :name "one"] [:db/add 2 :v 1]
                        [:db/add 3 :name "three"] [:db/add 4 :v 3]])
        flag (rd "[:db/add 101 :flag true]")
        ratio "9007199254740993/3002399751580331"
        expand (fn [f text] (f db (rd text)))]
    (testing "if-referrers"
      (is (= #?(:clj [flag] :cljs [])
             (expand g/if-referrers (str "[:sy/if-referrers :v " ratio " [4] [:db/add 101 :flag true]]"))))
      (is (= #?(:clj [flag] :cljs [])
             (expand g/if-referrers (str "[:sy/if-referrers :name \"three\" [" ratio "] [:db/add 101 :flag true]]")))))
    (testing "if-values"
      (is (= #?(:clj [flag] :cljs [])
             (expand g/if-values (str "[:sy/if-values 4 :v [" ratio "] [:db/add 101 :flag true]]"))))
      (is (= #?(:clj [flag] :cljs [])
             (expand g/if-values (str "[:sy/if-values " ratio " :v [] [:db/add 101 :flag true]]")))))))

(deftest if-values-stored-ref-test
  ;; review finding 1: a ref stored as an integral double is that entity on
  ;; both runtimes; stored values go through the id rule before comparing
  (let [schema {:v {:db/valueType :db.type/ref
                    :db/cardinality :db.cardinality/many}
                :w {}}
        flag (rd "[:db/add 101 :flag true]")
        expand (fn [db text] (g/if-values db (rd text)))]
    (testing "the reviewer's case applies on both runtimes"
      (let [db (ds/db-with (ds/empty-db schema)
                           (rd "[[:db/add 1 :db/ident :test/a] [:db/add 2 :v 1.0]]"))]
        (is (= [flag] (expand db "[:sy/if-values 2.0 :v [1.0] [:db/add 101 :flag true]]")))
        (is (= [flag] (expand db "[:sy/if-values 2 :v [1] [:db/add 101 :flag true]]")))
        (is (= [flag] (expand db "[:sy/if-values 2 :v [:test/a] [:db/add 101 :flag true]]")))
        (is (= [flag] (expand db "[:sy/if-values 2 :v [[:db/ident :test/a]] [:db/add 101 :flag true]]")))
        (is (= [] (expand db "[:sy/if-values 2 :v [] [:db/add 101 :flag true]]")))
        (is (= [] (expand db "[:sy/if-values 2 :v [1 2] [:db/add 101 :flag true]]")))))
    (testing "doubles and longs stored together under a many attr"
      (let [db (ds/db-with (ds/empty-db schema)
                           (rd "[[:db/add 1 :w \"a\"] [:db/add 3 :w \"c\"]
                                 [:db/add 2 :v 1.0] [:db/add 2 :v 3]]"))]
        (is (= [flag] (expand db "[:sy/if-values 2 :v [3.0 1] [:db/add 101 :flag true]]")))
        (is (= [] (expand db "[:sy/if-values 2 :v [1] [:db/add 101 :flag true]]")))))
    (testing "the reviewer's control: a stored 1.5 skips on both runtimes"
      (let [db (ds/db-with (ds/empty-db schema)
                           (rd "[[:db/add 1 :db/ident :test/a] [:db/add 2 :v 1.5]]"))]
        (doseq [expected ["[]" "[1]" "[1.0]" "[1.5]" "[:test/a]"]]
          (is (= [] (expand db (str "[:sy/if-values 2 :v " expected " [:db/add 101 :flag true]]")))
              expected))))
    (testing "a stored value that is not a number matches no expected ref"
      (let [db (ds/db-with (ds/empty-db schema)
                           (rd "[[:db/add 1 :w \"x\"] [:db/add 2 :w \"y\"]]"))]
        (is (= [] (expand db "[:sy/if-values 1 :w [] [:db/add 101 :flag true]]")))
        (is (= [] (expand db "[:sy/if-values 1 :w [2] [:db/add 101 :flag true]]")))
        (is (= [flag] (expand db "[:sy/if-values 1 :v [] [:db/add 101 :flag true]]")))))))

(defn- values-throw-type
  "The :type of what if-values throws, or nil when it returns."
  [db tx]
  (try
    (g/if-values db tx)
    nil
    (catch #?(:clj Exception :cljs :default) e
      (or (:type (ex-data e)) :untyped))))

(deftest if-values-malformed-lookup-ref-test
  ;; review finding 2: a two-element ref is a lookup ref only when its first
  ;; element is a keyword the schema declares :db/unique; anything else names
  ;; nothing, as entity ref or expected ref, and never throws
  (let [schema {:v {:db/valueType :db.type/ref}
                :key {:db/unique :db.unique/identity}
                :code {:db/unique :db.unique/value}
                :name {}
                :idx {:db/index true}}
        db (ds/db-with (ds/empty-db schema)
                       [[:db/add 1 :key "x"]
                        [:db/add 1 :name "x"]
                        [:db/add 1 :idx "x"]
                        [:db/add 2 :code "c"]
                        [:db/add 2 :v 1]
                        [:db/add 3 :v 2]])
        flag (rd "[:db/add 101 :flag true]")
        guard (fn [entity-ref expected]
                (g/if-values db (into [:sy/if-values entity-ref :v expected] [flag])))]
    (testing "the reviewer's case"
      (is (nil? (values-throw-type db [:sy/if-values [42 "x"] :v [] flag])))
      (is (= [] (g/if-values db (rd "[:sy/if-values [42 \"x\"] :v [] [:db/add 101 :flag true]]")))))
    (testing "unique lookups resolve"
      (is (= [flag] (guard 2 [[:key "x"]])))
      (is (= [flag] (guard [:code "c"] [[:key "x"]])))
      (is (= [flag] (guard 3 [[:code "c"]]))))
    (testing "a malformed two-element ref gives [], as entity ref or expected ref"
      (doseq [ref [[42 "x"] [1 "x"] ["key" "x"] [nil "x"] [:name "x"] [:idx "x"] [:v "x"]
                   [:no-such-attr "x"] [:db/id "x"] '(42 "x") [[:key "x"] "x"]]]
        (is (nil? (values-throw-type db [:sy/if-values ref :v [] flag])) (pr-str ref))
        (is (= [] (guard ref [])) (pr-str ref))
        (is (= [] (guard ref [1])) (pr-str ref))
        (is (nil? (values-throw-type db [:sy/if-values 2 :v [ref] flag])) (pr-str ref))
        (is (= [] (guard 2 [ref])) (pr-str ref))
        (is (= [] (guard 2 [1 ref])) (pr-str ref))))
    (testing "if-referrers keeps its throw for a malformed lookup ref"
      (is (some? (guard-throw-type db [:sy/if-referrers :v [42 "x"] [] flag]))))))

(def tuple-schema
  "The reviewer's schema: a unique tuple attr over two unique attrs."
  {:v {:db/valueType :db.type/ref}
   :key {:db/unique :db.unique/identity}
   :code {:db/unique :db.unique/value}
   :tuple {:db/valueType :db.type/tuple
           :db/tupleAttrs [:key :code]
           :db/unique :db.unique/identity}})

(def tuple-db
  (ds/db-with (ds/empty-db tuple-schema)
              (rd "[[:db/add 1 :key \"x\"] [:db/add 2 :code \"c\"] [:db/add 2 :v 1]]")))

(deftest tuple-attr-lookup-ref-test
  ;; review finding 1: datascript resolves a scalar lookup on a tuple attr by
  ;; its tuple path, which throws on the jvm and finds nothing on node; the
  ;; guards never pass one to datascript
  (let [flag (rd "[:db/add 101 :flag true]")
        tuple-refs (concat (for [text ["\"x\"" "true" ":x" "[\"x\" nil]"]]
                             (rd (str "[:tuple " text "]")))
                           [(rd "(:tuple \"x\")")])]
    (testing "if-values: [] in either ref position, never a throw"
      (is (= [] (g/if-values tuple-db (rd "[:sy/if-values [:tuple \"x\"] :v [] [:db/add 101 :flag true]]"))))
      (is (= [] (g/if-values tuple-db (rd "[:sy/if-values 2 :v [[:tuple \"x\"]] [:db/add 101 :flag true]]"))))
      (doseq [ref tuple-refs]
        (is (nil? (values-throw-type tuple-db [:sy/if-values ref :v [] flag])) (pr-str ref))
        (is (= [] (g/if-values tuple-db [:sy/if-values ref :v [] flag])) (pr-str ref))
        (is (= [] (g/if-values tuple-db [:sy/if-values ref :v [1] flag])) (pr-str ref))
        (is (nil? (values-throw-type tuple-db [:sy/if-values 2 :v [ref] flag])) (pr-str ref))
        (is (= [] (g/if-values tuple-db [:sy/if-values 2 :v [ref] flag])) (pr-str ref))))
    (testing "if-referrers: throws as target or expected ref, whatever the db holds"
      (doseq [ref tuple-refs
              db [tuple-db (ds/empty-db tuple-schema)]
              tx [[:sy/if-referrers :v ref [] flag]
                  [:sy/if-referrers :v ref [2] flag]
                  [:sy/if-referrers :v 1 [2 ref] flag]
                  [:sy/if-referrers :code "c" [ref] flag]
                  [:sy/if-referrers :key "missing" [ref] flag]]]
        (is (= unsupported (guard-throw-type db tx)) (pr-str tx))))
    (testing "the scalar lookups beside the tuple still resolve"
      (is (= [flag] (g/if-values tuple-db [:sy/if-values 2 :v [[:key "x"]] flag])))
      (is (= [flag] (g/if-referrers tuple-db [:sy/if-referrers :v [:key "x"] [[:code "c"]] flag]))))))

(deftest list-lookup-ref-test
  ;; review finding 2: a two-element list with a unique keyword attr is a
  ;; lookup ref and resolves alike on both runtimes
  (let [flag (rd "[:db/add 101 :flag true]")]
    (testing "the reviewer's cases apply"
      (is (= [flag] (g/if-values tuple-db (rd "[:sy/if-values (:code \"c\") :v [(:key \"x\")] [:db/add 101 :flag true]]"))))
      (is (= [flag] (g/if-values tuple-db (rd "[:sy/if-values 2 :v [(:key \"x\")] [:db/add 101 :flag true]]"))))
      ;; entity 1 holds no :v
      (is (= [flag] (g/if-values tuple-db (rd "[:sy/if-values (:key \"x\") :v [] [:db/add 101 :flag true]]"))))
      (is (= [] (g/if-values tuple-db (rd "[:sy/if-values (:key \"x\") :v [(:code \"c\")] [:db/add 101 :flag true]]")))))
    (testing "in if-referrers too"
      (is (= [flag] (g/if-referrers tuple-db (rd "[:sy/if-referrers :v (:key \"x\") [(:code \"c\")] [:db/add 101 :flag true]]"))))
      (is (= [] (g/if-referrers tuple-db (rd "[:sy/if-referrers :v (:key \"x\") [] [:db/add 101 :flag true]]")))))
    (testing "a list lookup with a refused value or attr"
      (is (= [] (g/if-values tuple-db (rd "[:sy/if-values 2 :v [(:key 7)] [:db/add 101 :flag true]]"))))
      (is (= [] (g/if-values tuple-db (rd "[:sy/if-values 2 :v [(:v \"x\")] [:db/add 101 :flag true]]"))))
      (is (= unsupported (guard-throw-type tuple-db (rd "[:sy/if-referrers :v (:key 7) [] [:db/add 101 :flag true]]")))))))
