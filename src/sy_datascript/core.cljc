(ns sy-datascript.core
  (:require
   [clojure.math :refer [floor]]
   [com.rpl.specter :as sp :refer [setval srange before-index ALL NONE]]
   [datascript.core :as ds]
   [datascript.db :as db]
   [sy-datascript.apply-time-guards :as atg]
   [sy-datascript.apply-time-series :as ats]))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defn only-if-exists
  [db [_op attr id tx]]
  (let [matches (ds/datoms db :avet attr id)]
    (if (< 0 (count matches))
      [tx]
      [])))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defn get-parented-series
  "Returns a seq of [\"UUID string\" index-number]

   The set the query below returns, built in the same order so that it
   iterates alike (callers sort it with the stable sort-by second): every
   entity whose parent-id-attr equals parent-id-value is a parent; each child
   with both id-attr and index-attr gives every [id index] combination.

   Reads the parents through datascript's own search for that clause (:avet
   when parent-id-attr is indexed), then each parent's and child's datoms
   through :eavt, so it costs the children's datoms, not the module's. The
   query joins as follows, and the order here follows it: children by eid,
   then index values in index order, then id values in reverse index order
   (its hash join walks the earlier relation's matches newest first).

   Inputs the query treats specially run the query itself: a source that is
   not a datascript db (the query reads a collection of tuples); a nil or
   false argument, which it leaves unbound; a parent-child-attr that is not a
   ref; a ref parent-id-attr with a value that is not an entity id, which it
   resolves; a child ref value that is not an integer (2.0 is not entity 2 to
   the query's join, though it is to an :eavt lookup on the JVM)."
  [db parent-id-attr parent-id-value parent-child-attr
   id-attr index-attr]
  (or
   (when (and (ds/db? db)
              parent-id-attr parent-id-value parent-child-attr id-attr index-attr
              (db/ref? db parent-child-attr)
              (or (number? parent-id-value)
                  (not (db/ref? db parent-id-attr))))
     (let [parents (->> (db/-search db [nil parent-id-attr parent-id-value])
                        (filter #(= parent-id-value (:v %)))
                        (map :e))
           children (into []
                          (mapcat (fn [p] (map :v (db/-search db [p parent-child-attr]))))
                          parents)]
       (when (every? int? children)
         (into #{}
               (for [c (into (sorted-set) children)
                     :let [ids (map :v (db/-search db [c id-attr]))]
                     :when (seq ids)
                     i (map :v (db/-search db [c index-attr]))
                     id (reverse ids)]
                 [id i])))))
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
         id-attr index-attr)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defn new-item-in-series
  "Returns a tx vector with the new item's index set to the next available.
   
   New items with the same index-attr value as an existing item are not allowed.
   This is to prevent the same item from being added twice to the same series."
  [db [_op id-attr index-attr tx]]
  (assert (map? tx) "tx must be a map!")
  (let [series (ds/q '[:find ?item-uuid ?i
                       :in $ ?id-attr ?index-attr
                       :where
                       [?e ?id-attr ?item-uuid]
                       [?e ?index-attr ?i]]
                     db id-attr index-attr)
        ids (->> (map first series)
                 (into #{}))
        new-id (get tx id-attr)
        i (if (= 0 (count series))
            0
            (->> (map second series)
                 (reduce max)
                 (inc)))]
    (if (contains? ids new-id)
      []
      [(assoc tx index-attr i)])))

(defn new-item-in-parented-series
  "Returns a tx vector with the new item's index set to the next available.
   
   New items with the same index-attr value as an existing item are not allowed.
   This is to prevent the same item from being added twice to the same series."
  [db [_op parent-lookup-ref parent-child-attr id-attr index-attr tx]]
  (let [[parent-id-attr parent-id-value] parent-lookup-ref
        series (get-parented-series db parent-id-attr parent-id-value parent-child-attr
                                    id-attr index-attr)
        ids (->> (map first series)
                 (into #{}))
        new-id (get tx id-attr)
        n (if (= 0 (count series))
            0
            (->> (map second series)
                 (reduce max)
                 (inc)))]
    (if (contains? ids new-id)
      []
      [(assoc tx index-attr n)
       [:db/add parent-lookup-ref parent-child-attr [id-attr (get tx id-attr)]]])))

(defn reorder-item-in-series [db [_op id-attr index-attr id new-index]]
  (let [series (->> (ds/q '[:find ?item-uuid ?i
                            :in $ ?id-attr ?index-attr
                            :where
                            [?e ?id-attr ?item-uuid]
                            [?e ?index-attr ?i]]
                          db id-attr index-attr)
                    (sort-by second))]
    (if (= 0 (count series))
      []
      (let [new-index (min (dec (count series)) new-index)
            old-index (some (fn [[id* i]] (if (= id id*) i nil))
                            series)]
        (if (not old-index)
          []
          (->> (map first series)
               (setval [old-index] NONE)
               (setval [(srange new-index new-index)] [id])
               (map-indexed (fn [i id*] [:db/add [id-attr id*] index-attr i]))))))))

(defn reorder-item-in-parented-series
  [db [_op parent-lookup-ref parent-child-attr id-attr index-attr id new-index]]
  (let [[parent-id-attr parent-id-value] parent-lookup-ref
        series (->> (get-parented-series db parent-id-attr parent-id-value
                                         parent-child-attr id-attr index-attr)
                    (sort-by second))]
    (if (= 0 (count series))
      []
      (let [new-index (min (dec (count series)) new-index)
            old-index (some (fn [[id* i]] (if (= id id*) i nil))
                            series)]
        (if (not old-index)
          []
          (->> (map first series)
               (setval [old-index] NONE)
               (setval [(srange new-index new-index)] [id])
               (map-indexed (fn [i id*] [:db/add [id-attr id*] index-attr i]))))))))

(defn delete-item-in-series [db [_op id-attr index-attr id]]
  (let [series (->> (ds/q '[:find ?item-uuid ?i
                            :in $ ?id-attr ?index-attr
                            :where
                            [?e ?id-attr ?item-uuid]
                            [?e ?index-attr ?i]]
                          db id-attr index-attr)
                    (sort-by second))]
    (if (= 0 (count series))
      []
      (let [old-index (some (fn [[id* i]] (if (= id id*) i nil))
                            series)]
        (if (not old-index)
          []
          (->> (map first series)
               (setval [old-index] NONE)
               (map-indexed (fn [i id*] [:db/add [id-attr id*] index-attr i]))
               (into [[:db.fn/retractEntity [id-attr id]]])))))))

(defn delete-item-in-parented-series
  [db [_op parent-lookup-ref parent-child-attr id-attr index-attr id]]
  (let [[parent-id-attr parent-id-value] parent-lookup-ref
        series (->> (get-parented-series db parent-id-attr parent-id-value
                                         parent-child-attr id-attr index-attr)
                    (sort-by second))]
    (if (= 0 (count series))
      []
      (let [old-index (some (fn [[id* i]] (if (= id id*) i nil))
                            series)]
        (if (not old-index)
          []
          (->> (map first series)
               (setval [old-index] NONE)
               (map-indexed (fn [i id*] [:db/add [id-attr id*] index-attr i]))
               (into [[:db.fn/retractEntity [id-attr id]]])))))))

(defn migrate-item-across-parented-series
  [db [_op src-parent-lookup-ref dst-parent-lookup-ref parent-child-attr
       id-attr index-attr id new-index]]
  (let [[src-id-attr src-id-value] src-parent-lookup-ref
        src-series (->> (get-parented-series db src-id-attr src-id-value parent-child-attr
                                             id-attr index-attr)
                        (sort-by second))
        [dst-id-attr dst-id-value] dst-parent-lookup-ref
        dst-series (->> (get-parented-series db dst-id-attr dst-id-value parent-child-attr
                                             id-attr index-attr)
                        (sort-by second))]
    (if (= 0 (count src-series))
      []
      (let [old-index (some (fn [[id* i]] (if (= id id*) i nil))
                            src-series)]
        (if (not old-index)
          []
          (let [tx-data [[:db/retract
                          src-parent-lookup-ref parent-child-attr [id-attr id]]
                         [:db/add
                          dst-parent-lookup-ref parent-child-attr [id-attr id]]]
                ;; new src series indexes
                tx-data
                (into
                 tx-data
                 (->> (map first src-series)
                      (setval [old-index] NONE)
                      (map-indexed (fn [i id*] [:db/add [id-attr id*] index-attr i]))))

                ;; new dst series indexes
                new-index (min (count dst-series) new-index)
                tx-data
                (into
                 tx-data
                 (->> (map first dst-series)
                      (setval [(srange new-index new-index)] [id])
                      (map-indexed (fn [i id*] [:db/add [id-attr id*] index-attr i]))))]
            ; (prn tx-data)
            tx-data))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defn insert-item-into-parented-series
  [db [_op
       parent-lookup-ref parent-child-attr
       child-id-attr index-attr
       new-child-id idx]]
  (let [[parent-id-attr parent-id-value] parent-lookup-ref
        series (->> (get-parented-series db parent-id-attr parent-id-value
                                         parent-child-attr child-id-attr index-attr)
                    (sort-by second))
        curr-n (count series)
        idx (max 0 idx)
        idx (min curr-n idx)]
    (->> (map first series)
         (setval [(before-index idx)] new-child-id)
         (map-indexed (fn [i child-id] [:db/add [child-id-attr child-id] index-attr i]))
         (into [[:db/add parent-lookup-ref parent-child-attr [child-id-attr new-child-id]]]))))

(defn remove-item-in-parented-series
  [db [_op parent-lookup-ref parent-child-attr id-attr index-attr id]]
  (let [[parent-id-attr parent-id-value] parent-lookup-ref
        series (->> (get-parented-series db parent-id-attr parent-id-value
                                         parent-child-attr id-attr index-attr)
                    (sort-by second))]
    (if (= 0 (count series))
      []
      (let [old-index (some (fn [[id* i]] (if (= id id*) i nil))
                            series)
            child-ref [id-attr id]]
        (if (not old-index)
          []
          (->> (map first series)
               (setval [old-index] NONE)
               (map-indexed (fn [i id*] [:db/add [id-attr id*] index-attr i]))
               (into [[:db.fn/retractAttribute child-ref index-attr]
                      [:db/retract parent-lookup-ref parent-child-attr child-ref]])))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(def ^:dynamic *unix-timestamp*
  "This is in seconds. It may be in fractional seconds due to this being a JavaScript Number."
  nil)

(defn add-time-in-seconds [_db [_op attr tx]]
  (let [t (if-not (nil? *unix-timestamp*)
            *unix-timestamp*
            (-> #?(:cljs (js/Date.now) :clj (System/currentTimeMillis))
                (/ 1000)
                (floor)))]
    [(assoc tx attr t)]))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defn compare-and-swap [db [_op
                            entity-ref cas-attribute value
                            & txs]]
  (let [x (-> (ds/pull db [cas-attribute] entity-ref)
              (get cas-attribute)
              (or 0))]
    (if (= x value)
      (into [[:db/add entity-ref cas-attribute (inc x)]]
            txs)
      [])))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(declare eval-ops-loop)

(def ^:private entity-position-ops
  #{:db/add :db/retract
    :db.fn/retractAttribute :db/retractAttribute
    :db.fn/retractEntity :db/retractEntity
    :db.fn/cas :db/cas})

(defn- explicit-tempid? [x]
  (or (string? x)
      (and (number? x) (neg? x))))

(defn- ref-attr? [schema a]
  (= :db.type/ref (get-in schema [a :db/valueType])))

(defn- reverse-ref-attr?
  "True for :ns/_name when :ns/name is a ref attr."
  [schema a]
  (and (keyword? a)
       (= "_" (subs (name a) 0 (min 1 (count (name a)))))
       (ref-attr? schema (keyword (namespace a) (subs (name a) 1)))))

(defn- identity-attr? [schema a]
  (= :db.unique/identity (get-in schema [a :db/unique])))

(defn- ref-values
  "The values `v` of ref attr `a` stands for in a tx map, split as datascript
  splits them: a collection under a cardinality-many or reverse attr is many
  values unless it is a two-element lookup ref on an identity attr."
  [schema a v]
  (if (and (or (reverse-ref-attr? schema a)
               (= :db.cardinality/many (get-in schema [a :db/cardinality])))
           (coll? v)
           (not (map? v))
           (not (and (= 2 (count v))
                     (identity-attr? schema (first v)))))
    v
    [v]))

(defn- tempid-scan-txs
  "The txs and tx maps a :sy/* op carries, which the tempid check visits."
  [tx]
  (case (first tx)
    :sy/sequence (rest tx)
    (:sy/if-values :sy/if-referrers :sy/compare-and-swap) (drop 4 tx)
    (:sy/only-if-exists :sy/new-item-in-series) [(nth tx 3 nil)]
    :sy/new-item-in-parented-series [(nth tx 5 nil)]
    :sy/add-time-in-seconds [(nth tx 2 nil)]
    nil))

(defn- first-tx-tempid
  "The first explicit tempid in tx `x`, or nil: a string or negative id as a
  map's :db/id, in an op's entity position, or as a value of a ref or reverse
  ref attr in a map (nested entity maps too) or a :db/add. A list or vector
  value is a lookup ref, never a tempid; values of other attrs are data and
  not scanned. Scans in order (a map's :db/id, then its entries; an op's
  entity, then its value; a :sy/* op's carried txs) and stops at the first:
  map entries and ref values are stepped one at a time, so nothing after it
  is realized. Off an explicit stack of [kind seq], so nesting depth costs no
  stack."
  [schema x]
  (let [ref-like? (fn [a] (or (ref-attr? schema a) (reverse-ref-attr? schema a)))]
    (loop [stack (list [:txs (list x)])]
      (if-let [[kind items] (peek stack)]
        (if-let [items (seq items)]
          (let [item (first items)
                stack (conj (pop stack) [kind (rest items)])]
            (case kind
              :txs
              (cond
                (map? item)
                (if (explicit-tempid? (:db/id item))
                  (:db/id item)
                  (recur (conj stack [:entries (dissoc item :db/id)])))

                (and (vector? item) (contains? entity-position-ops (first item)))
                (let [e (second item)
                      a (nth item 2 nil)
                      v (nth item 3 nil)]
                  (cond
                    (explicit-tempid? e) e
                    (and (= :db/add (first item)) (ref-like? a) (explicit-tempid? v)) v
                    :else (recur stack)))

                (vector? item)
                (recur (conj stack [:txs (tempid-scan-txs item)]))

                :else
                (recur stack))

              :entries
              (let [[a v] item]
                (if (ref-like? a)
                  (recur (conj stack [:values (ref-values schema a v)]))
                  (recur stack)))

              :values
              (cond
                (map? item) (recur (conj stack [:txs (list item)]))
                (explicit-tempid? item) item
                :else (recur stack))))
          (recur (pop stack)))
        nil))))

(defn- assert-no-tempids-in-sequence
  "Throws when `tx` holds an explicit tempid (see first-tx-tempid)."
  [schema tx]
  (when-let [tempid (first-tx-tempid schema tx)]
    (throw (ex-info "Explicit tempids are not allowed inside :sy/sequence"
                    {:type :sy-datascript/tempid-in-sequence
                     :tempid tempid
                     :tx tx}))))

(defn- value-rank [x]
  (cond
    (nil? x) 0
    (boolean? x) 1
    (number? x) 2
    (string? x) 3
    (keyword? x) 4
    (symbol? x) 5
    (uuid? x) 6
    (inst? x) 7
    (sequential? x) 8
    :else 9))

(defn- value-compare
  "Total order on datom values that is the same on clj and cljs."
  [x y]
  (let [rx (value-rank x)
        ry (value-rank y)]
    (if (not= rx ry)
      (compare rx ry)
      (case rx
        6 (compare (str x) (str y))
        7 (compare (inst-ms x) (inst-ms y))
        8 (let [c (compare (count x) (count y))]
            (if (not= 0 c)
              c
              (or (some (fn [[a b]]
                          (let [c (value-compare a b)]
                            (when (not= 0 c) c)))
                        (map vector x y))
                  0)))
        9 (compare (pr-str x) (pr-str y))
        (compare x y)))))

(defn- net-datom
  "Folds one tx-report datom into `changes`, a map of [e a v] to added?. A
  datom that returns to its state in the starting db leaves the map."
  [changes datom]
  (let [k [(:e datom) (:a datom) (:v datom)]
        added (:added datom)]
    (if (contains? changes k)
      (if (= added (get changes k))
        changes
        (dissoc changes k))
      (assoc changes k added))))

(defn- identity-rank
  "How an identity attr ranks for naming an entity: 0 a scalar value, 1 a
  composite tuple, 2 a ref; nil when `a` is not a :db.unique/identity attr."
  [schema a]
  (let [props (get schema a)]
    (when (= :db.unique/identity (:db/unique props))
      (cond
        (contains? props :db/tupleAttrs) 1
        (= :db.type/ref (:db/valueType props)) 2
        :else 0))))

(defn- has-datoms? [db e]
  (some? (first (ds/datoms db :eavt e))))

(defn- anonymous-entity! [db-after e]
  (throw (ex-info "An entity created inside :sy/sequence needs a :db.unique/identity attribute"
                  {:type :sy-datascript/anonymous-entity-in-sequence
                   :entity (into {} (map (juxt :a :v)) (ds/datoms db-after :eavt e))})))

(defn- sequence-keys
  "Returns (key-of e), the value that names entity e in a sequence's output
  and orders it. An entity with datoms in `db` (it existed): its naming
  identity [attr value] there, else its eid, which is the same on every copy of
  one db. An entity with datoms only in `db-after` (created inside the
  sequence): \"sy.sequence/\" plus its naming identity, else it throws. An
  entity with no datoms in either: its eid. The naming identity is a scalar
  identity attr, then a composite tuple, then a ref whose value is written as
  the target's own key."
  [db db-after]
  (let [schema (:schema db)
        *cache (volatile! {})
        naming-identity
        (fn [key-of db* e visiting]
          (when-let [[rank a v]
                     (->> (ds/datoms db* :eavt e)
                          (keep (fn [d]
                                  (when-let [rank (identity-rank schema (:a d))]
                                    [rank (:a d) (:v d)])))
                          (sort-by (fn [[rank a _v]] [rank a]))
                          (first))]
            [a (case rank
                 ;; a ref, alone or as a tuple component, is written as its
                 ;; target's key
                 2 (key-of v (conj visiting e))
                 1 (mapv (fn [component-attr component]
                           (if (and (some? component) (ref-attr? schema component-attr))
                             (key-of component (conj visiting e))
                             component))
                         (get-in schema [a :db/tupleAttrs])
                         v)
                 v)]))
        key-of
        (fn key-of [e visiting]
          (if-let [k (get @*cache e)]
            k
            (let [existed? (has-datoms? db e)
                  created? (and (not existed?) (has-datoms? db-after e))]
              (if (contains? visiting e)
                ;; a cycle of ref identities: only existing entities fall back
                (if created? (anonymous-entity! db-after e) e)
                (let [k (cond
                          existed?
                          (or (naming-identity key-of db e visiting) e)

                          created?
                          (if-let [ident (naming-identity key-of db-after e visiting)]
                            (str "sy.sequence/" (pr-str ident))
                            (anonymous-entity! db-after e))

                          :else e)]
                  (vswap! *cache assoc e k)
                  k)))))]
    (fn [e] (key-of e #{}))))

(defn sequence-op
  "[:sy/sequence & txs]: applies each tx on the db-after of the ones before
  it and returns the net datoms that take `db` to the final db: retracts, then
  adds, each ordered by attr, value and entity, refs and entities by their
  value key (see sequence-keys)."
  [db [_op & txs]]
  (let [schema (:schema db)
        [db-after changes]
        (reduce
         (fn [[db* changes] tx]
           (assert-no-tempids-in-sequence schema tx)
           (let [report (ds/with db* (eval-ops-loop db* [tx]))]
             [(:db-after report)
              (reduce net-datom changes (:tx-data report))]))
         [db {}]
         txs)
        ref? (fn [a] (ref-attr? schema a))
        derived? (fn [a] (contains? (get schema a) :db/tupleAttrs))
        key-of (sequence-keys db db-after)
        name-of (fn [e]
                  (let [k (key-of e)]
                    (if (string? k) k e)))
        rows (->> changes
                  (remove (fn [[[_e a _v] _added]] (derived? a)))
                  (map (fn [[[e a v] added]]
                         {:added added
                          :tx [(if added :db/add :db/retract)
                               (name-of e) a (if (ref? a) (name-of v) v)]
                          :sort-key [a (if (ref? a) (key-of v) v) (key-of e)]}))
                  (sort (fn [r1 r2]
                          (let [c (compare (:added r1) (:added r2))]
                            (if (not= 0 c)
                              c
                              (value-compare (:sort-key r1) (:sort-key r2)))))))]
    (mapv :tx rows)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defn eval-tx [db tx]
  (cond
    (map? tx) [tx]
    (vector? tx)
    (let [[op] tx]
      (case op
        :sy/only-if-exists (only-if-exists db tx)
        :sy/compare-and-swap (compare-and-swap db tx)

        :sy/new-item-in-series (new-item-in-series db tx)
        :sy/reorder-item-in-series (reorder-item-in-series db tx)
        :sy/delete-item-in-series (delete-item-in-series db tx)

        :sy/new-item-in-parented-series (new-item-in-parented-series db tx)
        :sy/reorder-item-in-parented-series (reorder-item-in-parented-series db tx)
        :sy/delete-item-in-parented-series (delete-item-in-parented-series db tx)
        :sy/migrate-item-across-parented-series (migrate-item-across-parented-series db tx)

        :sy/insert-item-into-parented-series (insert-item-into-parented-series db tx)
        :sy/remove-item-in-parented-series (remove-item-in-parented-series db tx)

        :sy/add-time-in-seconds (add-time-in-seconds db tx)

        :sy/sequence (sequence-op db tx)

        :sy/detach-everywhere (ats/detach-everywhere db tx)
        :sy/renumber-series (ats/renumber-series db tx)
        :sy/renumber-children (ats/renumber-children db tx)
        :sy/retract-attr-of-children (ats/retract-attr-of-children db tx)

        :sy/retract-owned-content (atg/retract-owned-content db tx)
        :sy/if-values (atg/if-values db tx)
        :sy/if-referrers (atg/if-referrers db tx)

        [tx]))
    :else [tx]))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(def ops #{:sy/only-if-exists
           :sy/compare-and-swap

           :sy/new-item-in-series
           :sy/reorder-item-in-series
           :sy/delete-item-in-series

           :sy/new-item-in-parented-series
           :sy/reorder-item-in-parented-series
           :sy/delete-item-in-parented-series
           :sy/migrate-item-across-parented-series

           :sy/insert-item-into-parented-series
           :sy/remove-item-in-parented-series

           :sy/add-time-in-seconds

           :sy/sequence

           :sy/detach-everywhere
           :sy/renumber-series
           :sy/renumber-children
           :sy/retract-attr-of-children

           :sy/retract-owned-content
           :sy/if-values
           :sy/if-referrers})

(defn sy-op? [tx]
  (cond
    (map? tx) false
    (vector? tx) (let [[op] tx]
                   (contains? ops op))))

(def ^:private apply-time-ops
  #{:sy/sequence
    :sy/detach-everywhere
    :sy/renumber-series
    :sy/renumber-children
    :sy/retract-attr-of-children
    :sy/retract-owned-content
    :sy/if-values
    :sy/if-referrers})

(defn- inner-txs
  "The txs an op carries to apply later, or nil."
  [tx]
  (when (vector? tx)
    (case (first tx)
      :sy/sequence (rest tx)
      (:sy/if-values :sy/if-referrers :sy/compare-and-swap) (drop 4 tx)
      :sy/only-if-exists (when (< 3 (count tx)) [(nth tx 3)])
      nil)))

(defn- identity-cache
  "A mutable map keyed by identity, so a deep tx is never hashed or compared."
  []
  #?(:clj (java.util.IdentityHashMap.)
     :cljs (js/Map.)))

(defn- cached? [cache k]
  #?(:clj (.containsKey ^java.util.IdentityHashMap cache k)
     :cljs (.has cache k)))

(defn- cached [cache k]
  #?(:clj (.get ^java.util.IdentityHashMap cache k)
     :cljs (.get cache k)))

(defn- cache! [cache k v]
  #?(:clj (.put ^java.util.IdentityHashMap cache k v)
     :cljs (.set cache k v))
  v)

(defn- bottom-up
  "(value tx value-of) for the vector `tx`, where value-of gives the value of
  each of (children tx) and nil for a non-vector. Children come first, off an
  explicit stack rather than the call stack, so nesting depth costs no stack;
  `cache` holds each vector's value by identity, so each is computed once."
  [tx children value cache]
  (let [value-of (fn [c] (when (vector? c) (cached cache c)))]
    (loop [stack [tx]]
      (if-let [t (peek stack)]
        (if (cached? cache t)
          (recur (pop stack))
          (let [pending (into []
                              (filter (fn [c] (and (vector? c) (not (cached? cache c)))))
                              (children t))]
            (if (seq pending)
              (recur (into stack pending))
              (do (cache! cache t (value t value-of))
                  (recur (pop stack))))))
        (cached cache tx)))))

(defn- holds-apply-time-op?
  "True when `tx`, or a tx it carries at any depth, is an apply-time op."
  ([tx] (holds-apply-time-op? tx (identity-cache)))
  ([tx cache]
   (and (vector? tx)
        (bottom-up tx
                   (fn [t]
                     (when-not (contains? apply-time-ops (first t))
                       (inner-txs t)))
                   (fn [t value-of]
                     (or (contains? apply-time-ops (first t))
                         (boolean (some value-of (inner-txs t)))))
                   cache))))

(defn- own-series-targets
  "The series an op that carries no txs reads and writes."
  [tx]
  (case (first tx)
    (:sy/new-item-in-series
     :sy/reorder-item-in-series
     :sy/delete-item-in-series
     :sy/renumber-series)
    (let [[_op id-attr index-attr] tx]
      [[:series id-attr index-attr]])

    (:sy/new-item-in-parented-series
     :sy/reorder-item-in-parented-series
     :sy/delete-item-in-parented-series
     :sy/insert-item-into-parented-series
     :sy/remove-item-in-parented-series
     :sy/renumber-children)
    (let [[_op parent-lookup-ref parent-child-attr id-attr index-attr] tx]
      [[:parented parent-lookup-ref parent-child-attr id-attr index-attr]])

    :sy/migrate-item-across-parented-series
    (let [[_op src-parent-lookup-ref dst-parent-lookup-ref
           parent-child-attr id-attr index-attr] tx]
      (distinct [[:parented src-parent-lookup-ref parent-child-attr id-attr index-attr]
                 [:parented dst-parent-lookup-ref parent-child-attr id-attr index-attr]]))

    :sy/detach-everywhere
    (let [[_op parent-child-attr id-attr index-attr] tx]
      [[:parented-any parent-child-attr id-attr index-attr]])

    nil))

(defn- claims-carried?
  "True when an op claims the series of the txs it carries: elements of one
  sequence are separate batches, so the sequence only claims the union of
  what they touch; a guard claims what it may apply."
  [op guarded?]
  (case op
    (:sy/sequence :sy/if-values :sy/if-referrers) true
    (:sy/compare-and-swap :sy/only-if-exists) guarded?
    false))

(defn series-targets
  "The series `tx` reads and writes. `[:parented-any parent-child-attr id-attr
  index-attr]` stands for that series under any parent. With `guarded?`, the
  txs that :sy/compare-and-swap and :sy/only-if-exists carry count too; the
  check sets it only for a batch that holds an apply-time op, so batches of
  the older ops keep their result."
  ([tx] (series-targets tx false))
  ([tx guarded?]
   (when (vector? tx)
     (if-not (claims-carried? (first tx) guarded?)
       (own-series-targets tx)
       ;; the carried ops' targets, first seen first, depth first; off an
       ;; explicit stack, so nesting depth costs no stack
       (loop [stack (list tx)
              seen #{}
              targets []]
         (if (seq stack)
           (let [t (peek stack)
                 stack (pop stack)]
             (cond
               (not (vector? t))
               (recur stack seen targets)

               (claims-carried? (first t) guarded?)
               (recur (into stack (reverse (inner-txs t))) seen targets)

               :else
               (let [own (remove seen (own-series-targets t))]
                 (recur stack (into seen own) (into targets own)))))
           targets))))))

(defn- parented-any-target
  "The [:parented-any ...] target a parented or parented-any target falls under."
  [target]
  (case (first target)
    :parented (let [[_ _parent-lookup-ref parent-child-attr id-attr index-attr] target]
                [:parented-any parent-child-attr id-attr index-attr])
    :parented-any target
    nil))

(defn assert-safe-series-batch
  [tx-data]
  (let [guarded? (boolean (some holds-apply-time-op? tx-data))
        by-target
        (reduce
         (fn [acc [tx-index tx]]
           (reduce
            (fn [acc target]
              (update acc target (fnil conj [])
                      {:tx-index tx-index
                       :op (first tx)
                       :tx tx}))
            acc
            (series-targets tx guarded?)))
         {}
         (map-indexed vector tx-data))]
    (when-let [[target ops] (->> by-target
                                 (filter (fn [[_target ops]]
                                           (< 1 (count ops))))
                                 (first))]
      (throw (ex-info "Unsafe batched sy-datascript series operations"
                      {:type :sy-datascript/unsafe-series-batch
                       :target target
                       :ops ops})))
    ;; a [:parented-any ...] target conflicts with every other op on that
    ;; series under any parent
    (when-let [[target ops]
               (let [;; by-target's entries under each [:parented-any ...]
                     ;; target, in by-target's order: indexed once, not
                     ;; searched once per wildcard
                     by-wildcard (delay
                                   (reduce (fn [acc [target _ops :as entry]]
                                             (if-let [wildcard (parented-any-target target)]
                                               (update acc wildcard (fnil conj []) entry)
                                               acc))
                                           {}
                                           by-target))]
                 (->> (keys by-target)
                      (filter (fn [target] (= :parented-any (first target))))
                      (sort-by pr-str)
                      (keep (fn [wildcard]
                              (let [ops (->> (get @by-wildcard wildcard)
                                             (mapcat second)
                                             (sort-by :tx-index)
                                             (reduce (fn [acc op]
                                                       (if (= (:tx-index (peek acc)) (:tx-index op))
                                                         acc
                                                         (conj acc op)))
                                                     []))]
                                (when (< 1 (count ops))
                                  [wildcard ops]))))
                      (first)))]
      (throw (ex-info "Unsafe batched sy-datascript series operations"
                      {:type :sy-datascript/unsafe-series-batch
                       :target target
                       :ops ops})))))

(def ^:private no-claims [#{} #{}])

(defn- merge-claims
  "The union of claim sets (see claim-sets), into the largest one, so a chain
  shares its tail's sets.

  Bound: a target is copied only into a set at least twice the size of the
  one it came from, so at most log2(n) times: O(n log n) copies for n
  targets. A chain costs O(n); a balanced tree of n leaves costs
  (n / 2) log2(n), which is accepted."
  [claims]
  (if (empty? claims)
    no-claims
    (let [largest (apply max-key (fn [[targets _]] (count targets)) claims)]
      (reduce (fn [[targets classes] c]
                ;; skipping every occurrence of the largest is right for a
                ;; union, unlike in conflicting?, which counts occurrences
                (if (identical? c largest)
                  [targets classes]
                  [(into targets (first c)) (into classes (second c))]))
              largest
              claims))))

(defn- claim-sets
  "[targets classes] for `tx`: the set of series-targets and the set of
  their parented-any-targets, each vector's cached by identity in `cache`,
  which must serve this one `guarded?`."
  [tx guarded? cache]
  (if (vector? tx)
    (bottom-up tx
               (fn [t]
                 (when (claims-carried? (first t) guarded?)
                   (inner-txs t)))
               (fn [t value-of]
                 (if (claims-carried? (first t) guarded?)
                   (merge-claims (vec (keep value-of (inner-txs t))))
                   (let [own (own-series-targets t)]
                     [(set own) (into #{} (keep parented-any-target) own)])))
               cache)
    no-claims))

(defn- conflicting?
  "True when two of the txs whose claim sets these are would make
  assert-safe-series-batch throw: they share a target, or one claims a
  parented-any target the other falls under. Iterates all but the largest."
  [claims]
  (let [claims (filterv (fn [[targets _]] (seq targets)) claims)]
    (when (< 1 (count claims))
      ;; one op object at two positions shares one cached claim, yet is two
      ;; ops: set the largest apart by position, not identity
      (let [largest-at (apply max-key (fn [i] (count (first (nth claims i))))
                              (range (count claims)))
            [big-targets big-classes] (nth claims largest-at)
            hit? (fn [targets classes t]
                   (let [w (parented-any-target t)]
                     (or (contains? big-targets t)
                         (contains? targets t)
                         (and (some? w)
                              (if (= w t)
                                (or (contains? big-classes w) (contains? classes w))
                                (or (contains? big-targets w) (contains? targets w)))))))]
        (loop [claims (concat (subvec claims 0 largest-at)
                              (subvec claims (inc largest-at)))
               targets #{}
               classes #{}]
          (if-let [[ts cs] (first claims)]
            (or (boolean (some #(hit? targets classes %) ts))
                (recur (rest claims) (into targets ts) (into classes cs)))
            false))))))

(defn- pair-conflicting?
  "True when the txs whose claim sets `a` and `b` are conflict, as in
  conflicting?; iterates only the smaller."
  [a b]
  (let [[[small-targets] [big-targets big-classes]]
        (if (<= (count (first a)) (count (first b))) [a b] [b a])]
    (boolean
     (some (fn [t]
             (let [w (parented-any-target t)]
               (or (contains? big-targets t)
                   (and (some? w)
                        (if (= w t)
                          (contains? big-classes w)
                          (contains? big-targets w))))))
           small-targets))))

(defn- flatten-entries
  "The txs of entries `ids` in order, an evaluated entry by its outputs';
  off an explicit stack."
  [ids tx-of outputs-of]
  (loop [stack (into () (rseq ids))
         out (transient [])]
    (if-let [id (peek stack)]
      (if-let [outputs (outputs-of id)]
        (recur (into (pop stack) (rseq outputs)) out)
        (recur (pop stack) (conj! out (tx-of id))))
      (persistent! out))))

(defn eval-ops-loop
  "The plain datascript txs `input-tx-data` (any seqable) comes to, as a
  vector: each pass evaluates every sy op of the one before, in place, until
  none is left, checking each pass as assert-safe-series-batch would.

  Each tx is an entry; an evaluated entry's outputs are entries, and a plain
  tx's entry is final, so a pass touches only the sy ops. The check compares
  claim sets: on the first pass, or after a pass with no apply-time op, it
  compares every op of the pass; otherwise only ops one op output, since the
  earlier pass passed and a carried tx claims a subset of what its carrier
  did, plus the ops output that their carrier did not carry (as
  :sy/add-time-in-seconds can) with each other and, as one union, with every
  other op. When it finds a
  conflict, assert-safe-series-batch runs on the whole pass, so the throw is
  the same. Nesting depth costs no stack and work is near linear in the size
  of the input.

  For an input with more than one error, which one is thrown is not part of
  the contract when one of them comes from realizing a lazy seq that throws
  (a lazy batch, or a lazy value inside a tx): the input and the explicit
  tempid scan of :sy/sequence may be realized in another order than before,
  and chunked and unchunked seqs differ. An error raised while realizing a
  lazy value inside an op that is never evaluated (one a failing guard
  carries, say) may not surface at all; the loop before deep nesting raised
  some such errors while it scanned series targets. Otherwise, with a single
  error the throw is the same."
  [db input-tx-data]
  (let [txs (volatile! (transient []))
        outputs (volatile! (transient []))
        tx-of (fn [id] (nth @txs id))
        outputs-of (fn [id] (nth @outputs id))
        add! (fn [tx]
               (let [id (count @txs)]
                 (vswap! txs conj! tx)
                 (vswap! outputs conj! nil)
                 id))
        roots (mapv add! input-tx-data)
        holds-cache (identity-cache)
        claim-caches {true (identity-cache) false (identity-cache)}]
    (loop [;; [id parent-id carried?] of each sy op of this pass, in order
           pending (into [] (comp (filter #(sy-op? (tx-of %)))
                                  (map (fn [id] [id nil false])))
                         roots)
           checked-guarded? false]
      (when (seq pending)
        (let [guarded? (boolean (some (fn [[id]] (holds-apply-time-op? (tx-of id) holds-cache))
                                      pending))
              claims (fn [[id]] (claim-sets (tx-of id) guarded? (get claim-caches guarded?)))
              all? (not checked-guarded?)
              groups (filter #(< 1 (count %))
                             (if all? [pending] (partition-by second pending)))
              ;; an op output that its carrier did not carry may claim
              ;; anything: compare it with every other op of the pass
              fresh (when-not all?
                      (keep-indexed (fn [i [_id _parent carried? :as e]]
                                      (when-not carried?
                                        (let [c (claims e)]
                                          (when (seq (first c)) [i c]))))
                                    pending))]
          (when (or (some #(conflicting? (map claims %)) groups)
                    (and (seq fresh)
                         (or (conflicting? (map second fresh))
                             ;; every other op against the union of the
                             ;; fresh ones: each costs the smaller of its
                             ;; claims and the union, not one check per pair
                             (let [union (merge-claims (mapv second fresh))
                                   fresh-at (into #{} (map first) fresh)]
                               (some (fn [j]
                                       (and (not (contains? fresh-at j))
                                            (pair-conflicting? union (claims (nth pending j)))))
                                     (range (count pending)))))))
            (assert-safe-series-batch (flatten-entries roots tx-of outputs-of)))
          (recur
           (reduce
            (fn [next-pending [id]]
              (let [tx (tx-of id)
                    carried (identity-cache)
                    _ (doseq [c (inner-txs tx)] (cache! carried c true))
                    ids (mapv add! (eval-tx db tx))]
                (vswap! outputs assoc! id ids)
                (into next-pending
                      (comp (filter #(sy-op? (tx-of %)))
                            (map (fn [c] [c id (cached? carried (tx-of c))])))
                      ids)))
            []
            pending)
           guarded?))))
    (flatten-entries roots tx-of outputs-of)))

(defn with
  "Similar to datascript `with`, but supports Syandus extensions to the
  language."
  ([db tx-data] (with db tx-data nil))
  ([db tx-data tx-meta]
   (let [tx-data (eval-ops-loop db tx-data)]
     (ds/with db tx-data tx-meta))))

(defn sy-transact!
  "Similar to datascript or posh `transact!`, but supports Syandus extensions
  to the language."
  ([transact-fn *conn tx-data] (sy-transact! transact-fn *conn tx-data nil))
  ([transact-fn *conn tx-data tx-meta]
   (assert (vector? tx-data) "`tx-data` must be a vector!")
   (let [db @*conn
         tx-data (eval-ops-loop db tx-data)]
     (transact-fn *conn tx-data tx-meta))))

(def transact! "[conn tx-data tx-meta]"
  (partial sy-transact! ds/transact!))
