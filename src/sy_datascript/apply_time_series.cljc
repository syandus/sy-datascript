(ns sy-datascript.apply-time-series
  "Apply-time series ops: each computes its datoms from the db it is applied
  to, so a saved op replayed after another author's change still leaves
  contiguous indexes.

  History replays every saved op forever, so an op's meaning is frozen at its
  first release. Every order here comes from values (index, then id), never
  from set iteration or entity ids, so clj and cljs give the same vector."
  (:require
   [datascript.core :as ds]))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; value order

(defn- value-rank
  [x]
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

(defn compare-values
  "a total order on values, the same on clj and cljs: by kind, then uuids by
  their string (clj orders them as signed longs), insts by millis and
  sequentials by count, then element by element, at any depth"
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
                          (let [c (compare-values a b)]
                            (when (not= 0 c) c)))
                        (map vector x y))
                  0)))
        9 (compare (pr-str x) (pr-str y))
        (compare x y)))))

(defn compare-index-id
  "orders [index id] pairs by index, then id; a nil index sorts last"
  [[index-a id-a] [index-b id-b]]
  (let [c (cond
            (and (nil? index-a) (nil? index-b)) 0
            (nil? index-a) 1
            (nil? index-b) -1
            :else (compare index-a index-b))]
    (if (zero? c)
      (compare-values id-a id-b)
      c)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; db helpers

(defn- attr-value
  "the value of a cardinality-one attr on entity e, or nil"
  [db e attr]
  (:v (first (ds/datoms db :eavt e attr))))

(defn- resolve-entity
  "the entity id of ref when it names an entity holding any datom, else nil"
  [db ref]
  (when-let [e (ds/entid db ref)]
    (when (seq (ds/datoms db :eavt e))
      e)))

(defn- ref-attr?
  [db attr]
  (= :db.type/ref (get-in (:schema db) [attr :db/valueType])))

(defn- renumber
  [id-attr index-attr ids]
  (map-indexed (fn [i id] [:db/add [id-attr id] index-attr i]) ids))

;; value keys are computed through a keyer, {:db db :cache volatile-map},
;; made once per op call (keyer) and dropped with it.
;;
;; an entity's key depends on the path that reached it: an entity already on
;; the path (`seen`) keys as its entity id. so each key is cached with the
;; facts about `seen` its computation consulted ({entity on-path?}), and is
;; reused for any later `seen` agreeing on all of them. that gives the key the
;; plain recursion would, but computes it once per distinct set of consulted
;; facts instead of once per path, which on cyclic alias graphs is the
;; difference between linear and exponential

(defn- keyer [db]
  {:db db
   :cache (volatile! {})})

(defn- cached
  "the value under k in kx's cache, computing it with (f) on a miss"
  [kx k f]
  (let [cache (:cache kx)]
    (if-let [[_ v] (find @cache k)]
      v
      (let [v (f)]
        (vswap! cache assoc k v)
        v))))

(declare entity-key+deps)

(defn- identity-values
  "[attr values] for the first unique attr (by name) entity e holds, or nil"
  [kx e]
  (cached kx [:identity-values e]
          (fn []
            (let [db (:db kx)]
              (->> (:schema db)
                   (keep (fn [[attr props]]
                           (when (:db/unique props) attr)))
                   (sort compare-values)
                   (some (fn [attr]
                           (when-let [vs (seq (map :v (ds/datoms db :eavt e attr)))]
                             [attr vs]))))))))

(defn- value-key+deps
  "[key deps]: attr's value v for the value order under seen, a ref as its
  target's entity-key and likewise each ref component of a composite tuple;
  deps are the {entity on-path?} facts about seen the key depends on"
  [kx attr v seen]
  (let [db (:db kx)
        props (get (:schema db) attr)]
    (cond
      (= :db.type/ref (:db/valueType props))
      (entity-key+deps kx v seen)

      (and (:db/tupleAttrs props) (sequential? v))
      (reduce (fn [[k deps] [a x]]
                (if (and (some? x) (ref-attr? db a))
                  (let [[xk xdeps] (entity-key+deps kx x seen)]
                    [(conj k xk) (merge deps xdeps)])
                  [(conj k x) deps]))
              [[] {}]
              (map vector (:db/tupleAttrs props) v))

      :else [v {}])))

(defn- min-value+deps
  "[[v key] deps]: of attr's values vs, the one whose value-key is smallest
  (ties by the value itself), never chosen by entity id.

  A ref value on the path or with no lookup ref keys as its entity id, a
  number, which sorts before every other ref key (a vector); when there is
  one, the smallest such id wins and the others need no key"
  [kx attr vs seen]
  (let [db (:db kx)
        by-key (fn [[va ka] [vb kb]]
                 (let [c (compare-values ka kb)]
                   (if (zero? c) (compare-values va vb) c)))
        ref? (= :db.type/ref (get-in (:schema db) [attr :db/valueType]))
        terminal? (fn [v]
                    (or (contains? seen v) (nil? (identity-values kx v))))
        terminals (when ref? (filter terminal? vs))]
    (if (seq terminals)
      (let [v (first (sort compare-values terminals))]
        [[v v]
         (into {}
               (keep (fn [v]
                       (when (identity-values kx v)
                         [v (contains? seen v)])))
               vs)])
      (let [keyed (map (fn [v]
                         (let [[k deps] (value-key+deps kx attr v seen)]
                           [v k deps]))
                       vs)]
        [(first (sort by-key (map (fn [[v k _]] [v k]) keyed)))
         (reduce merge {} (map #(nth % 2) keyed))]))))

(defn- entity-key+deps
  "[key deps]: entity e for the value order under seen: its lookup ref with
  each ref value replaced by its target's entity-key, recursively down to
  scalars, and of several values of that attr the smallest such key; e's
  entity id when e is on the path (seen) or has no lookup ref. deps are the
  {entity on-path?} facts about seen the key depends on.

  Cached under e with the deps of its own computation (e itself excluded: it
  is always on the path below e), reused for any seen agreeing on them."
  [kx e seen]
  (if (contains? seen e)
    [e {e true}]
    (let [cache (:cache kx)
          agrees? (fn [deps]
                    (every? (fn [[x on-path?]] (= on-path? (contains? seen x)))
                            deps))
          hit (some (fn [entry] (when (agrees? (:deps entry)) entry))
                    (get @cache [:entity-key e]))]
      (if hit
        [(:key hit) (assoc (:deps hit) e false)]
        (let [[k deps] (if-let [[attr vs] (identity-values kx e)]
                         (let [[[_v mk] deps] (min-value+deps kx attr vs (conj seen e))]
                           [[attr mk] deps])
                         [e {}])
              deps (dissoc deps e)]
          (vswap! cache update [:entity-key e] (fnil conj []) {:deps deps :key k})
          [k (assoc deps e false)])))))

(defn- min-value
  "[v key] for the value of attr among vs whose value-key is smallest (ties by
  the value itself); never chosen by entity id, so of several ref values the
  one whose target sorts first by value wins"
  [kx attr vs seen]
  (first (min-value+deps kx attr vs seen)))

(defn- lookup-ref
  "a lookup ref naming entity e by the first unique attr (by name) it holds,
  with its smallest value by value-key, or nil"
  [kx e]
  (when-let [[attr vs] (identity-values kx e)]
    [attr (first (min-value kx attr vs #{e}))]))

(defn- value-key
  "attr's value v for the value order: a ref as its target's entity-key, and
  likewise each ref component of a composite tuple"
  [kx attr v seen]
  (first (value-key+deps kx attr v seen)))

(defn- entity-key
  "entity e for the value order: its lookup ref with each ref value replaced
  by its target's entity-key, recursively down to scalars, and of several
  values of that attr the smallest such key; e's entity id on a cycle (e in
  seen) or when e has no lookup ref"
  [kx e seen]
  (first (entity-key+deps kx e seen)))

(defn- id-key
  "id-attr's value id for the value order: a scalar id as itself, a ref id as
  its target's entity-key"
  [kx id-attr id]
  (value-key kx id-attr id #{}))

(defn- assert-children-have-ids
  "throws :sy-datascript/child-without-id when parent p holds, through
  parent-child-attr, a child with no id-attr value: such a child cannot be
  ordered or named, and leaving it out would leave its index colliding with a
  renumbered sibling's"
  [db p parent-child-attr id-attr]
  (when-let [c (->> (ds/datoms db :eavt p parent-child-attr)
                    (map :v)
                    (remove (fn [c] (some? (attr-value db c id-attr))))
                    (first))]
    (throw (ex-info "A child in an apply-time series op has no id"
                    {:type :sy-datascript/child-without-id
                     :parent p
                     :child c
                     :parent-child-attr parent-child-attr
                     :id-attr id-attr}))))

(defn- children
  "parent p's children, as [{:e :id :key :index}] ordered by (index, id), a
  ref id by its target's entity-key; throws :sy-datascript/child-without-id
  when one has no id-attr value"
  [kx p parent-child-attr id-attr index-attr]
  (assert-children-have-ids (:db kx) p parent-child-attr id-attr)
  (let [db (:db kx)]
    (->> (ds/datoms db :eavt p parent-child-attr)
         (keep (fn [d]
                 (let [c (:v d)
                       id (attr-value db c id-attr)]
                   (when (some? id)
                     {:e c
                      :id id
                      :key (id-key kx id-attr id)
                      :index (attr-value db c index-attr)}))))
         (sort-by (juxt :index :key) compare-index-id)
         (vec))))

(defn- compare-parent-keys
  [[ref-a & more-a] [ref-b & more-b]]
  (let [c (cond
            (and ref-a ref-b) (compare-values ref-a ref-b)
            ref-a -1
            ref-b 1
            :else 0)]
    (if (zero? c)
      (compare-values (vec more-a) (vec more-b))
      c)))

(defn- parent-key
  "a value-only sort key for parent p: its entity-key (nil when it has no
  lookup ref), its children's ids in order, then its [attr value] pairs, a
  ref value written as its target's entity-key (nil when the target has no
  lookup ref)"
  [kx p parent-child-attr id-attr index-attr]
  (let [db (:db kx)]
    [(when (lookup-ref kx p)
       (entity-key kx p #{}))
     (mapv :key (children kx p parent-child-attr id-attr index-attr))
     (->> (ds/datoms db :eavt p)
          (map (fn [d]
                 [(:a d) (if (ref-attr? db (:a d))
                           (when (lookup-ref kx (:v d))
                             (entity-key kx (:v d) #{p}))
                           (value-key kx (:a d) (:v d) #{p}))]))
          (sort compare-values)
          (vec))]))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; ops

(defn detach-everywhere
  "[:sy/detach-everywhere parent-child-attr id-attr index-attr id]: takes
  child [id-attr id] out of every parent holding it when applied, renumbering
  each parent's other children 0..n-1 by (index, id).

  Parents come in value order (parent-key): lookup ref, then children ids,
  then attr values, each ref written as its target's lookup ref with refs
  inside replaced the same way, recursively (an entity id only on a cycle or
  for a target with no lookup ref inside an identity). Only parents equal on
  every value fall back to entity id order; their expansions differ only in
  that id. Each parent is named by its lookup ref, else its entity id.

  Precondition: no surviving child of a parent holding the child is held
  through parent-child-attr by any other parent, whether this op visits that
  parent or not. Such a child has one index-attr value, which cannot be
  contiguous in two series; that data is already inconsistent and this op
  does not repair it. The output stays deterministic: each visited parent is
  renumbered in value order, the last visited parent's index wins for a child
  shared among them, and a parent not visited is not renumbered.

  Throws :sy-datascript/child-without-id when a parent holding the child
  holds another child with no id-attr value."
  [db [_op parent-child-attr id-attr index-attr id]]
  (let [kx (keyer db)
        child-ref [id-attr id]
        child (resolve-entity db child-ref)]
    (if-not child
      []
      (let [parents (->> (ds/q '[:find [?p ...]
                                 :in $ ?pca ?c
                                 :where [?p ?pca ?c]]
                               db parent-child-attr child)
                         (map (fn [p]
                                {:p p
                                 :ref (lookup-ref kx p)
                                 :key (parent-key kx p parent-child-attr
                                                  id-attr index-attr)}))
                         ;; entity ids only break ties between parents
                         ;; equal on every value; sort-by is stable
                         (sort-by :p)
                         (sort-by :key compare-parent-keys))]
        (into [[:db.fn/retractAttribute child-ref index-attr]]
              (mapcat (fn [{:keys [p ref]}]
                        (let [parent-ref (or ref p)]
                          (cons [:db/retract parent-ref parent-child-attr child-ref]
                                (->> (children kx p parent-child-attr id-attr index-attr)
                                     (remove #(= child (:e %)))
                                     (map :id)
                                     (renumber id-attr index-attr))))))
              parents)))))

(defn renumber-series
  "[:sy/renumber-series id-attr index-attr]: every entity holding both attrs,
  renumbered 0..n-1 by (index, id), a ref id by its target's entity-key"
  [db [_op id-attr index-attr]]
  (->> (ds/datoms db :aevt id-attr)
       (keep (let [kx (keyer db)]
               (fn [d]
                 (let [index (attr-value db (:e d) index-attr)]
                   (when (some? index)
                     {:index index
                      :key (id-key kx id-attr (:v d))
                      :id (:v d)})))))
       (sort-by (juxt :index :key) compare-index-id)
       (map :id)
       (renumber id-attr index-attr)
       (vec)))

(defn renumber-children
  "[:sy/renumber-children parent-ref parent-child-attr id-attr index-attr]:
  the parent's children renumbered 0..n-1 by (index, id); throws
  :sy-datascript/child-without-id when one has no id-attr value"
  [db [_op parent-ref parent-child-attr id-attr index-attr]]
  (if-let [p (resolve-entity db parent-ref)]
    (->> (children (keyer db) p parent-child-attr id-attr index-attr)
         (map :id)
         (renumber id-attr index-attr)
         (vec))
    []))

(defn retract-attr-of-children
  "[:sy/retract-attr-of-children parent-ref parent-child-attr id-attr attr]:
  retracts attr from every child of the parent, ordered by id, a ref id by its
  target's entity-key; throws :sy-datascript/child-without-id when one has no
  id-attr value"
  [db [_op parent-ref parent-child-attr id-attr attr]]
  (if-let [p (resolve-entity db parent-ref)]
    (->> (do (assert-children-have-ids db p parent-child-attr id-attr)
             (ds/datoms db :eavt p parent-child-attr))
         (keep (fn [d] (attr-value db (:v d) id-attr)))
         (map (let [kx (keyer db)]
                (fn [id] {:key (id-key kx id-attr id) :id id})))
         (sort-by :key compare-values)
         (mapv (fn [{:keys [id]}] [:db.fn/retractAttribute [id-attr id] attr])))
    []))
