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
;; made once per op call (keyer) and dropped with it, so each entity's key is
;; computed at most once per call however many paths reach it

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

(declare entity-key)

(declare value-key)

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

(defn- key-edges
  "the entities entity-key of e recurses into: the targets of its identity
  values that are refs, or ref components of a composite tuple"
  [kx e]
  (let [db (:db kx)
        [attr vs] (identity-values kx e)
        props (get (:schema db) attr)]
    (cond
      (= :db.type/ref (:db/valueType props))
      vs

      (:db/tupleAttrs props)
      (mapcat (fn [v]
                (when (sequential? v)
                  (keep (fn [[a x]]
                          (when (and (some? x) (ref-attr? db a)) x))
                        (map vector (:db/tupleAttrs props) v))))
              vs)

      :else nil)))

(defn- reach
  "every entity entity-key of e can visit, e included"
  [kx e]
  (cached kx [:reach e]
          (fn []
            (loop [todo [e]
                   seen #{e}]
              (if-let [x (peek todo)]
                (let [new (remove seen (key-edges kx x))]
                  (recur (into (pop todo) new) (into seen new)))
                seen)))))

(defn- min-value
  "[v key] for the value of attr among vs whose value-key is smallest (ties by
  the value itself); never chosen by entity id, so of several ref values the
  one whose target sorts first by value wins"
  [kx attr vs seen]
  (->> vs
       (map (fn [v] [v (value-key kx attr v seen)]))
       (sort (fn [[va ka] [vb kb]]
               (let [c (compare-values ka kb)]
                 (if (zero? c) (compare-values va vb) c))))
       (first)))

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
  (let [db (:db kx)
        props (get (:schema db) attr)]
    (cond
      (= :db.type/ref (:db/valueType props))
      (entity-key kx v seen)

      (and (:db/tupleAttrs props) (sequential? v))
      (mapv (fn [a x]
              (if (and (some? x) (ref-attr? db a))
                (entity-key kx x seen)
                x))
            (:db/tupleAttrs props) v)

      :else v)))

(defn- entity-key
  "entity e for the value order: its lookup ref with each ref value replaced
  by its target's entity-key, recursively down to scalars, and of several
  values of that attr the smallest such key; e's entity id on a cycle or when
  e has no lookup ref.

  The result depends on `seen` only through the entities in it that e can
  reach, so it is cached under e and those (none, on acyclic data)."
  [kx e seen]
  (let [r (reach kx e)
        seen-here (into #{} (filter r) seen)]
    (cached kx [:entity-key e seen-here]
            (fn []
              (if (contains? seen-here e)
                e
                (if-let [[attr vs] (identity-values kx e)]
                  [attr (second (min-value kx attr vs (conj seen-here e)))]
                  e))))))

(defn- id-key
  "id-attr's value id for the value order: a scalar id as itself, a ref id as
  its target's entity-key"
  [kx id-attr id]
  (value-key kx id-attr id #{}))

(defn- children
  "parent p's children holding id-attr, as [{:e :id :key :index}] ordered by
  (index, id), a ref id by its target's entity-key; children with no id-attr
  value are left out"
  [kx p parent-child-attr id-attr index-attr]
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
  shared among them, and a parent not visited is not renumbered."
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
  the parent's children renumbered 0..n-1 by (index, id)"
  [db [_op parent-ref parent-child-attr id-attr index-attr]]
  (if-let [p (resolve-entity db parent-ref)]
    (->> (children (keyer db) p parent-child-attr id-attr index-attr)
         (map :id)
         (renumber id-attr index-attr)
         (vec))
    []))

(defn retract-attr-of-children
  "[:sy/retract-attr-of-children parent-ref parent-child-attr id-attr attr]:
  retracts attr from every child of the parent holding id-attr, ordered by id,
  a ref id by its target's entity-key"
  [db [_op parent-ref parent-child-attr id-attr attr]]
  (if-let [p (resolve-entity db parent-ref)]
    (->> (ds/datoms db :eavt p parent-child-attr)
         (keep (fn [d] (attr-value db (:v d) id-attr)))
         (map (let [kx (keyer db)]
                (fn [id] {:key (id-key kx id-attr id) :id id})))
         (sort-by :key compare-values)
         (mapv (fn [{:keys [id]}] [:db.fn/retractAttribute [id-attr id] attr])))
    []))
