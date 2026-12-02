(ns sy-datascript.apply-time-guards
  "Apply-time guard ops: each reads the db it is applied to, so a saved op
  replayed after another author's change acts on what is there then.

  History replays every saved op forever, so an op's meaning is frozen at its
  first release. Every order here comes from values, never from set iteration
  or entity ids, so clj and cljs give the same vector."
  (:require
   [datascript.core :as ds]
   [datascript.db :as db]))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; value order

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

(defn compare-values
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
                          (let [c (compare-values a b)]
                            (when (not= 0 c) c)))
                        (map vector x y))
                  0)))
        9 (compare (pr-str x) (pr-str y))
        (compare x y)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; :sy/retract-owned-content

(defn retract-owned-content
  "[:sy/retract-owned-content tuple-id-attrs owner-ids]: retracts every entity
  whose value of an attr in `tuple-id-attrs` is a vector starting with one of
  `owner-ids`. Attrs in the order given, then values in value order."
  [db [_op tuple-id-attrs owner-ids]]
  (let [owners (set owner-ids)]
    (if (empty? owners)
      []
      (into []
            (mapcat
             (fn [attr]
               (->> (ds/datoms db :aevt attr)
                    (keep (fn [d]
                            (let [v (:v d)]
                              (when (and (vector? v)
                                         (seq v)
                                         (contains? owners (first v)))
                                v))))
                    (distinct)
                    (sort compare-values)
                    (map (fn [v] [:db/retractEntity [attr v]])))))
            tuple-id-attrs))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; :sy/if-referrers

(defn- portable-value
  "`x` as cljs would read it: cljs reads an edn character \\x as the string
  \"x\", so on clj a Character becomes its one-letter string. Any other value
  is itself."
  [x]
  #?(:clj (if (char? x) (str x) x)
     :cljs x))

(defn- referrer-target?
  "True for a value (after `portable-value`) whose `=` against any stored
  value gives the same answer on clj and cljs: a string, keyword, UUID or
  boolean. Numbers differ (1 and 1.0 are equal on cljs only, and cljs rounds
  2^53 neighbours together) and so do collections."
  [x]
  (or (string? x) (keyword? x) (uuid? x) (boolean? x)))

(defn- unsupported-target [attr target]
  (ex-info "Unsupported :sy/if-referrers target"
           {:type :sy-datascript/unsupported-referrer-target
            :attr attr
            :target target}))

(defn- lookup-ref?
  "True for a two-element lookup ref [attr value], a vector or a list."
  [ref]
  (and (sequential? ref) (= 2 (count ref))))

(defn- tuple-attr?
  "True when the schema declares `a` a tuple attr (:db.type/tuple or
  :db/tupleAttrs). Datascript resolves a lookup on one by its tuple path,
  which throws on clj and finds nothing on cljs for a scalar value, so the
  guards never pass one to datascript."
  [db a]
  (let [props (get (:schema db) a)]
    (or (= :db.type/tuple (:db/valueType props))
        (contains? props :db/tupleAttrs))))

(defn- check-ref!
  "Throws unless lookup ref `ref` names a supported lookup: its attr not a
  tuple attr and its value a supported target. Any other ref passes."
  [db attr ref]
  (when (and (lookup-ref? ref)
             (or (tuple-attr? db (first ref))
                 (not (referrer-target? (portable-value (second ref))))))
    (throw (unsupported-target attr ref))))

(defn- lookup-eid
  "The entity a lookup ref with a supported value names, through datascript's
  :avet. On clj a one-letter string also finds a stored Character, which cljs
  would have read as that string."
  [db [lookup-attr value]]
  (let [value (portable-value value)]
    (or (ds/entid db [lookup-attr value])
        #?(:clj (when (and (string? value) (= 1 (count value)))
                  (ds/entid db [lookup-attr (.charAt ^String value 0)]))))))

#?(:clj
   (defn- node-double
     "The double node's edn reader gives for the number clj read as `x`. Node
     reads a long, BigInt or BigDecimal as the nearest double, as `double`
     does. It reads a ratio n/d by reading n and d each as the nearest double
     and dividing, so 9007199254740992/9007199254740993 is 1.0 there, where
     the exact quotient rounds to 0.9999999999999999."
     [x]
     (if (ratio? x)
       (/ (double (numerator x)) (double (denominator x)))
       (double x))))

(defn- integral-id
  "The long a number names as an entity id, else nil: the double node's edn
  reader gives for it (see `node-double`), when integral and from 1 to
  datascript's highest entity id. 1.0, 2N, 2M and 4/2 give their integer;
  1.5, 3/2, NaN and Infinity give nil."
  [x]
  #?(:clj (let [d (node-double x)]
            (when (and (== d (Math/floor d)) (<= 1.0 d (double db/emax)))
              (long d)))
     :cljs (when (and (integer? x) (<= 1 x db/emax))
             x)))

(defn- exact-eid
  "The entity id `ref` names when it is an integer that holds at least one
  datom, else nil. A number is taken at the double node's edn reader gives
  for it (see `node-double`), which must be integral and from 1 to
  datascript's highest entity id. 1.0, 2N, 2M and 4/2 name the entity with
  that integer id; 1.5 and 3/2 name nothing. A lookup ref (its value checked
  by `check-ref!`) resolves through `lookup-eid`; an ident through datascript."
  [db ref]
  (let [e (cond
            (number? ref) (integral-id ref)

            (lookup-ref? ref) (lookup-eid db ref)

            :else (ds/entid db (portable-value ref)))]
    (when (and (integer? e)
               (first (ds/datoms db :eavt e)))
      e)))

(defn referrers
  "The set of entities e with a datom [e attr v]. For a ref `attr`, `v` is an
  entity id, read through :avet. For any other attr, one :aevt scan of all of
  `attr`'s datoms compared with `=`, after `portable-value` on both sides (so
  a clj Character matches its one-letter string): with values of mixed types
  in one attr, datascript's :avet order is not a consistent total order and a
  slice can miss an equal value. A nil `v` gives #{}."
  [db attr v]
  (cond
    (nil? v) #{}
    (db/ref? db attr) (into #{} (map :e) (ds/datoms db :avet attr v))
    :else (let [v (portable-value v)]
            (into #{}
                  (keep (fn [d] (when (= v (portable-value (:v d))) (:e d))))
                  (ds/datoms db :aevt attr)))))

(defn if-referrers
  "[:sy/if-referrers attr target expected-refs & txs]: `txs` only when the
  entities with a datom [e attr target] are exactly those `expected-refs`
  name; else [].

  On clj a Character, wherever it is a value (the target, a stored value, a
  lookup ref's value), counts as its one-letter string, as cljs reads it.

  Portability: for identical guard edn, read on each runtime, against
  databases holding equal datoms (values compared as node reads them), the
  guard decides alike on clj and cljs. Outside that contract is edn the two
  runtimes read or store differently before the guard runs: a Character and
  its string as two :db.unique attr values (one entity on node, two on clj),
  a Ratio or BigDecimal stored as a ref value (kept as is on clj, a double on
  node), and a ratio whose terms pass 2^53 and share a factor (the clj reader
  reduces it before the guard sees it, so its terms are not node's). Plain
  transactions diverge on such data too.

  For a ref `attr`, `target` and every expected ref must resolve to an
  integer entity id holding at least one datom, else the guard fails. A
  number is taken at the double node's edn reader gives for it (a ratio as
  its two terms read as doubles, then divided), which must be integral and
  from 1 to datascript's highest entity id (so 1.5 names nothing). A lookup ref
  [attr value], a two-element vector or list, resolves through datascript;
  its value must be a string, keyword, UUID or boolean and its attr must not
  be a tuple attr (:db.type/tuple or :db/tupleAttrs), else the guard throws
  (see below): numbers are refused there as 2^53 neighbours and 1 vs 1.0 do
  not agree on clj and cljs, and datascript resolves a scalar lookup on a
  tuple attr differently on each.
  An ident resolves through datascript. Referrers are read through :avet.

  For any other attr, `target` is the plain value and must be a string,
  keyword, UUID or boolean, the types whose `=` agrees on clj and cljs.
  Referrers are found by one scan of all of `attr`'s datoms, compared with
  `=`, never through :avet, so an indexed value attr costs a scan too. A
  value nobody holds has no referrers.

  An unsupported value target, lookup ref value or tuple-attr lookup ref, in
  the target or any expected ref, throws ex-info of :type
  :sy-datascript/unsupported-referrer-target, whatever the db holds.

  Empty `expected-refs` pass only when nothing has `target` under `attr`.

  Like every op, it reads the db as it stood before its batch, so a referrer
  added by an earlier tx of the same batch is not seen; inside a :sy/sequence
  it sees the elements before it."
  [db [_op attr target expected-refs & txs]]
  (let [ref? (db/ref? db attr)]
    (if ref?
      (check-ref! db attr target)
      (when-not (referrer-target? (portable-value target))
        (throw (unsupported-target attr target))))
    (run! (fn [ref] (check-ref! db attr ref)) expected-refs)
    (let [v (if ref? (exact-eid db target) (portable-value target))
          expected (map (fn [ref] (exact-eid db ref)) expected-refs)]
      (if (and (some? v)
               (every? some? expected)
               (= (set expected) (referrers db attr v)))
        (vec txs)
        []))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; :sy/if-values

(defn- values-eid
  "The entity id `ref` names for :sy/if-values, by the resolver
  :sy/if-referrers uses (`exact-eid`), else nil; it never throws for a value
  that resolver refuses. A number names an entity only when node reads it as
  an integral double from 1 to datascript's highest entity id (1.0 is 1; 1.5,
  NaN and Infinity name nothing). A two-element [attr value], a vector or a
  list, is a lookup ref only when `attr` is a keyword the schema declares
  :db/unique and not a tuple attr, and names an entity only when its value,
  a Character taken as its one-letter string, is a string, keyword, UUID or
  boolean. A keyword is an ident. Anything else (nil, a string,
  [42 \"x\"], a lookup on a non-unique, tuple or unknown attr, a collection
  of another size) names nothing."
  [db ref]
  (cond
    (lookup-ref? ref) (let [[lookup-attr value] ref]
                        (when (and (keyword? lookup-attr)
                                   (db/is-attr? db lookup-attr :db/unique)
                                   (not (tuple-attr? db lookup-attr))
                                   (referrer-target? (portable-value value)))
                          (exact-eid db ref)))
    (or (number? ref) (keyword? ref)) (exact-eid db ref)
    :else nil))

(defn if-values
  "[:sy/if-values entity-ref attr expected-refs & txs]: `txs` only when the
  entity exists, every expected ref resolves, and the entities `attr` points
  to are exactly those refs; else [].

  The entity ref and every expected ref resolve as in :sy/if-referrers, to an
  integer entity id holding at least one datom, else the guard fails: a
  number by the double node's edn reader gives for it (a ratio as its two
  terms read as doubles, then divided), which must be integral and from 1 to
  datascript's highest entity id, so 1.0 names entity 1 and 1.5 names
  nothing; a lookup ref (a two-element vector or list) through datascript,
  its value (a Character counts as its one-letter string) a string, keyword,
  UUID or boolean, and its attr a keyword the schema declares :db/unique and
  not a tuple attr; a keyword as an ident. Unlike :sy/if-referrers, a lookup
  value of another type (a number, a tuple, nil), a lookup on an attr that is
  not :db/unique (or not a keyword) or is a tuple attr, and any other ref fail
  the guard and never throw.

  The values `attr` holds are taken by the same numeric rule before the
  sets are compared, so a stored ref of 1.0 is entity 1 on both runtimes; a
  stored value that is not an integral id (1.5, out of range, not a number)
  matches no expected ref, and the guard fails.

  Portability: for identical guard edn, read on each runtime, against
  databases holding equal datoms (values compared as node reads them), the
  guard decides alike on clj and cljs. Outside that contract is edn the two
  runtimes read or store differently before the guard runs: a Character and
  its string as two :db.unique attr values (one entity on node, two on clj),
  a Ratio or BigDecimal stored as a ref value (kept as is on clj, a double on
  node), and a ratio whose terms pass 2^53 and share a factor (the clj reader
  reduces it before the guard sees it, so its terms are not node's). Plain
  transactions diverge on such data too."
  [db [_op entity-ref attr expected-refs & txs]]
  (let [e (values-eid db entity-ref)
        expected (map (fn [ref] (values-eid db ref)) expected-refs)]
    (if (and (some? e)
             (every? some? expected)
             (= (set expected)
                (set (map (fn [d] (let [v (:v d)] (when (number? v) (integral-id v))))
                          (ds/datoms db :eavt e attr)))))
      (vec txs)
      [])))
