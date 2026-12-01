(ns sy-datascript.apply-time-guards
  "Apply-time guard ops: each reads the db it is applied to, so a saved op
  replayed after another author's change acts on what is there then.

  History replays every saved op forever, so an op's meaning is frozen at its
  first release. Every order here comes from values, never from set iteration
  or entity ids, so clj and cljs give the same vector."
  (:require
   [datascript.core :as ds]))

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
;; :sy/if-values

(defn- existing-eid
  "The entity id `ref` names when it holds at least one datom, else nil."
  [db ref]
  (when-let [e (ds/entid db ref)]
    (when (first (ds/datoms db :eavt e))
      e)))

(defn if-values
  "[:sy/if-values entity-ref attr expected-refs & txs]: `txs` only when the
  entity exists, every expected ref resolves, and the entities `attr` points
  to are exactly those refs; else []."
  [db [_op entity-ref attr expected-refs & txs]]
  (let [e (existing-eid db entity-ref)
        expected (map (fn [ref] (existing-eid db ref)) expected-refs)]
    (if (and (some? e)
             (every? some? expected)
             (= (set expected)
                (set (map :v (ds/datoms db :eavt e attr)))))
      (vec txs)
      [])))
