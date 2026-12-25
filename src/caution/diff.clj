(ns caution.diff
  (:require [caution.wire :as w]
            [clojure.string :as str])
  (:import [java.util ArrayList Iterator]))

(deftype Patch [^ArrayList ops next-id index echoes caps])

(defn- emit! [^Patch patch op]
  (.add ^ArrayList (.-ops patch) op))

(defn- index! [^Patch patch node]
  (vswap! (.-index patch) assoc! (:id node) node)
  node)

(defn- unindex! [^Patch patch node]
  (vswap! (.-index patch) dissoc! (:id node))
  (run! #(unindex! patch %) (:kids node)))

(defn- assign-ids
  [^Patch patch node]
  (let [id @(.-next-id patch)
        kids (:kids node)]
    (vreset! (.-next-id patch) (inc id))
    (index! patch (assoc node :id id :kids (if (seq kids) (mapv #(assign-ids patch %) kids) kids)))))

(defn- same?
  [a b]
  (or (identical? a b)
      (and (or (not (vector? a))
               (not (vector? b))
               (and (= (count a) (count b))
                    (or (zero? (count a)) (= (peek a) (peek b)))))
           (= a b))))

(defn- changed-arrays
  [old new]
  (reduce-kv (fn [changed n numbers] (if (same? numbers (get old n)) changed (assoc changed n numbers)))
             {}
             new))

(defn- diff-props
  [old new]
  (if (identical? old new)
    {}
    (let [changed (reduce-kv (fn [changed k _] (if (contains? new k) changed (assoc changed k nil)))
                             (reduce-kv (fn [changed k v] (if (same? v (get old k)) changed (assoc changed k v)))
                                        {}
                                        new)
                             old)
          arrays (get changed "arrays")]
      (if (and (map? arrays) (map? (get old "arrays")))
        (let [arrays (changed-arrays (get old "arrays") arrays)]
          (if (seq arrays)
            (assoc changed "arrays" arrays)
            (dissoc changed "arrays")))
        changed))))

(declare reconcile-node)

(defn- aligned?
  [olds news]
  (let [n (count news)]
    (and (= n (count olds))
         (loop [i 0]
           (or (= i n)
               (let [o (nth olds i)
                     c (nth news i)]
                 (and (or (identical? o c)
                          (and (= (:type o) (:type c)) (= (:key o) (:key c))))
                      (recur (inc i)))))))))

(defn- claim-old
  [olds news]
  (let [keyed (persistent!
               (reduce (fn [m o] (if-some [k (:key o)] (assoc! m [(:type o) k] o) m))
                       (transient {})
                       olds))]
    (loop [i 0, claims (transient []), taken (transient #{})]
      (if (= i (count news))
        (persistent! claims)
        (let [n (nth news i)
              o (if-some [k (:key n)]
                  (keyed [(:type n) k])
                  (let [o (nth olds i nil)]
                    (when (and o (nil? (:key o)) (= (:type o) (:type n))) o)))]
          (if (and o (not (taken (:id o))))
            (recur (inc i) (conj! claims o) (conj! taken (:id o)))
            (recur (inc i) (conj! claims nil) taken)))))))

(defn- rearrange-kids
  [^Patch patch parent-id olds news]
  (let [claims  (claim-old olds news)
        claimed (into #{} (keep :id) claims)
        kept    (filterv #(claimed (:id %)) olds)
        gone    (remove #(claimed (:id %)) olds)]
    (if (and (seq olds) (empty? kept) (contains? (.-caps patch) "clear"))
      (emit! patch {"op" "clear" "id" parent-id})
      (doseq [o gone] (emit! patch {"op" "remove" "id" (:id o)})))
    (run! #(unindex! patch %) gone)
    (loop [i 0, line 0, moved #{}, out []]
      (if (= i (count news))
        out
        (let [n (nth news i)]
          (if-let [o (nth claims i)]
            (let [merged (reconcile-node patch o n)
                  line (long (loop [k line] (if (moved (:id (nth kept k))) (recur (inc k)) k)))]
              (if (= (:id o) (:id (nth kept line)))
                (recur (inc i) (inc line) moved (conj out merged))
                (do (emit! patch {"op" "move" "id" (:id o) "parent" parent-id "index" i})
                    (recur (inc i) line (conj moved (:id o)) (conj out merged)))))
            (let [created (assign-ids patch n)]
              (emit! patch {"op" "insert" "parent" parent-id "index" i "node" (w/->wire created)})
              (recur (inc i) line moved (conj out created)))))))))

(defn- reconcile-kids
  [^Patch patch parent-id olds news]
  (cond
    (not (aligned? olds news)) (rearrange-kids patch parent-id olds news)
    (empty? news) news
    :else (loop [i 0, out (transient [])]
            (if (= i (count news))
              (persistent! out)
              (recur (inc i) (conj! out (reconcile-node patch (nth olds i) (nth news i))))))))

(defn- text-suffix
  [old new]
  (when (and (string? old) (string? new))
    (let [n (count old)]
      (when (and (pos? n)
                 (< n (count new))
                 (str/starts-with? new old)
                 (not (Character/isHighSurrogate (.charAt ^String old (dec n)))))
        (subs new n)))))

(defn- plain-span?
  [span]
  (and (map? span)
       (not (get span "underline"))
       (every? #(contains? #{nil ""} (get span %)) ["bg" "action" "tip"])))

(defn- same-start?
  [old new ^long n]
  (let [^Iterator in-old (.iterator ^Iterable old)
        ^Iterator in-new (.iterator ^Iterable new)]
    (loop [i 0]
      (or (= i n)
          (and (= (.next in-old) (.next in-new))
               (recur (inc i)))))))

(defn- spans-suffix
  [old new]
  (when (and (vector? old) (vector? new) (seq old) (<= (count old) (count new)))
    (let [k (dec (count old))
          was (peek old)
          now (nth new k)
          tail (subvec new (inc k))]
      (when (same-start? old new k)
        (if (= was now)
          (not-empty tail)
          (when (and (plain-span? was) (map? now) (= (dissoc was "text") (dissoc now "text")))
            (when-let [suffix (text-suffix (get was "text") (get now "text"))]
              (into [(assoc now "text" suffix)] tail))))))))

(defn- appended
  [type old-props changed]
  (case type
    "label" (when-let [suffix (text-suffix (get old-props "text") (get changed "text"))]
              ["text" suffix])
    "richtext" (when-let [suffix (spans-suffix (get old-props "spans") (get changed "spans"))]
                 ["spans" suffix])
    nil))

(defn- reconcile-node
  [^Patch patch old new]
  (if (and (nil? (.-echoes patch)) (some? (:form new)) (identical? (:form old) (:form new)))
    old
    (let [id (:id old)
          was (if-let [echo (get (.-echoes patch) id)]
                (merge (:props old) echo)
                (:props old))
          changed (diff-props was (:props new))
          [grown suffix] (when (and (seq changed) (contains? (.-caps patch) "append"))
                           (appended (:type old) was changed))
          changed (cond-> changed grown (dissoc grown))]
      (when (seq changed)
        (emit! patch {"op" "set" "id" id "p" changed}))
      (when grown
        (emit! patch {"op" "append" "id" id grown suffix}))
      (index! patch (assoc new :id id :kids (reconcile-kids patch id (:kids old) (:kids new)))))))

(defn reconcile
  "old tree (with ids, or nil) + new normalized tree -> {:tree :ops :next-id}.
  A root whose type or key changed can't be patched in place, so the caller
  gets :remount? and sends a fresh mount instead."
  ([old new next-id]
   (reconcile old new next-id (if old (w/index-tree old) {}) nil nil))
  ([old new next-id index echoes caps]
   (let [remount? (or (nil? old)
                      (not= (:type old) (:type new))
                      (not= (:key old) (:key new)))
         patch (Patch. (ArrayList.)
                       (volatile! next-id)
                       (volatile! (transient (if remount? {} index)))
                       (not-empty echoes)
                       caps)
         tree (if remount?
                (assign-ids patch new)
                (reconcile-node patch old new))]
     {:tree tree
      :ops (if remount? [] (vec (.-ops patch)))
      :next-id @(.-next-id patch)
      :index (persistent! @(.-index patch))
      :remount? remount?})))
