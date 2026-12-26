(ns caution.wire
  (:require [clojure.string :as str])
  (:import [java.util Iterator]
           [java.util.concurrent ConcurrentHashMap]))

(def ^:private event-props
  {:on-click        "click"
   :on-toggle       "toggle"
   :on-input        "input"
   :on-commit       "commit"
   :on-submit       "submit"
   :on-select       "select"
   :on-dismiss      "dismiss"
   :on-sort         "sort"
   :on-row-select   "row-select"
   :on-row-activate "row-activate"
   :on-cell-activate "cell-activate"
   :on-split-resize "split-resize"
   :on-context      "context"
   :on-nav          "nav"
   :on-large-paste  "large-paste"
   :on-height       "height"
   :on-row-toggle   "row-toggle"
   :on-pop-menu     "pop-menu"
   :on-term-input   "term-input"
   :on-term-mouse   "term-mouse"
   :on-term-focus   "term-focus"
   :on-grid-size    "grid-size"
   :on-span-click   "span-click"
   :on-col-resize   "col-resize"
   :on-tab          "tab"
   :on-pick         "pick"
   :on-clock        "clock"
   :on-drag-to      "drag"
   :on-drop         "drop"
   :on-wheel        "wheel"
   :on-right-pick   "rpick"
   :on-right-drag-to "rdrag"
   :on-right-drop   "rdrop"})

(defn kebab->camel
  [s]
  (let [[head & tail] (str/split s #"-")]
    (apply str head (map str/capitalize tail))))

(def ^:private ^ConcurrentHashMap camel-names (ConcurrentHashMap.))

(def ^:private max-camel-names 4096)

(defn- prop-name [k]
  (let [^String s (name k)]
    (if (neg? (.indexOf s (int \-)))
      s
      (or (.get camel-names s)
          (let [camel (kebab->camel s)]
            (when (< (.size camel-names) max-camel-names)
              (.put camel-names s camel))
            camel)))))

(defn- prop-value
  [v]
  (cond
    (string? v) v
    (keyword? v) (name v)
    (map? v) (reduce-kv (fn [m k x] (assoc m (prop-name k) (prop-value x))) {} v)
    (or (sequential? v) (set? v)) (mapv prop-value v)
    (and (float? v) (or (Double/isNaN v) (Double/isInfinite v)))
    (throw (IllegalArgumentException. (str v " has no JSON form")))
    (or (nil? v) (number? v) (boolean? v) (symbol? v) (uuid? v) (inst? v)) v
    :else (throw (IllegalArgumentException.
                  (if (fn? v) "a function is not data" (str "a " (.getName (class v)) " is not data"))))))

(defn- shared-prefix
  [a b]
  (let [^Iterator in-a (.iterator ^Iterable a)
        ^Iterator in-b (.iterator ^Iterable b)]
    (loop [n 0]
      (if (and (.hasNext in-a) (.hasNext in-b) (identical? (.next in-a) (.next in-b)))
        (recur (inc n))
        n))))

(defn- continued-value
  [v was was-wire]
  (cond
    (identical? v was) was-wire
    (and (vector? v) (vector? was) (vector? was-wire) (= (count was) (count was-wire)))
    (let [n (shared-prefix v was)
          kept (cond
                 (= n (count was)) was-wire
                 (= n (dec (count was))) (pop was-wire))]
      (cond
        (nil? kept) (prop-value v)
        (= n (count v)) kept
        :else (into kept (map prop-value) (subvec v n))))
    :else (prop-value v)))

(def ^:private derived-props #{"on" "selectionContext"})

(defn- attrs-of [form]
  (when (vector? form)
    (let [attrs (nth form 1 nil)]
      (when (map? attrs) attrs))))

(defn- describe [form]
  (let [k (:key (attrs-of form))]
    (pr-str (cond-> [(nth form 0)] (some? k) (conj {:key k})))))

(defn- number-list
  [v]
  (if (and (sequential? v) (every? #(and (number? %) (Double/isFinite (double %))) v))
    (vec v)
    (throw (IllegalArgumentException. "an array is a list of finite numbers"))))

(defn- arrays-value
  [v was was-wire]
  (if (map? v)
    (reduce-kv (fn [arrays k numbers]
                 (let [n (prop-name k)]
                   (cond
                     (nil? numbers) arrays
                     (and (map? was) (identical? numbers (get was k)) (contains? was-wire n))
                     (assoc arrays n (get was-wire n))
                     :else (assoc arrays n (number-list numbers)))))
               {}
               v)
    (throw (IllegalArgumentException. "arrays are lists of numbers by name"))))

(defn- wire-value
  [form k v was was-wire]
  (try
    (cond
      (identical? k :arrays) (arrays-value v was was-wire)
      (and (coll? v) (some? was-wire)) (continued-value v was was-wire)
      :else (prop-value v))
    (catch Exception e
      (throw (ex-info (format "caution: %s has a %s that cannot be sent: %s"
                              (describe form) k (.getMessage e))
                      {:form form :prop k}
                      e)))))

(defn- wire-props
  [form attrs base prev]
  (let [was-attrs (attrs-of (:form prev))
        was-props (:props prev)]
    (persistent!
     (reduce-kv
      (fn [props k v]
        (cond
          (or (nil? v) (identical? k :key) (identical? k :rows)
              (identical? k :selection-context) (contains? event-props k))
          props

          (str/starts-with? (name k) "on-")
          (throw (ex-info (format "caution: %s has %s, which is not an event" (describe form) k)
                          {:form form :prop k}))

          :else
          (let [n (prop-name k)]
            (assoc! props n (wire-value form k v
                                        (get was-attrs k)
                                        (when-not (derived-props n) (get was-props n)))))))
      (transient base)
      attrs))))

(defn- handlers-of [attrs]
  (reduce-kv (fn [handlers k f]
               (if-let [event (event-props k)]
                 (assoc handlers event f)
                 handlers))
             {}
             attrs))

(def ^:private tag-aliases
  "Sugar for widget types that the protocol distinguishes by a prop."
  {:hsplit {:type "split" :props {"axis" "h"}}
   :vsplit {:type "split" :props {"axis" "v"}}})

(def ^:private fill-anchors
  {"left" 0 "right" 0 "top" 0 "bottom" 0})

(defn- type-defaults
  [type props]
  (if (and (= type "dialog")
           (not (contains? props "anchor"))
           (not (contains? props "frame")))
    (assoc props "anchor" fill-anchors)
    props))

(defn- selection-context
  "Selection menu items -> [wire-items handler]. Items are
  {:title _ :on-pick (fn [state start end])} or {:sep true}, numbered 1.. in
  order like menu items, and the client sends back the id with the selection's
  start and end"
  [items]
  (let [[specs picks] (reduce (fn [[specs picks] {:keys [title sep on-pick]}]
                                (if sep
                                  [(conj specs {"sep" true}) picks]
                                  (let [id (inc (count picks))]
                                    [(conj specs {"id" id "title" title}) (conj picks on-pick)])))
                              [[] []]
                              items)]
    [specs
     (fn [state v]
       (let [id (get v "id")
             f (when (and (integer? id) (<= 1 id (count picks))) (nth picks (dec id)))]
         (if f (f state (get v "start") (get v "end")) state)))]))

(defn- subscriptions [handlers rows]
  (let [events (keys handlers)
        events (if (contains? handlers "row-toggle")
                 (distinct (replace {"row-toggle" "toggle"} events))
                 events)
        events (if (next events) (vec (sort events)) (vec events))]
    (if (and rows (not (contains? handlers "visible-range")))
      (conj events "visible-range")
      events)))

(declare normalize)

(defn- normalize-kids
  [form from prev-kids]
  (let [n (count form)
        add (fn [kids child]
              (if (nil? child)
                kids
                (conj! kids (normalize child (nth prev-kids (count kids) nil)))))]
    (if (= from n)
      []
      (loop [i from, kids (transient [])]
        (if (= i n)
          (persistent! kids)
          (let [child (nth form i)]
            (recur (inc i)
                   (if (and (sequential? child) (not (vector? child)))
                     (reduce add kids child)
                     (add kids child)))))))))

(defn- build [form prev]
  (let [tag (nth form 0)
        attrs (attrs-of form)
        alias (tag-aliases tag)
        type (or (:type alias) (name tag))
        [sel-specs sel-handler] (some-> (:selection-context attrs) selection-context)
        handlers (cond-> (handlers-of attrs)
                   sel-handler (assoc "selection-context" sel-handler))
        rows (:rows attrs)
        k (:key attrs)
        subs (subscriptions handlers rows)
        props (cond-> (wire-props form attrs (:props alias {}) prev)
                sel-specs (assoc "selectionContext" sel-specs))
        props (cond-> (type-defaults type props)
                (contains? props "selectedKey") (update "selectedKey" str)
                (seq subs) (assoc "on" subs))]
    (cond-> {:type type
             :props props
             :handlers handlers
             :kids (normalize-kids form (if attrs 2 1) (:kids prev))
             :form form}
      k    (assoc :key k)
      rows (assoc :rows rows))))

(defn normalize
  "Hiccup vector -> internal node. Strings are sugar for a label's text."
  ([form] (normalize form nil))
  ([form prev]
   (cond
     (and prev (some? form) (identical? form (:form prev)))
     prev

     (string? form)
     (assoc (build [:label {:text form}] nil) :form form)

     (and (vector? form) (keyword? (nth form 0 nil)))
     (build form prev)

     :else
     (throw (ex-info "caution: not a widget form" {:form form})))))

(defn ->wire
  "Internal node (with :id) -> the JSON shape the client inflates"
  ([node] (->wire node nil))
  ([node echoes]
   (let [props (if-let [echo (get echoes (:id node))]
                 (merge (:props node) echo)
                 (:props node))]
     (cond-> {"id" (:id node) "type" (:type node)}
       (seq props) (assoc "p" props)
       (seq (:kids node)) (assoc "kids" (mapv #(->wire % echoes) (:kids node)))))))

(defn index-tree
  "Flat id -> node map, for event dispatch and rows lookups"
  [node]
  (into {(:id node) node} (map index-tree) (:kids node)))

;; -- menus ---------------------------------------------------------------------

(defn- menu-items->wire
  "Menu items -> [wire-items next-id handlers], numbering pickable items
  depth-first at their position"
  [items next-id handlers]
  (reduce
   (fn [[out next-id handlers] {:keys [title shortcut sep items on-pick]}]
     (cond
       sep
       [(conj out {"sep" true}) next-id handlers]

       (seq items)
       (let [[sub next-id handlers] (menu-items->wire items next-id handlers)]
         [(conj out {"title" title "items" sub}) next-id handlers])

       :else
       (let [id (inc next-id)]
         [(conj out (cond-> {"id" id "title" title}
                      shortcut (assoc "shortcut" shortcut)))
          id
          (cond-> handlers on-pick (assoc id on-pick))])))
   [[] next-id handlers]
   items))

(defn menus->wire
  "Menu-bar data -> {:menu wire :handlers {id (fn [state])}}.

  A menu is {:title _ :items [...]}; an item is a pickable
  {:title _ :shortcut _ :on-pick f}, a separator {:sep true}, or a submenu
  {:title _ :items [...]}. Pickable items are numbered 1.. in traversal
  order. That id is what the client sends back as a session-level menu
  event and :on-pick handlers are lifted out of the wire form into the
  id-keyed map, like :on-* props are lifted out of hiccup."
  [menus]
  (let [[wire _ handlers]
        (reduce (fn [[out next-id handlers] {:keys [title items]}]
                  (let [[sub next-id handlers] (menu-items->wire items next-id handlers)]
                    [(conj out {"title" title "items" sub}) next-id handlers]))
                [[] 0 {}]
                menus)]
    {:menu wire :handlers handlers}))
