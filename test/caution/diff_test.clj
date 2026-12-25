(ns caution.diff-test
  (:require [caution.diff :as d]
            [caution.session :as session]
            [caution.wire :as w]
            [clojure.data.json :as json]
            [clojure.test :refer [deftest is testing]]))

(defn- mount [hiccup]
  (:tree (d/reconcile nil (w/normalize hiccup) 1)))

(defn- patch
  ([old-hiccup new-hiccup] (patch old-hiccup new-hiccup nil))
  ([old-hiccup new-hiccup caps]
   (let [old (mount old-hiccup)]
     (:ops (d/reconcile old (w/normalize new-hiccup) 1000 (w/index-tree old) nil caps)))))

(defn- ops-of [ops] (frequencies (map #(get % "op") ops)))

(defn- kid-texts
  [old-hiccup new-hiccup]
  (let [old (mount old-hiccup)
        {:keys [tree]} (d/reconcile old (w/normalize new-hiccup) 1000)]
    (mapv #(get-in % [:props "text"]) (:kids tree))))

;; -- props -------------------------------------------------------------------------

(deftest identical-trees-produce-no-ops
  (testing "an unchanged view costs nothing on the wire"
    (is (= [] (patch [:panel {:bg "$panel"} [:label {:text "x"}]]
                     [:panel {:bg "$panel"} [:label {:text "x"}]])))))

(deftest changed-props
  (let [ops (patch [:label {:text "a" :font-size 13 :color "$ink"}]
                   [:label {:text "b" :font-size 13 :color "$ink"}])]
    (is (= 1 (clojure.core/count ops)))
    (is (= {"text" "b"} (get (first ops) "p"))
        "size and color are unchanged, so they stay off the wire")))

(deftest removed-props-are-nulled
  (is (= {"color" nil}
         (get (first (patch [:label {:text "x" :color "$ink"}] [:label {:text "x"}])) "p"))
      "the client's prop parsers coerce null back to the default"))

(deftest label-append
  (let [patch #(patch %1 %2 #{"append"})]
    (is (= [{"op" "append" "id" 1 "text" " world"}]
           (patch [:label {:text "hello"}] [:label {:text "hello world"}])))
    (testing "props that changed alongside still go out as a set"
      (is (= [{"op" "set" "id" 1 "p" {"color" "$ink"}}
              {"op" "append" "id" 1 "text" "b"}]
             (patch [:label {:text "a"}] [:label {:text "ab" :color "$ink"}]))))
    (testing "a rewrite, a first value and a split surrogate pair are plain sets"
      (let [high (str "a" (char 0xD83D))]
        (is (= [{"text" "help"}]
               (map #(get % "p") (patch [:label {:text "hello"}] [:label {:text "help"}]))))
        (is (= {"set" 1} (ops-of (patch [:label {:text ""}] [:label {:text "hello"}]))))
        (is (= {"set" 1} (ops-of (patch [:label {:text high}]
                                        [:label {:text (str high (char 0xDE00))}]))))))
    (testing "only a label takes appended text"
      (is (= {"set" 1} (ops-of (patch [:button {:label "a" :text "a"}]
                                      [:button {:label "a" :text "ab"}])))))))

(deftest append-cap
  (is (= [{"op" "set" "id" 1 "p" {"text" "hello world"}}]
         (patch [:label {:text "hello"}] [:label {:text "hello world"}])))
  (is (= [{"op" "set" "id" 1 "p" {"spans" [{"text" "one"} {"text" "two"}]}}]
         (patch [:richtext {:spans [{:text "one"}]}]
                [:richtext {:spans [{:text "one"} {:text "two"}]}]))))

(deftest shader-arrays
  (let [points [0.0 0.5 1.0]
        shader (fn [arrays] [:shader {:frag "f" :arrays arrays}])]
    (is (= [{"op" "set" "id" 1 "p" {"arrays" {"weights" [1 2]}}}]
           (patch (shader {:points points :weights [1]}) (shader {:points points :weights [1 2]}))))
    (testing "a name left out stays as it is on the client, like a uniform"
      (is (= [] (patch (shader {:points points :weights [1]}) (shader {:points points})))))))

(deftest span-append
  (let [patch #(patch %1 %2 #{"append"})
        a {:text "one " :bold true}
        b {:text "two"}]
    (testing "new spans after the old ones"
      (is (= [{"op" "append" "id" 1 "spans" [{"text" "two"}]}]
             (patch [:richtext {:spans [a]}] [:richtext {:spans [a b]}]))))
    (testing "a longer last span, with more spans after it"
      (is (= [{"op" "append" "id" 1 "spans" [{"text" " three"} {"text" "!" "bold" true}]}]
             (patch [:richtext {:spans [a b]}]
                    [:richtext {:spans [a {:text "two three"} {:text "!" :bold true}]}]))))
    (testing "a last span the client would not merge into is a plain set"
      (is (= {"set" 1} (ops-of (patch [:richtext {:spans [{:text "go" :action "open"}]}]
                                      [:richtext {:spans [{:text "go on" :action "open"}]}])))))
    (testing "an edit before the end is a plain set"
      (is (= {"set" 1} (ops-of (patch [:richtext {:spans [a b]}]
                                      [:richtext {:spans [{:text "ONE "} b {:text "!"}]}])))))))

;; -- children ----------------------------------------------------------------------

(deftest append-emits-one-insert
  (is (= {"insert" 1}
         (ops-of (patch [:vstack {} [:label {:key 1 :text "one"}]]
                        [:vstack {} [:label {:key 1 :text "one"}]
                                    [:label {:key 2 :text "two"}]])))))

(deftest remove-from-middle-emits-one-remove
  (is (= {"remove" 1}
         (ops-of (patch [:vstack {} [:label {:key 1 :text "a"}]
                                    [:label {:key 2 :text "b"}]
                                    [:label {:key 3 :text "c"}]]
                        [:vstack {} [:label {:key 1 :text "a"}]
                                    [:label {:key 3 :text "c"}]])))))

(deftest keyed-reorder-moves-instead-of-rebuilding
  (let [old [:vstack {} [:label {:key 1 :text "a"}]
                        [:label {:key 2 :text "b"}]
                        [:label {:key 3 :text "c"}]]
        new [:vstack {} [:label {:key 3 :text "c"}]
                        [:label {:key 1 :text "a"}]
                        [:label {:key 2 :text "b"}]]]
    (is (= {"move" 1} (ops-of (patch old new)))
        "rotating three keyed children needs exactly one move")
    (is (= ["c" "a" "b"] (kid-texts old new)))))

(deftest keyed-children-keep-their-ids-across-reorder
  (let [old (mount [:vstack {} [:label {:key :a :text "a"}] [:label {:key :b :text "b"}]])
        new (:tree (d/reconcile old (w/normalize [:vstack {} [:label {:key :b :text "b"}]
                                                             [:label {:key :a :text "a"}]])
                                1000))
        id-of (fn [tree k] (->> (:kids tree) (filter #(= k (:key %))) first :id))]
    (is (= (id-of old :a) (id-of new :a)))
    (is (= (id-of old :b) (id-of new :b)))))

(deftest type-change-replaces-the-node
  (is (= {"remove" 1 "insert" 1}
         (ops-of (patch [:vstack {} [:label {:text "x"}]]
                        [:vstack {} [:button {:label "x"}]])))))

(deftest conditional-child-appears-and-disappears
  (testing "a (when ...) child is an insert one render and a remove the next"
    (is (= {"insert" 1} (ops-of (patch [:panel {} nil]
                                       [:panel {} [:label {:key :d :text "dialog"}]]))))
    (is (= {"remove" 1} (ops-of (patch [:panel {} [:label {:key :d :text "dialog"}]]
                                       [:panel {} nil]))))))

(deftest growing-a-list-touches-only-the-new-row
  (let [rows (fn [n] (into [:vstack {}]
                           (for [i (range n)] [:label {:key i :text (str "row " i)}])))]
    (is (= {"insert" 1} (ops-of (patch (rows 20) (rows 21))))
        "appending row 21 must not repaint the other twenty")))

(defn- client-mount [node]
  (letfn [(walk [nodes n parent]
            (reduce #(walk %1 %2 (get n "id"))
                    (assoc nodes (get n "id") {:parent parent :kids (mapv #(get % "id") (get n "kids"))})
                    (get n "kids")))]
    (walk {} node nil)))

(defn- known! [nodes id op]
  (when-not (contains? nodes id)
    (throw (ex-info "op for a node the client does not have" {:id id :op op}))))

(defn- without [kids id] (vec (remove #{id} kids)))

(defn- put-at [kids i id]
  (let [i (max 0 (min i (count kids)))]
    (into (conj (subvec kids 0 i) id) (subvec kids i))))

(defn- client-apply [nodes op]
  (let [{:strs [id parent index node]} op]
    (case (get op "op")
      ("set" "append") (do (known! nodes id op) nodes)
      "insert" (let [fresh (client-mount node)]
                 (known! nodes parent op)
                 (when (some nodes (keys fresh))
                   (throw (ex-info "insert reuses a live id" {:op op})))
                 (-> (merge nodes fresh)
                     (assoc-in [(get node "id") :parent] parent)
                     (update-in [parent :kids] put-at index (get node "id"))))
      "remove" (do (known! nodes id op)
                   (-> (apply dissoc nodes (tree-seq (constantly true) #(get-in nodes [% :kids]) id))
                       (update-in [(get-in nodes [id :parent]) :kids] without id)))
      "move" (do (known! nodes id op)
                 (known! nodes parent op)
                 (-> nodes
                     (update-in [(get-in nodes [id :parent]) :kids] without id)
                     (assoc-in [id :parent] parent)
                     (update-in [parent :kids] put-at index id)))
      "clear" (do (known! nodes id op)
                  (-> (apply dissoc nodes (rest (tree-seq (constantly true) #(get-in nodes [% :kids]) id)))
                      (assoc-in [id :kids] []))))))

(defn- random-kids [^java.util.Random r depth seen]
  (vec (for [_ (range (.nextInt r 5))]
         (let [keyed (fn [form] (cond-> form (.nextBoolean r) (assoc-in [1 :key] (.nextInt r 6))))]
           (if (and (seq @seen) (zero? (.nextInt r 3)))
             (nth @seen (.nextInt r (count @seen)))
             (peek (swap! seen conj
                          (if (or (zero? depth) (zero? (.nextInt r 3)))
                            (keyed [:label {:text (apply str (repeat (inc (.nextInt r 3)) "x"))}])
                            (keyed (into [(nth [:panel :vstack :hstack] (.nextInt r 3)) {}]
                                         (random-kids r (dec depth) seen)))))))))))

(deftest random-patches
  (doseq [caps [#{} #{"clear" "append"}]]
    (let [r (java.util.Random. 7)
          seen (atom [])
          view #(into [:panel {}] (random-kids r 3 seen))
          wire #(json/read-str (json/write-str %))
          ids (fn ids [n] [(get n "id") (mapv ids (get n "kids"))])
          held (fn held [nodes id] [id (mapv #(held nodes %) (get-in nodes [id :kids]))])
          built (fn built [n] [(:type n) (:key n) (:props n) (mapv built (:kids n))])
          first-mount (d/reconcile nil (w/normalize (view)) 1)]
      (loop [n 0
             {:keys [tree next-id index]} first-mount
             client (client-mount (wire (w/->wire tree)))]
        (when (< n 300)
          (let [form (view)
                step (d/reconcile tree (w/normalize form tree) next-id index nil caps)
                client (reduce client-apply client (wire (:ops step)))]
            (is (= (ids (wire (w/->wire (:tree step)))) (held client 1))
                "the client's tree matches the server's after every patch")
            (is (= (built (w/normalize form)) (built (:tree step)))
                "nodes kept from the last render give the tree a fresh build would")
            (is (= (w/index-tree (:tree step)) (:index step))
                "and the index holds exactly the nodes of the tree")
            (recur (inc n) step client)))))))

(deftest clear-children
  (let [rows (fn [n] (into [:vstack {}] (for [i (range n)] [:label {:key i :text "row"}])))
        old (d/reconcile nil (w/normalize (rows 3)) 1)
        emptied (fn [caps] (d/reconcile (:tree old) (w/normalize (rows 0)) (:next-id old) (:index old) nil caps))]
    (is (= [{"op" "clear" "id" 1}] (:ops (emptied #{"clear"}))))
    (testing "a client that did not list clear gets a remove for each child"
      (is (= {"remove" 3} (ops-of (:ops (emptied #{})))))
      (is (= {"remove" 3} (ops-of (:ops (emptied nil))))))))

(deftest keyed-insert
  (let [row (fn [i] [:label {:key i :text (str "row " i)}])
        a (row 1)
        b (row 2)
        old (d/reconcile nil (w/normalize [:vstack {} a b]) 1)
        new (w/normalize [:vstack {} a (row 3) b] (:tree old))
        step (d/reconcile (:tree old) new (:next-id old) (:index old) nil nil)]
    (is (= {"insert" 1} (ops-of (:ops step))))))

(deftest span-reuse
  (let [span (fn [i] {:text (str "s" i) :bold (odd? i)})
        spans (mapv span (range 40))
        old (mount [:richtext {:spans spans}])]
    (doseq [edit [(conj spans (span 40))
                  (update-in spans [39 :text] str "+")
                  (conj (update-in spans [39 :text] str "+") (span 41))
                  (pop spans)
                  (assoc spans 3 (span 99))
                  (vec (rest spans))
                  []]]
      (is (= (:props (w/normalize [:richtext {:spans edit}]))
             (:props (w/normalize [:richtext {:spans edit}] old)))))
    (is (= [{"op" "append" "id" 1 "spans" [{"text" "s40" "bold" false}]}]
           (:ops (d/reconcile old (w/normalize [:richtext {:spans (conj spans (span 40))}] old)
                              100 (w/index-tree old) nil #{"append"}))))))

;; -- hiccup normalization -------------------------------------------------------------

(defn- refusal [hiccup]
  (try (w/normalize hiccup)
       nil
       (catch clojure.lang.ExceptionInfo e (ex-message e))))

(deftest bad-props
  (testing "an event the protocol does not have"
    (is (re-find #":textarea.*:notes.*:on-large-paste"
                 (str (refusal [:panel {} [:textarea {:key :notes :on-large-paste (fn [s _] s)}]])))))
  (testing "a value that is not data"
    (is (re-find #":label.*:total.*:text" (str (refusal [:label {:key :total :text (fn [] 1)}]))))
    (is (re-find #":panel.*:anchor" (str (refusal [:panel {:anchor {:left (atom 0)}}]))))
    (is (re-find #":progress.*:value" (str (refusal [:progress {:value Double/NaN}])))))
  (testing "a shader array that is not a list of numbers"
    (is (re-find #":shader.*:sky.*:arrays" (str (refusal [:shader {:key :sky :arrays {:points [0 nil 1]}}]))))
    (is (re-find #":shader.*:arrays" (str (refusal [:shader {:arrays {:points "0 1"}}]))))))

(deftest handlers-become-subscriptions
  (let [n (w/normalize [:button {:label "Save" :on-click (fn [s] s)}])]
    (is (= ["click"] (get-in n [:props "on"])))
    (is (fn? (get-in n [:handlers "click"])))
    (is (nil? (get-in n [:props "on-click"])) "handlers never go on the wire")))

(deftest wire-names
  (let [n (w/normalize [:glass {:hover-fill "$edge" :anchor {:left 10 :center-x 0}}])]
    (is (= {"hoverFill" "$edge" "anchor" {"left" 10 "centerX" 0}} (:props n)))))

(deftest keyword-values-become-strings
  (is (= "cover" (get-in (w/normalize [:image {:src "/a.png" :fit :cover}]) [:props "fit"]))))

(deftest split-sugar-expands-to-the-protocol-type
  (let [n (w/normalize [:hsplit {:pos 100}])]
    (is (= "split" (:type n)))
    (is (= "h" (get-in n [:props "axis"])))))

(deftest dialog-anchor
  (is (= {"left" 0 "right" 0 "top" 0 "bottom" 0}
         (get-in (w/normalize [:dialog {:title "hi"}]) [:props "anchor"]))
      "a modal scrim covers the viewport, like the Go SDK's Dialog()")
  (is (= {"left" 5} (get-in (w/normalize [:dialog {:title "hi" :anchor {:left 5}}])
                            [:props "anchor"]))
      "unless the author placed it deliberately"))

(deftest strings-are-label-sugar
  (is (= "label" (:type (w/normalize "hello"))))
  (is (= "hello" (get-in (w/normalize "hello") [:props "text"]))))

(deftest tables-subscribe-to-visible-range
  (is (= ["visible-range"]
         (get-in (w/normalize [:table {:row-count 10 :rows (fn [_ _ _] [])}])
                 [:props "on"]))))

;; -- menus -------------------------------------------------------------------------

(deftest menu-wire
  (let [{:keys [menu handlers]}
        (w/menus->wire
         [{:title "Rows"
           :items [{:title "Add Row" :shortcut "n" :on-pick (fn [s] s)}
                   {:sep true}
                   {:title "Clear Rows…" :shortcut "shift+cmd+k" :on-pick (fn [s] s)}]}
          {:title "Theme"
           :items [{:title "Midnight" :on-pick (fn [s] s)}
                   {:title "Violet" :on-pick (fn [s] s)}]}])]
    (is (= [{"title" "Rows"
             "items" [{"id" 1 "title" "Add Row" "shortcut" "n"}
                      {"sep" true}
                      {"id" 2 "title" "Clear Rows…" "shortcut" "shift+cmd+k"}]}
            {"title" "Theme"
             "items" [{"id" 3 "title" "Midnight"}
                      {"id" 4 "title" "Violet"}]}]
           menu)
        "ids number pickable items in order and separators take no id")
    (is (= [1 2 3 4] (sort (keys handlers))))
    (is (= menu (json/read-str (json/write-str menu)))
        "pure wire data - handlers never ride along")))

(deftest submenu-ids
  (let [{:keys [menu handlers]}
        (w/menus->wire
         [{:title "File"
           :items [{:title "Export"
                    :items [{:title "PNG" :on-pick (fn [s] (assoc s :fmt "png"))}
                            {:title "SVG"}]}
                   {:title "Close" :shortcut "w" :on-pick (fn [s] s)}]}])]
    (is (= [{"title" "File"
             "items" [{"title" "Export"
                       "items" [{"id" 1 "title" "PNG"}
                                {"id" 2 "title" "SVG"}]}
                      {"id" 3 "title" "Close" "shortcut" "w"}]}]
           menu)
        "a submenu carries no id of its own; numbering runs depth-first through it")
    (is (= {:fmt "png"} ((get handlers 1) {}))
        "the id->handler map is how a pick finds its way back to app code")
    (is (not (contains? handlers 2))
        "an item without :on-pick keeps its id but registers no handler")))

(deftest menu-pick
  (let [sess (session/new-session {:view (fn [_ _] [:panel {}]) :init {:picked []}})]
    (session/set-menu! sess [{:title "Rows"
                              :items [{:title "Add" :shortcut "n"
                                       :on-pick (fn [s] (update s :picked conj "add"))}
                                      {:sep true}
                                      {:title "Clear"
                                       :on-pick (fn [s] (update s :picked conj "clear"))}]}])
    (session/receive! sess nil (json/write-str {"t" "ev" "id" 0 "ev" "menu" "value" 99 "seq" 1}))
    (session/receive! sess nil (json/write-str {"t" "ev" "id" 0 "ev" "menu" "value" 2 "seq" 1}))
    (let [deadline (+ (System/currentTimeMillis) 3000)]
      (while (and (empty? (:picked (session/state sess)))
                  (< (System/currentTimeMillis) deadline))
        (Thread/sleep 10)))
    (is (= ["clear"] (:picked (session/state sess)))
        "value 2 is Clear - the separator consumed no id - and pick 99 did nothing")))
