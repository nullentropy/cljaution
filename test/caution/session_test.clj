(ns caution.session-test
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.data.json]
            [caution.core :as c]
            [caution.diff :as d]
            [caution.server :as server]
            [caution.session]
            [caution.wire :as w]))

(def ^:private dispatch! #'caution.session/dispatch!)

(defn- render-step
  [old-tree next-id hiccup]
  (let [{:keys [tree next-id]} (d/reconcile old-tree (w/normalize hiccup) next-id)]
    {:tree tree :next-id next-id :index (w/index-tree tree)}))

(defn- session-shell
  [{:keys [tree index]} !state]
  (atom {:sid 0 :tree tree :index index :!state !state
         :ranges {} :rows-cache {} :menu-handlers {}}))

(defn- drain! [sess]
  (let [p (promise)]
    (#'caution.session/post! sess "drain" #(deliver p true))
    (deref p 3000 nil)))

(defn- event [id ev value]
  (clojure.data.json/write-str {"t" "ev" "id" id "ev" ev "value" value}))

(defn- nodes [tree] (tree-seq map? :kids tree))

(defn- note-click [s] (conj s :var))

(deftest click-racing-a-remove-is-dropped
  (let [!state (atom {:clicks 0})
        v1 [:panel {}
            [:button {:label "doomed" :on-click (fn [s] (update s :clicks inc))}]]
        r1 (render-step nil 1 v1)
        btn-id (:id (first (:kids (:tree r1))))
        sess (session-shell r1 !state)]

    (testing "a click on a live node runs its handler"
      (dispatch! sess {"id" btn-id "ev" "click" "seq" 1})
      (is (= 1 (:clicks @!state))))

    (testing "a click racing the remove of its target dissolves silently"
      (let [r2 (render-step (:tree r1) (:next-id r1) [:panel {}])]
        (is (some #(= "remove" (get % "op"))
                  (:ops (d/reconcile (:tree r1) (w/normalize [:panel {}]) (:next-id r1))))
            "the re-render actually removed the node")
        (swap! sess assoc :tree (:tree r2) :index (:index r2))
        (dispatch! sess {"id" btn-id "ev" "click" "seq" 1})
        (is (= 1 (:clicks @!state)) "the stale click must not fire")))

    (testing "ids are never recycled: a new sibling gets a fresh id"
      (let [r2 (render-step (:tree r1) (:next-id r1) [:panel {}])
            r3 (render-step (:tree r2) (:next-id r2)
                            [:panel {}
                             [:button {:label "new" :on-click (fn [s] (update s :clicks + 100))}]])
            new-id (:id (first (:kids (:tree r3))))]
        (is (not= btn-id new-id))))))

(deftest resume-ack-when-nothing-changed
  (let [sent (atom [])
        base {:sid 0 :tree {:id 1 :type "panel" :props {} :kids []}
              :seq 7 :index {} :ranges {} :rows-cache {} :!state (atom {})}
        attach! #'caution.session/open!]
    (with-redefs [caution.session/send-json! (fn [_ msg] (swap! sent conj msg))
                  caution.session/post! (fn [_ _ f] (f))]
      (testing "matching seq -> ack"
        (attach! (atom base) :ch 7)
        (is (= [{"t" "resume" "seq" 7}] @sent)))
      (testing "stale seq -> remount"
        (reset! sent [])
        (attach! (atom base) :ch 5)
        (is (= "mount" (get (first @sent) "t"))))
      (testing "fresh connection (no seq) with a tree -> remount"
        (reset! sent [])
        (attach! (atom base) :ch nil)
        (is (= "mount" (get (first @sent) "t")))))))

(deftest preload-follows-the-mount-contract
  (let [sent (atom [])
        base {:sid 0 :tree {:id 1 :type "panel" :props {} :kids []}
              :seq 0 :index {} :ranges {} :rows-cache {} :!state (atom {})}
        attach! #'caution.session/open!]
    (with-redefs [caution.session/send-json! (fn [_ msg] (swap! sent conj msg))
                  caution.session/post! (fn [_ _ f] (f))]
      (let [sess (atom base)]
        (caution.session/preload! sess "/a.png" "/b.png")
        (caution.session/preload! sess "/a.png") ; all-duplicate: no op
        (is (= 1 (count @sent)))
        (is (= {"op" "resource" "images" ["/a.png" "/b.png"]}
               (first (get (first @sent) "ops"))))
        (is (= ["/a.png" "/b.png"] (:preloads @sess)))
        (testing "the stored set rides the next mount"
          (reset! sent [])
          (attach! sess :ch nil)
          (is (= {"images" ["/a.png" "/b.png"]}
                 (get (first @sent) "resources"))))))))

(deftest metrics-follow-the-mount-contract
  (let [sent (atom [])
        base {:sid 0 :tree {:id 1 :type "panel" :props {} :kids []}
              :seq 0 :index {} :ranges {} :rows-cache {} :!state (atom {})}
        attach! #'caution.session/open!]
    (with-redefs [caution.session/send-json! (fn [_ msg] (swap! sent conj msg))
                  caution.session/post! (fn [_ _ f] (f))]
      (let [sess (atom base)]
        (caution.session/set-metrics! sess {"radius.control" 0 "border.width" 2})
        (is (= 1 (count @sent)))
        (is (= {"op" "metrics" "metrics" {"radius.control" 0 "border.width" 2}}
               (first (get (first @sent) "ops"))))
        (testing "the stored map rides the next mount"
          (reset! sent [])
          (attach! sess :ch nil)
          (is (= {"radius.control" 0 "border.width" 2}
                 (get (first @sent) "metrics"))))))))

(deftest tree-rows
  (let [items [{:key "a" :cells ["a"]
                :kids [{:key "a1" :cells ["a1"]}
                       {:key "a2" :cells ["a2"] :kids [{:key "a2x" :cells ["a2x"]}]}]}
               {:key "b" :cells ["b"]}]]
    (is (= 2 (c/tree-row-count items #{})))
    (is (= 4 (c/tree-row-count items #{"a"})))
    (is (= [{:cells ["a"] :meta {:key "a" :d 0 :k true :x true}}
            {:cells ["a1"] :meta {:key "a1" :d 1}}
            {:cells ["a2"] :meta {:key "a2" :d 1 :k true}}
            {:cells ["b"] :meta {:key "b" :d 0}}]
           (c/tree-rows items #{"a"} 0 9)))
    (is (= [{:cells ["a2"] :meta {:key "a2" :d 1 :k true :x true}}
            {:cells ["a2x"] :meta {:key "a2x" :d 2}}]
           (c/tree-rows items #{"a" "a2"} 2 3))
        "a window in the middle")
    (is (= [] (c/tree-rows items #{"a"} 4 9)) "and one past the end")
    (let [table-rows #'caution.session/table-rows
          node {:rows (fn [_ start end] (c/tree-rows items #{"a"} start end))}
          w (table-rows node {} 0 9)]
      (is (= [["a"] ["a1"] ["a2"] ["b"]] (:rows w)))
      (is (= {"key" "a" "d" 0 "k" true "x" true} (first (:meta w))))
      (is (= {"key" "a1" "d" 1} (second (:meta w)))))
    (is (= #{"a"} (c/toggle-member #{} "a")))
    (is (= #{} (c/toggle-member #{"a"} "a")))))

(deftest command-helpers-queue-in-state
  (let [s (-> {} (c/focus :email) (c/clear-value :note) (c/focus :email))]
    (is (= [{:k :email :cmd "focus"} {:k :note :cmd "clear"} {:k :email :cmd "focus"}]
           (:caution.core/cmds s)))))

(deftest commands-resolve-keys-and-names-to-cmd-ops
  (let [cmd-ops #'caution.session/cmd-ops
        view (fn [s] [:panel {}
                      [:textfield {:key :f :value (:v s)}]
                      [:textfield {:name "note" :value "n"}]])
        r1 (d/reconcile nil (w/normalize (view {:v "a"})) 1)
        s2 (-> {:v "b"} (c/override-value :f) (c/clear-value "note") (c/focus :missing))
        r2 (d/reconcile (:tree r1) (w/normalize (view s2)) (:next-id r1))
        ops (vec (cmd-ops (:tree r2) (w/index-tree (:tree r2)) (:caution.core/cmds s2)))]
    (is (= [{"op" "cmd" "id" 2 "cmd" "value" "value" "b"}
            {"op" "cmd" "id" 3 "cmd" "clear"}]
           ops)
        "the value command carries the rendered value; unknown keys drop")))

(deftest cmd-value
  (let [cmd-ops #'caution.session/cmd-ops
        tree (:tree (d/reconcile nil (w/normalize [:panel {} [:slider {:key :vol :value 7}]]) 1))]
    (is (= [{"op" "cmd" "id" 2 "cmd" "value" "value" "7"}]
           (vec (cmd-ops tree (w/index-tree tree) [{:k :vol :cmd "value"}])))
        "the client decodes a command value as a string")))

(deftest row-depth
  (let [table-rows #'caution.session/table-rows
        node {:rows (fn [_ _ _] [{:cells ["a"] :meta {:key "a" :d 2.0}}])}]
    (is (= [{"key" "a" "d" 2}] (:meta (table-rows node {} 0 0))))))

(deftest unencodable-message
  (let [sent (atom [])
        closed (atom [])
        sess (atom {:sid 0 :seq 4 :channel :ch :grace-ms 60000})]
    (with-redefs [org.httpkit.server/send! (fn [_ raw] (swap! sent conj raw) true)
                  org.httpkit.server/close (fn [ch] (swap! closed conj ch) true)
                  caution.session/unsent-bytes (constantly 0)
                  caution.session/post! (fn [_ _ f] (f))]
      (c/set-metrics! sess {"radius.control" ##NaN})
      (is (empty? @sent))
      (is (= [:ch] @closed) "the client is hung up on")
      (is (= 5 (:seq @sess)) "a resume with the old seq gets a mount")
      (is (nil? (:channel @sess)))
      (swap! sess assoc :channel :back)
      (c/set-metrics! sess {"radius.control" 4})
      (is (= 1 (count @sent)) "an encodable message still goes out"))))

(deftest rate-limit
  (let [posted (atom [])
        asked (atom [])
        sess (atom {:sid 0 :channel :ch})
        ev (fn [name value] (clojure.data.json/write-str {"t" "ev" "id" 1 "ev" name "value" value}))]
    (with-redefs [caution.session/post! (fn [_ what _] (swap! posted conj what))
                  caution.session/allow-event? (fn [_ bucket] (swap! asked conj bucket) false)]
      (doseq [name ["click" "commit" "submit" "tab" "term-input" "focus" "shortcut" "row-select"]]
        (caution.session/receive! sess :ch (ev name nil)))
      (caution.session/receive! sess :ch (ev "term-mouse" {"kind" "press"}))
      (is (= 9 (count @posted)) "discrete events are never dropped")
      (is (empty? @asked))
      (reset! posted [])
      (doseq [name ["input" "height" "col-resize" "split-resize" "visible-range" "drag" "rdrag"
                    "wheel" "resize" "filedrag" "bounds"]]
        (caution.session/receive! sess :ch (ev name nil)))
      (doseq [kind ["motion" "drag" "wheel"]]
        (caution.session/receive! sess :ch (ev "term-mouse" {"kind" kind})))
      (is (empty? @posted) "stream events stop at an empty bucket")
      (is (= (concat (repeat 11 :events) (repeat 3 :pointer)) @asked)
          "pointer motion in a terminal grid draws on its own budget"))
    (let [allow? #'caution.session/allow-event?]
      (is (some false? (repeatedly 400 #(allow? sess :events))) "the burst runs out")
      (is (true? (allow? sess :pointer)) "without spending the other bucket"))))

(deftest row-select-key
  (let [!state (atom {:picked nil})
        v [:panel {}
           [:table {:columns [{:key "id" :title "ID"}] :row-count 10 :row-key 0
                    :on-row-select (fn [s v] (assoc s :picked v))}]]
        r (render-step nil 1 v)
        tbl-id (:id (first (:kids (:tree r))))
        sess (session-shell r !state)]
    (dispatch! sess {"id" tbl-id "ev" "row-select" "seq" 1
                     "value" {"row" 3 "key" "E00004"}})
    (is (= {"row" 3 "key" "E00004"} (:picked @!state)))
    (is (= "E00004" (get-in (w/->wire (:tree @sess) (:echoes @sess)) ["kids" 0 "p" "selectedKey"])))))

(deftest wasm-negotiates-content-encoding
  (let [magic (fn [resp n]
                (let [b (byte-array n)]
                  (.read ^java.io.InputStream (:body resp) b)
                  (mapv #(bit-and % 0xff) b)))
        gz (server/wasm-handler {:headers {"accept-encoding" "gzip, br"}})
        plain (server/wasm-handler {:headers {}})]
    (is (= 200 (:status gz)))
    (is (= "gzip" (get-in gz [:headers "Content-Encoding"])))
    (is (= "application/wasm" (get-in gz [:headers "Content-Type"])))
    (is (= [0x1f 0x8b] (magic gz 2)) "gzip magic bytes")
    (is (= 200 (:status plain)))
    (is (nil? (get-in plain [:headers "Content-Encoding"])))
    (is (= [0x00 0x61 0x73 0x6d] (magic plain 4)) "wasm magic bytes")))

(deftest cookies-ride-the-mount-and-wait-out-a-disconnect
  (let [sent (atom [])
        base {:sid 0 :tree {:id 1 :type "panel" :props {} :kids []}
              :seq 3 :index {} :ranges {} :rows-cache {} :!state (atom {})}
        attach! #'caution.session/open!]
    (with-redefs [caution.session/send-json! (fn [s msg]
                                               (when (:channel @s)
                                                 (swap! sent conj msg)
                                                 true))
                  caution.session/post! (fn [_ _ f] (f))]
      (testing "live: one cookie op per cookie"
        (let [sess (atom (assoc base :channel :ch))]
          (c/set-cookie! sess {:name "login" :value "abc" :max-age 60 :same-site :lax})
          (is (= [{"t" "patch" "seq" 4
                   "ops" [{"op" "cookie"
                           "cookie" "login=abc; Path=/; Max-Age=60; SameSite=Lax"}]}]
                 @sent))
          (is (empty? (:cookies @sess)))))

      (testing "disconnected: held, seq untouched, sent after the resume ack"
        (reset! sent [])
        (let [sess (atom base)]
          (c/set-cookie! sess {:name "login" :value "" :max-age -1})
          (is (= 3 (:seq @sess)) "a resume ack must still match")
          (attach! sess :ch 3)
          (is (= [{"t" "resume" "seq" 3}
                  {"t" "patch" "seq" 4
                   "ops" [{"op" "cookie" "cookie" "login=; Path=/; Max-Age=0"}]}]
                 @sent))))

      (testing "a remount carries pending cookies"
        (reset! sent [])
        (let [sess (atom (assoc base :cookies ["a=1; Path=/"]))]
          (attach! sess :ch 1)
          (is (= ["a=1; Path=/"] (get (first @sent) "cookies")))
          (is (empty? (:cookies @sess)))))

      (testing "invalid names and values are dropped"
        (let [sess (atom base)]
          (c/set-cookie! sess {:name "bad name" :value "x"})
          (c/set-cookie! sess {:name "ok" :value "has;semicolon"})
          (is (empty? (:cookies @sess))))))))

(deftest motion-rides-the-mount
  (let [sent (atom [])]
    (with-redefs [caution.session/send-json! (fn [_ msg] (swap! sent conj msg) true)
                  caution.session/post! (fn [_ _ f] (f))]
      (let [sess (atom {:sid 0 :tree {:id 1 :type "panel" :props {} :kids []}
                        :seq 0 :index {} :ranges {} :rows-cache {} :!state (atom {})})]
        (c/set-motion! sess :reduced)
        (is (= {"op" "motion" "motion" "reduced"} (first (get (first @sent) "ops"))))
        (#'caution.session/open! sess :ch nil)
        (is (= "reduced" (get (last @sent) "motion")))))
    (is (true? (get-in (c/normalize [:scroll {:no-fade true}]) [:props "noFade"])))))

(deftest close-session-ends-it-for-good
  (let [closed (atom nil)
        sess (caution.session/new-session {:view (fn [_ _] [:panel {}])})]
    (swap! sess assoc :channel :ch)
    (with-redefs [org.httpkit.server/close (fn [ch] (reset! closed ch))]
      (c/close-session! sess))
    (is (= :ch @closed) "the socket is hung up")
    (is (not (c/alive? sess)))
    (is (nil? (caution.session/lookup (:token @sess))) "a reconnect can't resume it")))

(deftest cookie-reads-the-request-header
  (let [req {:headers {"cookie" "a=1; login=abc=def; b=2"}}]
    (is (= "abc=def" (c/cookie req "login")))
    (is (nil? (c/cookie req "missing")))
    (is (nil? (c/cookie {:headers {}} "login")))))

(deftest submit-repeats-and-focus-reaches-the-handler
  (let [!state (atom {:sent [] :focus []})
        r (render-step nil 1 [:panel {}
                              [:textfield {:on-submit (fn [s v] (update s :sent conj v))}]])
        id (:id (first (:kids (:tree r))))
        sess (session-shell r !state)]
    (swap! sess assoc :focus-handler (fn [s f] (update s :focus conj f)))
    (is (= ["submit"] (get-in (:index r) [id :props "on"])))
    (dispatch! sess {"id" id "ev" "submit" "value" "hi"})
    (dispatch! sess {"id" id "ev" "submit" "value" "hi"})
    (dispatch! sess {"id" 0 "ev" "focus" "value" false})
    (is (= ["hi" "hi"] (:sent @!state)) "every enter sends, changed or not")
    (is (= [false] (:focus @!state)))
    (is (not (c/focused? sess)))))

(deftest save-and-clipboard
  (let [sent (atom [])
        sess (atom {:sid 0 :seq 0 :channel :ch})]
    (with-redefs [caution.session/send-encoded! (fn [_ _ text]
                                                  (swap! sent conj (clojure.data.json/read-str (String. ^bytes text "UTF-8"))))
                  org.httpkit.server/send! (fn [_ raw] (swap! sent conj (clojure.data.json/read-str raw)) true)
                  caution.session/unsent-bytes (constantly 0)
                  caution.session/post! (fn [_ _ f] (f))]
      (c/save-file! sess "r \"1\".csv" (.getBytes "a,b" "UTF-8"))
      (c/save-file! sess "é.bin" (byte-array [1 2 3 4]))
      (c/write-clipboard! sess "copied"))
    (is (= [{"t" "patch" "seq" 1 "ops" [{"op" "save" "name" "r \"1\".csv" "data" "YSxi"}]}
            {"t" "patch" "seq" 2 "ops" [{"op" "save" "name" "é.bin" "data" "AQIDBA=="}]}
            {"t" "patch" "seq" 3 "ops" [{"op" "clipboard" "text" "copied"}]}]
           @sent))))

(deftest visibility-reaches-the-handler
  (let [!state (atom {})
        sess (atom {:sid 0 :!state !state})]
    (is (c/visible? sess))
    (c/set-visible! sess (fn [s v] (assoc s :visible v)))
    (dispatch! sess {"id" 0 "ev" "visible" "value" false})
    (is (false? (:visible @!state)))
    (is (not (c/visible? sess)))))

(deftest window-repeats
  (let [!state (atom {:calls []})
        sess (atom {:sid 0 :!state !state})
        note (fn [k] (fn [s v] (update s :calls conj [k v])))]
    (c/set-fullscreen! sess (note :fullscreen))
    (c/set-focus! sess (note :focus))
    (c/set-visible! sess (note :visible))
    (doseq [[ev v] [["fullscreen" false] ["focus" true] ["visible" true]
                    ["fullscreen" true] ["fullscreen" true]
                    ["focus" false] ["focus" false]
                    ["visible" false] ["visible" false]
                    ["fullscreen" false] ["focus" true] ["visible" true]]]
      (dispatch! sess {"id" 0 "ev" ev "value" v}))
    (is (= [[:fullscreen true] [:focus false] [:visible false]
            [:fullscreen false] [:focus true] [:visible true]]
           (:calls @!state)))))

(deftest instance-names-tokens-and-resumes-route-back
  (let [s (caution.session/new-session {:view (fn [_ _] [:panel {}]) :instance "east-2"})]
    (try
      (is (clojure.string/starts-with? (:token @s) "east-2."))
      (is (= "east-2" (c/resume-instance {:query-string (str "vw=800&resume=" (:token @s))})))
      (is (nil? (c/resume-instance {:query-string "resume=plaintoken"})))
      (is (nil? (c/resume-instance {:query-string "vw=800"})))
      (is (= "east" (c/resume-instance {:query-string "resume=east.abc&q=%zz"})))
      (finally (c/close-session! s)))
    (let [plain (caution.session/new-session {:view (fn [_ _] [:panel {}]) :instance "" :max-drop-bytes 0})]
      (try
        (is (not (clojure.string/includes? (:token @plain) ".")))
        (is (= (* 32 1024 1024) (:max-drop-bytes @plain)))
        (finally (c/close-session! plain))))))

(deftest selection-context-numbers-items-and-runs-the-pick
  (let [node (w/normalize [:textarea {:selection-context
                                       [{:title "Quote" :on-pick (fn [s a b] (assoc s :quoted [a b]))}
                                        {:sep true}
                                        {:title "Search" :on-pick (fn [s a b] (assoc s :searched [a b]))}]}])
        h (get-in node [:handlers "selection-context"])]
    (is (= [{"id" 1 "title" "Quote"} {"sep" true} {"id" 2 "title" "Search"}]
           (get-in node [:props "selectionContext"])))
    (is (some #{"selection-context"} (get-in node [:props "on"])))
    (is (= {:searched [3 9]} (h {} {"id" 2 "start" 3 "end" 9})))
    (is (= {} (h {} {"id" 7 "start" 3 "end" 9})))))

(deftest terminal-grid-and-nav-events-subscribe
  (let [node (w/normalize [:termgrid {:on-term-input (fn [s _] s) :on-term-mouse (fn [s _] s)
                                      :on-grid-size (fn [s _] s) :on-nav (fn [s _] s)}])]
    (is (= ["grid-size" "nav" "term-input" "term-mouse"] (get-in node [:props "on"])))))

(deftest pointer-and-text-events-subscribe
  (let [h (fn [s _] s)
        node (w/normalize [:richtext {:on-span-click h :on-col-resize h :on-tab h :on-pick h
                                      :on-drag-to h :on-drop h :on-wheel h :on-right-pick h
                                      :on-right-drag-to h :on-right-drop h}])]
    (is (= ["col-resize" "drag" "drop" "pick" "rdrag" "rdrop" "rpick" "span-click" "tab" "wheel"]
           (get-in node [:props "on"])))
    (is (not-any? fn? (vals (:props node))))))

(deftest pick-reports-the-target-key
  (let [!state (atom {})
        r (render-step nil 1 [:panel {:on-pick (fn [s v] (assoc s :picked v))}
                              [:button {:key :ok :label "ok"}]])
        sess (session-shell r !state)
        panel (:id (:tree r))
        btn (:id (first (:kids (:tree r))))]
    (dispatch! sess {"id" panel "ev" "pick" "value" {"x" 3 "y" 4 "target" btn}})
    (is (= {"x" 3 "y" 4 "target" :ok} (:picked @!state)))))

(deftest a-passed-tab-moves-focus-on
  (let [sent (atom [])
        !state (atom {})
        r (render-step nil 1 [:textfield {:on-tab (fn [s v] (if (get v "shift") (c/pass-tab s) (assoc s :completed true)))}])
        sess (doto (session-shell r !state) (swap! assoc :seq 0))
        id (:id (:tree r))]
    (with-redefs [caution.session/send-json! (fn [_ msg] (swap! sent conj msg))]
      (dispatch! sess {"id" id "ev" "tab" "value" {"value" "ab" "shift" false "caret" 2}})
      (is (true? (:completed @!state)))
      (is (empty? @sent))
      (dispatch! sess {"id" id "ev" "tab" "value" {"value" "ab" "shift" true "caret" 2}})
      (is (= [{"op" "cmd" "id" id "cmd" "tabout" "value" "-1"}] (get (first @sent) "ops")))
      (is (= {:completed true} @!state)))))

(deftest non-map-state
  (let [sent (atom [])
        s (caution.session/new-session
           {:init 0
            :view (fn [n _] [:button {:key :b :label (str n) :on-click inc}])})]
    (try
      (with-redefs [caution.session/send-json! (fn [_ msg] (swap! sent conj msg) true)
                    caution.session/send-encoded! (fn [_ _ text]
                                                    (swap! sent conj (clojure.data.json/read-str (String. ^bytes text "UTF-8"))))]
        (swap! s assoc :channel :ch)
        (caution.session/open! s :ch nil)
        (let [deadline (+ (System/currentTimeMillis) 3000)]
          (while (and (nil? (:tree @s)) (< (System/currentTimeMillis) deadline)) (Thread/sleep 10))
          (caution.session/receive! s :ch (clojure.data.json/write-str
                                           {"t" "ev" "id" (:id (:tree @s)) "ev" "click"}))
          (while (and (not= "1" (get-in @s [:tree :props "label"])) (< (System/currentTimeMillis) deadline))
            (Thread/sleep 10))))
      (is (= 1 (c/state s)))
      (is (= "1" (get-in @s [:tree :props "label"])))
      (finally (swap! s assoc :channel nil) (c/close-session! s)))))

(deftest fonts
  (let [sent (atom [])
        sess (atom {:sid 0 :seq 0 :tree {:id 1 :type "panel" :props {} :kids []}})]
    (with-redefs [caution.session/send-json! (fn [_ msg] (swap! sent conj msg))
                  caution.session/post! (fn [_ _ f] (f))]
      (c/add-font! sess "Inter" "/a.ttf" "/b.ttf")
      (c/add-font! sess "Inter" "/a.ttf")
      (c/add-font! sess "Inter" "/c.ttf")
      (c/set-fonts! sess "Inter" "Mono" "Noto")
      (is (= [[{"op" "resource" "fonts" [{"family" "Inter" "srcs" ["/a.ttf" "/b.ttf"]}]}]
              [{"op" "resource" "fonts" [{"family" "Inter" "srcs" ["/c.ttf"]}]}]
              [{"op" "fonts" "ui" "Inter" "mono" "Mono" "fallback" ["Noto"]}]]
             (mapv #(get % "ops") @sent)))
      (reset! sent [])
      (#'caution.session/send-mount! sess)
      (let [m (first @sent)]
        (is (= {"ui" "Inter" "mono" "Mono" "fallback" ["Noto"]} (get m "fonts")))
        (is (= [{"family" "Inter" "srcs" ["/a.ttf" "/b.ttf" "/c.ttf"]}] (get-in m ["resources" "fonts"])))))))

(deftest an-empty-grid-size-is-ignored
  (let [!state (atom [])
        r (render-step nil 1 [:termgrid {:on-grid-size (fn [s v] (conj s v))}])
        sess (session-shell r !state)
        id (:id (:tree r))]
    (dispatch! sess {"id" id "ev" "grid-size" "value" {"cols" 0 "rows" 24}})
    (dispatch! sess {"id" id "ev" "grid-size" "value" {"cols" "80" "rows" 24}})
    (dispatch! sess {"id" id "ev" "grid-size" "value" 7})
    (dispatch! sess {"id" id "ev" "grid-size" "value" {"cols" 80 "rows" 24}})
    (is (= [{"cols" 80 "rows" 24}] @!state))))

(deftest swap-state-queues-on-the-session-thread
  (let [posted (atom [])
        sess (atom {:sid 0 :!state (atom {:n 0})})]
    (with-redefs [caution.session/post! (fn [_ what f] (swap! posted conj [what f]))]
      (c/swap-state! sess update :n inc))
    (is (= {:n 0} @(:!state @sess)) "nothing changes until the session thread runs it")
    ((second (first @posted)))
    (is (= {:n 1} @(:!state @sess)))))

(deftest handler-runs-once
  (let [sent (atom [])
        runs (atom 0)
        s (caution.session/new-session
           {:init {:n 0}
            :view (fn [_ sess]
                    [:button {:key :b
                              :on-click (fn [st]
                                          (swap! runs inc)
                                          @(future (c/swap-state! sess update :n inc))
                                          (Thread/sleep 50)
                                          (c/save-file! sess "r.csv" (.getBytes "x"))
                                          (assoc st :clicked true))}])})]
    (try
      (with-redefs [caution.session/send-json! (fn [_ msg] (swap! sent conj msg) true)
                    caution.session/send-encoded! (fn [_ _ text]
                                                    (swap! sent conj (clojure.data.json/read-str (String. ^bytes text "UTF-8"))))]
        (swap! s assoc :channel :ch)
        (caution.session/open! s :ch nil)
        (let [deadline (+ (System/currentTimeMillis) 3000)]
          (while (and (nil? (:tree @s)) (< (System/currentTimeMillis) deadline)) (Thread/sleep 10))
          (caution.session/receive! s :ch (clojure.data.json/write-str
                                           {"t" "ev" "id" (:id (:tree @s)) "ev" "click"}))
          (while (and (not= {:n 1 :clicked true} (c/state s)) (< (System/currentTimeMillis) deadline))
            (Thread/sleep 10))
          (drain! s)))
      (is (= {:n 1 :clicked true} (c/state s)))
      (is (= 1 @runs))
      (is (= 1 (count (filter (fn [m] (some #(= "save" (get % "op")) (get m "ops"))) @sent))))
      (finally (swap! s assoc :channel nil) (c/close-session! s)))))

(deftest event-queue-cap
  (let [posted (atom 0)
        closed (atom [])
        sess (atom {:sid 0 :channel :ch :grace-ms 60000})]
    (with-redefs [caution.session/post! (fn [_ _ _] (swap! posted inc))
                  org.httpkit.server/close (fn [ch] (swap! closed conj ch) true)]
      (dotimes [_ 100000] (caution.session/receive! sess :ch (event 1 "click" nil))))
    (is (< @posted 100000) "events the session has not handled yet stop piling up")
    (is (= [:ch] @closed) "the client is hung up on, once")))

(deftest bad-frame
  (doseq [raw ["not json" "[1,2]" "{\"t\":\"ev\",\"id\":\"x\",\"ev\":\"click\"}"
               "{\"t\":\"ev\",\"id\":1.5,\"ev\":\"click\"}" "{\"t\":\"ev\",\"id\":1,\"ev\":7}"]]
    (let [events (atom 0)
          closed (atom [])
          sess (atom {:sid 0 :channel :ch :grace-ms 60000})]
      (with-redefs [caution.session/post! (fn [_ what _] (when (clojure.string/starts-with? what "event") (swap! events inc)))
                    org.httpkit.server/close (fn [ch] (swap! closed conj ch) true)]
        (caution.session/receive! sess :ch raw))
      (is (= [:ch] @closed) raw)
      (is (zero? @events) raw))))

(deftest crash-dialog
  (let [s (caution.session/new-session
           {:init {:n 0}
            :view (fn [_ _] [:button {:key :b :label "b"
                                      :on-click (fn [_] (throw (ex-info "secret detail" {:token "t0p"})))}])})]
    (try
      (with-redefs [caution.session/send-json! (fn [_ _] true)]
        (swap! s assoc :channel :ch)
        (caution.session/open! s :ch nil)
        (drain! s)
        (let [button (some #(when (= "button" (:type %)) (:id %)) (nodes (:tree @s)))]
          (dotimes [_ 3]
            (caution.session/receive! s :ch (event button "click" nil))
            (drain! s))))
      (let [dialogs (filter #(= "dialog" (:type %)) (nodes (:tree @s)))
            shown (pr-str (map :props (mapcat nodes dialogs)))]
        (is (= 1 (count dialogs)))
        (is (not (re-find #"secret|t0p" shown)) "the exception text stays in the server log"))
      (finally (swap! s assoc :channel nil) (c/close-session! s)))))

(deftest row-window
  (let [asked (atom [])
        r (render-step nil 1 [:table {:columns [{:key "a" :title "A"}] :row-count 10000
                                      :rows (fn [_ start end] (swap! asked conj [start end]) [])}])
        sess (doto (session-shell r (atom {})) (swap! assoc :seq 0))
        id (:id (:tree r))
        ask (fn [start end] (dispatch! sess {"id" id "ev" "visible-range" "value" {"start" start "end" end}}))]
    (with-redefs [caution.session/send-json! (fn [_ _] true)]
      (ask 0 999999999)
      (ask 9990 99999)
      (ask "x" nil)
      (ask 20000 20010))
    (is (= [[0 4095] [9990 9999] [0 0]] @asked)
        "at most 4096 rows, none past the row count, nothing for a window with no rows")))

(deftest setter-thread
  (let [sent (atom [])
        queued (atom [])
        sess (atom {:sid 0 :seq 0 :channel :ch})]
    (with-redefs [caution.session/send-json! (fn [_ msg] (swap! sent conj msg) true)
                  caution.session/post! (fn [_ _ f] (swap! queued conj f))]
      (c/set-title! sess "a")
      (c/play! sess "/a.wav")
      (is (empty? @sent))
      (is (zero? (:seq @sess)) "no seq is taken by the calling thread")
      (run! #(%) @queued)
      (is (= [1 2] (map #(get % "seq") @sent))))))

(deftest task-order
  (let [s (caution.session/new-session {:view (fn [_ _] [:panel {}])})
        running (atom 0)
        overlap (atom false)
        order (atom [])
        post! #'caution.session/post!]
    (try
      (->> (range 4)
           (mapv (fn [t] (future (dotimes [i 500]
                                   (post! s "task" (fn []
                                                     (when (< 1 (swap! running inc)) (reset! overlap true))
                                                     (swap! order conj [t i])
                                                     (swap! running dec)))))))
           (run! deref))
      (drain! s)
      (is (false? @overlap))
      (is (= 2000 (count @order)))
      (is (every? (fn [t] (= (range 500) (keep (fn [[t' i]] (when (= t t') i)) @order))) (range 4)))
      (finally (c/close-session! s)))))

(deftest detached-resume
  (let [sent (atom [])
        s (caution.session/new-session
           {:init {:n 0}
            :view (fn [state _] [:label {:text (str (:n state))}])})]
    (try
      (with-redefs [caution.session/send-json! (fn [sess msg]
                                                 (when (:channel @sess) (swap! sent conj msg) true))]
        (caution.session/open! s :ch nil)
        (drain! s)
        (caution.session/close! s :ch)
        (dotimes [_ 20] (c/swap-state! s update :n inc) (drain! s) (drain! s))
        (reset! sent [])
        (caution.session/open! s :back (:seq @s))
        (drain! s)
        (is (= ["resume" "patch"] (map #(get % "t") @sent)) "the client keeps its tree and gets the difference")
        (is (= {"text" "20"} (get-in (second @sent) ["ops" 0 "p"])))
        (testing "a client whose tree is out of date gets the current one"
          (caution.session/close! s :back)
          (c/swap-state! s update :n inc)
          (drain! s) (drain! s)
          (reset! sent [])
          (caution.session/open! s :again 0)
          (drain! s)
          (is (= ["mount"] (map #(get % "t") @sent)))
          (is (= "21" (get-in (first @sent) ["root" "p" "text"])))))
      (finally (swap! s assoc :channel nil) (c/close-session! s)))))

(deftest queued-cmd
  (let [sent (atom [])
        s (caution.session/new-session
           {:init {:n 0}
            :view (fn [state _]
                    [:panel {}
                     [:textfield {:key :f :value ""}]
                     [:button {:key :b :label (str (:n state))
                               :on-click (fn [st] (-> st (update :n inc) (c/focus :f)))}]])})]
    (try
      (with-redefs [caution.session/send-json! (fn [_ msg] (swap! sent conj msg) true)]
        (caution.session/open! s :ch nil)
        (drain! s)
        (reset! sent [])
        (caution.session/receive! s :ch (event (some #(when (= :b (:key %)) (:id %)) (nodes (:tree @s))) "click" nil))
        (drain! s) (drain! s) (drain! s)
        (is (= ["set" "cmd"] (map #(get % "op") (mapcat #(get % "ops") @sent)))))
      (finally (swap! s assoc :channel nil) (c/close-session! s)))))

(deftest save-limit
  (let [sess (atom {:sid 0 :seq 0 :channel :ch})]
    (with-redefs [caution.session/post! (fn [_ _ f] (f))
                  caution.session/send-json! (fn [_ _] true)]
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"limit"
                            (c/save-file! sess "big.bin" (byte-array (inc (* 32 1024 1024)))))))))

(deftest view-crash
  (let [sent (atom [])
        types (fn [node] (mapv #(get % "type") (get node "kids")))
        session (fn [view] (caution.session/new-session {:init {:broken false} :view view}))
        works-then-breaks (session (fn [st _]
                                     [:panel {}
                                      [:label (cond-> {:key :l :text "ok"}
                                                (:broken st) (assoc :on-hover identity))]]))
        never-works (session (fn [_ _] (throw (ex-info "no view" {}))))]
    (try
      (with-redefs [caution.session/send-json! (fn [_ msg] (swap! sent conj msg) true)
                    caution.session/post! (fn [_ _ f] (f))]
        (caution.session/open! works-then-breaks :ch nil)
        (swap! (:!state @works-then-breaks) assoc :broken true)
        (is (= ["dialog"] (for [m @sent, op (get m "ops") :when (= "insert" (get op "op"))]
                            (get-in op ["node" "type"])))
            "the dialog goes up")
        (is (= ["label" "dialog"] (mapv :type (:kids (:tree @works-then-breaks))))
            "over the tree the view last built")
        (reset! sent [])
        (caution.session/open! never-works :ch nil)
        (is (= ["dialog"] (types (get (first @sent) "root")))
            "a view that never worked still mounts, with the dialog alone"))
      (finally
        (doseq [s [works-then-breaks never-works]]
          (swap! s assoc :channel nil)
          (c/close-session! s))))))

(deftest echoes
  (let [sent (atom [])
        s (caution.session/new-session
           {:init {:on false :n 0}
            :view (fn [st _]
                    [:panel {}
                     [:checkbox {:key :c :checked (:on st) :on-toggle (fn [s v] (assoc s :on v))}]
                     [:textfield {:key :t :value "" :on-input (fn [s _] s)}]
                     [:label {:key :n :text (str (:n st))}]])})
        id (fn [k] (some #(when (= k (:key %)) (:id %)) (nodes (:tree @s))))]
    (try
      (with-redefs [caution.session/send-json! (fn [_ msg] (swap! sent conj msg) true)
                    caution.session/post! (fn [_ _ f] (f))]
        (caution.session/open! s :ch nil)
        (reset! sent [])
        (dispatch! s {"id" (id :c) "ev" "toggle" "value" true})
        (is (= [] @sent) "the client already shows the box checked")
        (dispatch! s {"id" (id :t) "ev" "input" "value" "abc"})
        (caution.session/open! s :ch nil)
        (is (= "abc" (some #(when (= (id :t) (get % "id")) (get-in % ["p" "value"]))
                           (tree-seq map? #(get % "kids") (get (last @sent) "root"))))
            "a remount gives the field back what was typed into it")
        (reset! sent [])
        (swap! (:!state @s) update :n inc)
        (is (= #{{"op" "set" "id" (id :t) "p" {"value" ""}}
                 {"op" "set" "id" (id :n) "p" {"text" "1"}}}
               (set (mapcat #(get % "ops") @sent)))
            "and the next render puts back the value the view gives it"))
      (finally (swap! s assoc :channel nil) (c/close-session! s)))))

(deftest handler-arity
  (let [!state (atom [])
        r (render-step nil 1 [:panel {}
                              [:button {:on-click #'note-click}]
                              [:button {:on-click (partial (fn [tag s] (conj s tag)) :partial)}]
                              [:checkbox {:on-toggle (fn [s & more] (conj s more))}]])
        [by-var by-partial variadic] (map :id (:kids (:tree r)))
        sess (session-shell r !state)]
    (dispatch! sess {"id" by-var "ev" "click"})
    (dispatch! sess {"id" by-partial "ev" "click"})
    (dispatch! sess {"id" variadic "ev" "toggle" "value" true})
    (is (= [:var :partial [true]] @!state))))

(deftest tree-keys
  (let [sent (atom [])
        items [{:key :src :cells ["src"] :kids [{:key 42 :cells ["main.clj"]}]}]
        s (caution.session/new-session
           {:init {:open #{:src}}
            :view (fn [st _]
                    [:panel {}
                     [:tree {:key :files
                             :columns [{:key "n" :title "Name"}]
                             :row-count (c/tree-row-count items (:open st))
                             :rows (fn [st start end] (c/tree-rows items (:open st) start end))
                             :selected-key (:picked st)
                             :on-toggle (fn [st v] (update st :open c/toggle-member (get v "key")))
                             :on-row-select (fn [st v] (assoc st :picked (get v "key")))}]])})
        tree-id #(:id (first (:kids (:tree @s))))
        ops #(mapcat (fn [m] (get m "ops")) @sent)]
    (try
      (with-redefs [caution.session/send-json! (fn [_ msg] (swap! sent conj msg) true)
                    caution.session/post! (fn [_ _ f] (f))]
        (caution.session/open! s :ch nil)
        (dispatch! s {"id" (tree-id) "ev" "visible-range" "value" {"start" 0 "end" 9}})
        (is (= ["src" "42"] (map #(get % "key") (get (last (ops)) "meta")))
            "a keyword goes out by its name, like a keyword prop")
        (dispatch! s {"id" (tree-id) "ev" "row-select" "value" {"row" 1 "key" "42"}})
        (is (= 42 (:picked (c/state s))))
        (is (= "42" (get-in @s [:tree :kids 0 :props "selectedKey"]))
            "the selection goes back out as the key the client knows the row by")
        (dispatch! s {"id" (tree-id) "ev" "toggle" "value" {"key" "src"}})
        (is (= #{} (:open (c/state s))) "so a toggle closes the row the app opened"))
      (finally (swap! s assoc :channel nil) (c/close-session! s)))))

(deftest row-reset
  (let [sent (atom [])
        s (caution.session/new-session
           {:init {:names ["a" "b"]}
            :view (fn [st _]
                    [:panel {}
                     [:table {:key :t
                              :columns [{:key "n" :title "Name"}]
                              :row-count (count (:names st))
                              :rows (fn [st start end]
                                      (map vector (subvec (:names st) start (inc end))))}]])})
        rows-ops #(for [m @sent, op (get m "ops") :when (= "rows" (get op "op"))] op)]
    (try
      (with-redefs [caution.session/send-json! (fn [_ msg] (swap! sent conj msg) true)
                    caution.session/post! (fn [_ _ f] (f))]
        (caution.session/open! s :ch nil)
        (let [id (:id (first (:kids (:tree @s))))]
          (dispatch! s {"id" id "ev" "visible-range" "value" {"start" 0 "end" 9}})
          (is (= [false [["a"] ["b"]]] ((juxt #(get % "reset") #(get % "rows")) (last (rows-ops))))
              "the rows a client asks for add to the ones it holds")
          (swap! (:!state @s) assoc :names ["b" "a"])
          (is (= [true [["b"] ["a"]]] ((juxt #(get % "reset") #(get % "rows")) (last (rows-ops))))
              "rows that changed under it replace them")))
      (finally (swap! s assoc :channel nil) (c/close-session! s)))))

(deftest context-pick
  (let [items [{:key :src :cells ["src"] :kids [{:key 42 :cells ["main.clj"]}]}]
        s (caution.session/new-session
           {:init {:picks []}
            :view (fn [_ _]
                    [:panel {}
                     [:tree {:key :files
                             :columns [{:key "n" :title "Name"}]
                             :row-count (c/tree-row-count items #{:src})
                             :rows (fn [_ start end] (c/tree-rows items #{:src} start end))
                             :context [{:id 1 :title "Open"} {:id 2 :title "Rename"}]
                             :on-context (fn [st pick] (update st :picks conj pick))}]])})
        tree-id #(:id (first (:kids (:tree @s))))]
    (try
      (with-redefs [caution.session/send-json! (fn [_ _] true)
                    caution.session/post! (fn [_ _ f] (f))]
        (caution.session/open! s :ch nil)
        (dispatch! s {"id" (tree-id) "ev" "visible-range" "value" {"start" 0 "end" 9}})
        (dispatch! s {"id" (tree-id) "ev" "context" "value" 2 "row" 1 "key" "42"})
        (dispatch! s {"id" (tree-id) "ev" "context" "value" 1})
        (is (= [{"id" 2 "row" 1 "key" 42} {"id" 1}] (:picks (c/state s)))
            "the row's key comes back as the app wrote it, and a pick off a row names none"))
      (finally (swap! s assoc :channel nil) (c/close-session! s)))))

(deftest shader-clock
  (let [sent (atom [])
        s (caution.session/new-session
           {:init {}
            :view (fn [_ _]
                    [:panel {}
                     [:shader {:key :sky :frag "f"
                               :on-clock (fn [st seconds] (assoc st :sky-at seconds))}]])})
        sky #(:id (first (:kids (:tree @s))))]
    (try
      (with-redefs [caution.session/send-json! (fn [_ msg] (swap! sent conj msg) true)
                    caution.session/post! (fn [_ _ f] (f))]
        (caution.session/open! s :ch nil #{"clock"})
        (c/swap-state! s #(-> % (c/set-clock :sky 12.5) (c/ask-clock :sky)))
        (is (= [{"op" "cmd" "id" (sky) "cmd" "clock" "value" "12.5"}
                {"op" "cmd" "id" (sky) "cmd" "clock"}]
               (get (last @sent) "ops"))
            "the client reads a value as seconds to set and no value as the question")
        (dispatch! s {"id" (sky) "ev" "clock" "value" 3.25})
        (is (= 3.25 (:sky-at (c/state s)))))
      (is (thrown? clojure.lang.ExceptionInfo (c/set-clock {} :sky ##NaN))
          "the client would take NaN as seconds")
      (finally (swap! s assoc :channel nil) (c/close-session! s)))))

(deftest large-paste
  (let [sent (atom [])
        !state (atom {})
        r (render-step nil 1 [:textarea {:on-large-paste (fn [s text] (c/insert-text (assoc s :pasted text) "[pasted]"))}])
        sess (doto (session-shell r !state) (swap! assoc :seq 0 :max-drop-bytes 100))
        id (:id (:tree r))
        b64 #(.encodeToString (java.util.Base64/getEncoder) (.getBytes ^String % "UTF-8"))]
    (with-redefs [caution.session/send-json! (fn [_ msg] (swap! sent conj msg))]
      (doseq [v [{"p" "start" "size" 6} {"p" "data" "b" (b64 "abc")} {"p" "data" "b" (b64 "déf")}]]
        (dispatch! sess {"id" id "ev" "large-paste" "value" v}))
      (is (= {} @!state) "nothing reaches the handler before the end")
      (dispatch! sess {"id" id "ev" "large-paste" "value" {"p" "end"}})
      (is (= {} @!state) "a paste short of its declared size is dropped")
      (doseq [v [{"p" "start" "size" 7} {"p" "data" "b" (b64 "abc")} {"p" "data" "b" (b64 "déf")} {"p" "end"}]]
        (dispatch! sess {"id" id "ev" "large-paste" "value" v}))
      (is (= {:pasted "abcdéf"} @!state))
      (is (= [{"op" "cmd" "id" id "cmd" "insert" "value" "[pasted]"}] (get (first @sent) "ops"))))))

(deftest height
  (let [!state (atom {})
        r (render-step nil 1 [:textarea {:on-height (fn [s h] (assoc s :h h))}])
        sess (session-shell r !state)]
    (is (= ["height"] (get-in r [:tree :props "on"])))
    (dispatch! sess {"id" (:id (:tree r)) "ev" "height" "value" 84.5})
    (is (= {:h 84.5} @!state))))

(deftest term-focus
  (let [!state (atom {})
        r (render-step nil 1 [:termgrid {:on-term-focus (fn [s f] (assoc s :focused f))}])
        sess (session-shell r !state)
        id (:id (:tree r))]
    (dispatch! sess {"id" id "ev" "term-focus" "value" "yes"})
    (is (= {} @!state) "a value that is not a boolean is ignored")
    (dispatch! sess {"id" id "ev" "term-focus" "value" false})
    (is (= {:focused false} @!state))))

(deftest pop-menu
  (let [!state (atom {})
        r (render-step nil 1 [:button {:label "More"
                                       :pop-menu [{:id 1 :title "Copy"} {:id 2 :title "Delete"}]
                                       :on-pop-menu (fn [s pick] (assoc s :pick pick))}])
        sess (session-shell r !state)]
    (is (= ["pop-menu"] (get-in r [:tree :props "on"])))
    (dispatch! sess {"id" (:id (:tree r)) "ev" "pop-menu" "value" 2})
    (is (= {:pick {"id" 2}} @!state))))

(deftest row-toggle
  (let [items [{:key :src :cells ["src"] :kids [{:key 42 :cells ["main.clj"]}]}]
        s (caution.session/new-session
           {:init {:open #{:src} :toggles []}
            :view (fn [st _]
                    [:panel {}
                     [:tree {:key :files
                             :columns [{:key "n" :title "Name"}]
                             :row-count (c/tree-row-count items (:open st))
                             :rows (fn [st start end] (c/tree-rows items (:open st) start end))
                             :on-row-toggle (fn [st k expanded?]
                                              (-> st
                                                  (update :toggles conj [k expanded?])
                                                  (update :open (if expanded? conj disj) k)))}]])})
        tree-id #(:id (first (:kids (:tree @s))))]
    (try
      (with-redefs [caution.session/send-json! (fn [_ _] true)
                    caution.session/post! (fn [_ _ f] (f))]
        (caution.session/open! s :ch nil)
        (is (= ["toggle" "visible-range"] (get-in @s [:tree :kids 0 :props "on"])))
        (dispatch! s {"id" (tree-id) "ev" "visible-range" "value" {"start" 0 "end" 9}})
        (dispatch! s {"id" (tree-id) "ev" "toggle" "value" {"key" "42"}})
        (dispatch! s {"id" (tree-id) "ev" "toggle" "value" {"key" "src"}})
        (dispatch! s {"id" (tree-id) "ev" "toggle" "value" {"key" "src"}})
        (is (= [[:src false] [:src true]] (:toggles (c/state s)))
            "a leaf does not toggle, and the key comes back as the app wrote it"))
      (finally (swap! s assoc :channel nil) (c/close-session! s)))))
