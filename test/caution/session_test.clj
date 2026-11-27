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

(deftest tree-rows-flatten-and-ship-meta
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
    ;; the session splits {:cells :meta} rows into the wire's rows + meta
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

(deftest keyed-row-select-echoes-the-key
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
    (is (= "E00004" (get-in @sess [:index tbl-id :props "selectedKey"])))))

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

(deftest save-and-clipboard-go-out-as-ops
  (let [sent (atom [])
        sess (atom {:sid 0 :seq 0})]
    (with-redefs [caution.session/send-json! (fn [_ msg] (swap! sent conj msg))]
      (c/save-file! sess "r.csv" (.getBytes "a,b" "UTF-8"))
      (c/write-clipboard! sess "copied"))
    (is (= [{"op" "save" "name" "r.csv" "data" "YSxi"}] (get (first @sent) "ops")))
    (is (= [{"op" "clipboard" "text" "copied"}] (get (second @sent) "ops")))))

(deftest visibility-reaches-the-handler
  (let [!state (atom {})
        sess (atom {:sid 0 :!state !state})]
    (is (c/visible? sess))
    (c/set-visible! sess (fn [s v] (assoc s :visible v)))
    (dispatch! sess {"id" 0 "ev" "visible" "value" false})
    (is (false? (:visible @!state)))
    (is (not (c/visible? sess)))))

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

(deftest a-session-whose-state-is-not-a-map-renders-and-handles-clicks
  (let [sent (atom [])
        s (caution.session/new-session
           {:init 0
            :view (fn [n _] [:button {:key :b :label (str n) :on-click inc}])})]
    (try
      (with-redefs [caution.session/send-json! (fn [_ msg] (swap! sent conj msg) true)]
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

(deftest fonts-follow-the-mount-contract
  (let [sent (atom [])
        sess (atom {:sid 0 :seq 0 :tree {:id 1 :type "panel" :props {} :kids []}})]
    (with-redefs [caution.session/send-json! (fn [_ msg] (swap! sent conj msg))]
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

(deftest a-handler-runs-once-while-another-thread-changes-state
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
      (with-redefs [caution.session/send-json! (fn [_ msg] (swap! sent conj msg) true)]
        (swap! s assoc :channel :ch)
        (caution.session/open! s :ch nil)
        (let [deadline (+ (System/currentTimeMillis) 3000)]
          (while (and (nil? (:tree @s)) (< (System/currentTimeMillis) deadline)) (Thread/sleep 10))
          (caution.session/receive! s :ch (clojure.data.json/write-str
                                           {"t" "ev" "id" (:id (:tree @s)) "ev" "click"}))
          (while (and (not= {:n 1 :clicked true} (c/state s)) (< (System/currentTimeMillis) deadline))
            (Thread/sleep 10))))
      (is (= {:n 1 :clicked true} (c/state s)))
      (is (= 1 @runs))
      (is (= 1 (count (filter (fn [m] (some #(= "save" (get % "op")) (get m "ops"))) @sent))))
      (finally (swap! s assoc :channel nil) (c/close-session! s)))))
