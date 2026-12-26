(ns caution.session
  (:require [caution.diff :as d]
            [caution.fonts :as fonts]
            [caution.wire :as w]
            [clojure.data.json :as json]
            [clojure.string :as str]
            [org.httpkit.server :as hk])
  (:import [java.io IOException]
           [java.lang.reflect Field]
           [java.nio ByteBuffer]
           [java.nio.channels SelectionKey SocketChannel]
           [java.nio.charset StandardCharsets]
           [java.util Base64 List]
           [java.util.concurrent ConcurrentLinkedQueue Executors ExecutorService Future
            ScheduledExecutorService ThreadFactory TimeUnit]
           [java.util.concurrent.atomic AtomicInteger]
           [org.httpkit HttpUtils]
           [org.httpkit.server AsyncChannel HttpServer ServerAtta WSDecoder]))

(defonce ^:private registry (atom {}))      ; token -> session

(defonce ^:private sid-counter (atom 0))

(defonce ^:private ^ScheduledExecutorService timer
  (Executors/newSingleThreadScheduledExecutor))

(defonce ^:private ^ExecutorService workers
  (Executors/newCachedThreadPool
   (reify ThreadFactory
     (newThread [_ task]
       (doto (Thread. task "caution-session") (.setDaemon true))))))

(defn- log [& args] (apply println "caution:" args))

(def ^:private debug?
  "True when CAUTION_DEBUG is set. Logs every outgoing message."
  (some? (System/getenv "CAUTION_DEBUG")))

(declare close!)

(defn- hang-up!
  [sess ch why]
  (log (format "session %d hanging up: %s" (:sid @sess) why))
  (close! sess ch)
  (some-> ch hk/close)
  false)

(def ^:private max-save-bytes (* 32 1024 1024))

(def ^:private max-unsent-bytes (* 2 max-save-bytes))

(def ^:private ^Field channel-key
  (doto (.getDeclaredField AsyncChannel "key") (.setAccessible true)))

(def ^:private ^Field channel-server
  (doto (.getDeclaredField AsyncChannel "server") (.setAccessible true)))

(def ^:private ^Field queued-writes
  (doto (.getDeclaredField ServerAtta "toWrites") (.setAccessible true)))

(defn- unsent-bytes
  [ch]
  (let [connection (.attachment ^SelectionKey (.get channel-key ch))]
    (locking connection
      (reduce (fn [n ^ByteBuffer b] (+ n (.remaining b))) 0 ^List (.get queued-writes connection)))))

(defn- abandon!
  [ch]
  (try
    (.shutdownOutput ^SocketChannel (.channel ^SelectionKey (.get channel-key ch)))
    (catch IOException _ nil)))

(defn- accepting?
  [sess ch]
  (or (<= (unsent-bytes ch) max-unsent-bytes)
      (do (hang-up! sess ch "the client stopped reading")
          (abandon! ch)
          false)))

(defn- send-text! [sess ch ^String text]
  (and (accepting? sess ch) (hk/send! ch text)))

(defn- send-encoded!
  [sess ch ^bytes text]
  (and (accepting? sess ch)
       (hk/open? ch)
       (let [frame (HttpUtils/WsEncode WSDecoder/OPCODE_TEXT text)]
         (.tryWrite ^HttpServer (.get channel-server ch)
                    ^SelectionKey (.get channel-key ch)
                    ^"[Ljava.nio.ByteBuffer;" (into-array ByteBuffer [frame]))
         true)))

(defn- send-json! [sess msg]
  (when-let [ch (:channel @sess)]
    (if-let [raw (try (json/write-str msg)
                      (catch Exception e
                        (log (format "session %d cannot encode a %s message: %s"
                                     (:sid @sess) (get msg "t") (.getMessage e)))
                        nil))]
      (send-text! sess ch raw)
      (hang-up! sess ch "a message could not be encoded, so the client remounts"))))

(defn- kname [k]
  (if (or (keyword? k) (symbol? k)) (name k) (str k)))

;; a node is addressed by its :key, or by its "name" from a ui document
(defn- key-id [node k]
  (if (or (= (:key node) k)
          (and (some? (:key node)) (= (kname (:key node)) (kname k)))
          (= (get-in node [:props "name"]) (kname k)))
    (:id node)
    (some #(key-id % k) (:kids node))))

(defn- cmd-ops [tree index cmds]
  (keep (fn [{:keys [k cmd value]}]
          (when-let [id (key-id tree k)]
            (cond-> {"op" "cmd" "id" id "cmd" cmd}
              value (assoc "value" value)
              (= cmd "value") (assoc "value" (some-> (get-in (index id) [:props "value"]) str)))))
        cmds))

(defn- note-older-client!
  [sess cap what sent?]
  (let [{:keys [caps noted sid]} @sess]
    (when (and (not (contains? caps cap)) (not (contains? noted cap)) (sent?))
      (swap! sess update :noted (fnil conj #{}) cap)
      (log (format "session %d: this client is older than %s" sid what)))))

(def ^:private arrays-note "shader arrays, so a shader that reads them will not draw")

(defn- has-arrays?
  [wire-node]
  (or (contains? (get wire-node "p") "arrays")
      (some has-arrays? (get wire-node "kids"))))

(defn- sends-arrays? [op]
  (case (get op "op")
    "set" (contains? (get op "p") "arrays")
    "insert" (has-arrays? (get op "node"))
    false))

(defn- clock-cmd? [op]
  (and (= "cmd" (get op "op")) (= "clock" (get op "cmd"))))

(declare drop-sent-cookies! end-capture! post!)

(defn- mount-capture
  [sess {:keys [capture-fn capture-at caps]}]
  (when capture-fn
    (if (contains? caps "capture")
      capture-at
      (post! sess "capture"
             (fn [] (when (= capture-at (:capture-at @sess)) (end-capture! sess "")))))))

(defn- send-mount! [sess]
  (let [[old m] (swap-vals! sess (fn [m] (cond-> (update m :seq inc)
                                           (:win m) (assoc-in [:win :frame-ask] false))))
        capture (mount-capture sess m)
        [zoom ui mono] [(:zoom m 1.0) (get-in m [:text-scale 0] 1.0) (get-in m [:text-scale 1] 1.0)]
        focus (some->> (:focus-key m) (key-id (:tree m)))
        bundle (when-let [version (:bundle-version m)] (version))
        root (w/->wire (:tree m) (:echoes m))]
    (when debug? (log (format "session %d -> mount" (:sid m))))
    (note-older-client! sess "arrays" arrays-note #(has-arrays? root))
    (when (send-json! sess (cond-> {"t" "mount" "seq" (:seq m) "sid" (:token m)
                              "root" root
                              "fileCap" (:max-drop-bytes m)}
                       bundle        (assoc "bundle" bundle)
                       focus         (assoc "focus" focus)
                       (:theme m)    (assoc "theme" (:theme m))
                       (:metrics m)  (assoc "metrics" (:metrics m))
                       (:sounds m)   (assoc "sounds" (:sounds m))
                       (seq (:loops m)) (assoc "loops" (:loops m))
                       (:menu m)     (assoc "menu" (:menu m))
                       (:title m)    (assoc "title" (:title m))
                       (:motion m)   (assoc "motion" (name (:motion m)))
                       (not= 1.0 (double zoom)) (assoc "zoom" zoom)
                       (or (not= 1.0 (double ui)) (not= 1.0 (double mono))) (assoc "textScale" [ui mono])
                       (integer? capture) (assoc "capture" capture)
                       (get-in old [:win :frame-ask]) (assoc "frame" (get-in m [:win :frame]))
                       (seq (:cookies m)) (assoc "cookies" (:cookies m))
                       (:shortcuts m) (assoc "shortcuts" (:shortcuts m))
                       (:font-roles m) (assoc "fonts" (:font-roles m))
                       (or (:preloads m) (:sound-preloads m) (:fonts m))
                       (assoc "resources"
                              (cond-> {}
                                (:preloads m)       (assoc "images" (:preloads m))
                                (:sound-preloads m) (assoc "sounds" (:sound-preloads m))
                                (:fonts m)          (assoc "fonts" (:fonts m))))))
      (drop-sent-cookies! sess (count (:cookies m))))))

(defn- send-ops! [sess ops]
  (when (seq ops)
    (let [m (swap! sess update :seq inc)]
      (when debug?
        (log (format "session %d -> patch: %s%s" (:sid m)
                     (frequencies (map #(get % "op") ops))
                     (if-let [r (first (filter #(= "rows" (get % "op")) ops))]
                       (format " start=%s n=%s first=%s"
                               (get r "start") (count (get r "rows"))
                               (first (get r "rows")))
                       ""))))
      (note-older-client! sess "arrays" arrays-note #(some sends-arrays? ops))
      (note-older-client! sess "clock" "the shader clock command" #(some clock-cmd? ops))
      (send-json! sess {"t" "patch" "seq" (:seq m) "ops" (vec ops)}))))

(def ^:private max-row-window 4096)

(defn- row-window
  [value]
  (let [row (fn [k]
              (let [n (when (map? value) (get value k))]
                (if (number? n) (long (min (max n 0) Integer/MAX_VALUE)) 0)))
        start (row "start")]
    [start (min (max (row "end") (dec start)) (+ start max-row-window -1))]))

(defn- table-rows
  [node state start end]
  (let [row-count (get-in node [:props "rowCount"])
        end (if (number? row-count) (min end (dec (long row-count))) end)]
    (when-let [f (and (<= start end) (:rows node))]
      (let [raw   (vec (f state start end))
            tree? (map? (first raw))]
        (cond-> {:rows (mapv (fn [r] (mapv str (if tree? (:cells r) r))) raw)}
          tree? (assoc :meta (mapv (fn [{{:keys [key d k x]} :meta}]
                                     (cond-> {"key" (kname key) "d" (if (number? d) (long d) 0)}
                                       k (assoc "k" true)
                                       x (assoc "x" true)))
                                   raw)
                       :keys (into {} (map (fn [row] (let [k (:key (:meta row))] [(kname k) k]))) raw)))))))

(defn- rows-op [id start reset {:keys [rows meta]}]
  (cond-> {"op" "rows" "id" id "start" start "reset" reset "rows" rows}
    meta (assoc "meta" meta)))

(def ^:private max-row-keys (* 2 max-row-window))

(defn- hold-rows
  [sess-map id w reset?]
  (let [known (if reset? nil (get-in sess-map [:row-keys id]))
        known (if (< max-row-keys (+ (count known) (count (:keys w)))) nil known)]
    (cond-> (assoc-in sess-map [:rows-cache id] w)
      (:keys w) (assoc-in [:row-keys id] (merge known (:keys w))))))

(defn- refresh-rows!
  [sess]
  (let [{:keys [index ranges !state]} @sess
        state @!state
        gone (remove #(contains? index %) (keys ranges))]
    (when (seq gone)
      (swap! sess (fn [m]
                    (reduce (fn [m k] (update m k #(apply dissoc % gone)))
                            m
                            [:ranges :rows-cache :row-keys]))))
    (doseq [[id [start end]] ranges
            :let [w (some-> (get index id) (table-rows state start end))]
            :when (and w (not= w (get-in @sess [:rows-cache id])))]
      (swap! sess hold-rows id w true)
      (send-ops! sess [(rows-op id start true w)]))))

(declare crash-dialog schedule-render!)

(defn- report!
  [sess what ^Throwable t]
  (log (format "session %d error in %s: %s" (:sid @sess) what (.getMessage t)))
  (.printStackTrace t)
  (when-not (:crash-dialog @sess)
    (swap! sess assoc :crash-dialog (crash-dialog sess))
    true))

(defn- app-part
  [tree]
  (if (= ::crash-dialog (:key (peek (:kids tree))))
    (update tree :kids pop)
    tree))

(defn- app-tree
  [sess state]
  (let [{:keys [view tree]} @sess
        last-built (app-part tree)]
    (try
      (binding [w/*caps* (or (:caps @sess) #{})]
        (w/normalize (view state sess) last-built))
      (catch Throwable t
        (report! sess "the view" t)
        (or last-built (w/normalize [:panel {}]))))))

(defn- rebuild!
  [sess]
  (let [{:keys [!state tree next-id index echoes caps]} @sess
        [state] (swap-vals! !state #(if (map? %) (dissoc % :caution.core/cmds) %))
        cmds (when (map? state) (:caution.core/cmds state))
        app (app-tree sess state)
        dialog (:crash-dialog @sess)
        new (if dialog
              (-> app (update :kids conj dialog) (dissoc :form))
              app)
        {:keys [tree ops next-id index remount?]} (d/reconcile tree new next-id index echoes caps)]
    (swap! sess assoc :tree tree :next-id next-id :index index :echoes nil :stale false)
    (when-let [k (:k (last (filter #(= "focus" (:cmd %)) cmds)))]
      (swap! sess assoc :focus-key k))
    {:ops ops :remount? remount? :cmd-ops (cmd-ops tree index cmds)}))

(defn- render!
  [sess]
  (if (:channel @sess)
    (let [{:keys [ops remount? cmd-ops]} (rebuild! sess)]
      (if remount?
        (do (send-mount! sess) (send-ops! sess cmd-ops))
        (send-ops! sess (into (vec ops) cmd-ops)))
      (refresh-rows! sess))
    (swap! sess assoc :stale true)))

(defn- guard
  [sess what f]
  (try
    (f)
    (catch Throwable t
      (when (report! sess what t)
        (try
          (render! sess)
          (catch Throwable t2
            (log "failed to show crash dialog:" (.getMessage t2))))))))

(defn- run-tasks
  [sess ^ConcurrentLinkedQueue tasks ^AtomicInteger waiting]
  (loop []
    (let [[what f] (.poll tasks)]
      (guard sess what f)
      (when (pos? (.decrementAndGet waiting))
        (recur)))))

(defn- post!
  [sess what f]
  (let [{:keys [^ConcurrentLinkedQueue tasks ^AtomicInteger waiting expired]} @sess]
    (when-not expired
      (.add tasks [what f])
      (when (zero? (.getAndIncrement waiting))
        (.execute workers ^Runnable (fn [] (run-tasks sess tasks waiting)))))))

(defn- push-ops!
  [sess ops]
  (post! sess "send" (fn [] (send-ops! sess ops))))

(defn- schedule-render! [sess]
  (when (compare-and-set! (:dirty @sess) false true)
    (post! sess "render"
           (fn []
             (reset! (:dirty @sess) false)
             (render! sess)))))

(defn state
  "The current app state."
  [sess] @(:!state @sess))

(defn swap-state!
  "Applies f to the session state on the session's thread and re-renders. The
  new state shows up in the next render or handler."
  [sess f & args]
  (post! sess "swap-state" (fn [] (apply swap! (:!state @sess) f args)))
  nil)

(defn set-theme!
  "Sets the color tokens, a map of token name to color string."
  [sess tokens]
  (swap! sess assoc :theme tokens)
  (push-ops! sess [{"op" "theme" "tokens" tokens}])
  nil)

(defn set-metrics!
  "Sets the metric tokens, a map of token name to a number in logical px."
  [sess tokens]
  (swap! sess assoc :metrics tokens)
  (push-ops! sess [{"op" "metrics" "metrics" tokens}])
  nil)

(defn set-motion!
  "Sets decorative motion to :system, :full or :reduced. :system follows the OS
  setting and is the default."
  [sess motion]
  (swap! sess assoc :motion motion)
  (push-ops! sess [{"op" "motion" "motion" (name motion)}])
  nil)

(defn- drop-sent-cookies! [sess n]
  (swap! sess update :cookies #(vec (drop n %))))

;; unlike ops these wait out a disconnect, a resume can't rebuild them from
;; the tree. the seq only moves when something is actually sent so a resume
;; ack still matches
(defn- flush-cookies! [sess]
  (let [cs (:cookies @sess)]
    (when (and (seq cs) (:channel @sess))
      (let [m (swap! sess update :seq inc)
            ops (mapv (fn [c] {"op" "cookie" "cookie" c}) cs)]
        (when (send-json! sess {"t" "patch" "seq" (:seq m) "ops" ops})
          (drop-sent-cookies! sess (count cs)))))))

(defn- set-cookie-str [{:keys [name value path domain max-age secure same-site]}]
  (let [name (kname name)
        value (str value)]
    (when (and (re-matches #"[!#$%&'*+\-.^_`|~0-9A-Za-z]+" name)
               (re-matches #"[\x21\x23-\x2B\x2D-\x3A\x3C-\x5B\x5D-\x7E]*" value))
      (cond-> (str name "=" value "; Path=" (or path "/"))
        domain    (str "; Domain=" domain)
        max-age   (str "; Max-Age=" (max 0 max-age))
        secure    (str "; Secure")
        same-site (str "; SameSite=" (str/capitalize (kname same-site)))))))

(defn set-cookie!
  "Stores cookie c on the client, sent on every later connection. c is
  {:name :value :max-age :path :domain :secure :same-site}. A negative
  :max-age deletes it. :path defaults to /."
  [sess c]
  (if-let [raw (set-cookie-str c)]
    (do (swap! sess update :cookies (fnil conj []) raw)
        (post! sess "cookies" (fn [] (flush-cookies! sess))))
    (log (format "session %d dropped invalid cookie %s" (:sid @sess) (pr-str (:name c)))))
  nil)

(defn set-title!
  "Sets the window title."
  [sess title]
  (swap! sess assoc :title title)
  (push-ops! sess [{"op" "title" "title" title}])
  nil)

(defn preload!
  "Loads images into the client's cache before first use."
  [sess & srcs]
  (let [known (set (:preloads @sess))
        fresh (vec (remove known srcs))]
    (when (seq fresh)
      (swap! sess update :preloads (fnil into []) fresh)
      (push-ops! sess [{"op" "resource" "images" fresh}])))
  nil)

(defn add-font!
  "Registers font files under a family, by URL or data: URI."
  [sess family & srcs]
  (let [known (set (some #(when (= family (get % "family")) (get % "srcs")) (:fonts @sess)))
        fresh (vec (distinct (remove known srcs)))]
    (when (seq fresh)
      (swap! sess update :fonts
             (fn [fs]
               (let [fs (vec fs)
                     i (first (keep-indexed #(when (= family (get %2 "family")) %1) fs))]
                 (if i
                   (update-in fs [i "srcs"] into fresh)
                   (conj fs {"family" family "srcs" fresh})))))
      (push-ops! sess [{"op" "resource" "fonts" [{"family" family "srcs" fresh}]}])))
  nil)

(defn set-fonts!
  "Sets the UI family, the mono family and the fallback families tried in
  order."
  [sess ui mono & fallback]
  (let [roles {"ui" ui "mono" mono "fallback" (vec fallback)}]
    (swap! sess assoc :font-roles roles)
    (push-ops! sess [(assoc roles "op" "fonts")]))
  nil)

(defn set-sounds!
  "Sets the gesture sounds, a map of token to WAV source. Tokens are press,
  toggle, select, open, close and type."
  [sess tokens]
  (swap! sess assoc :sounds tokens)
  (push-ops! sess [{"op" "sounds" "tokens" tokens}])
  nil)

(defn preload-sounds!
  "Decodes WAV sources on the client before their first play!."
  [sess & srcs]
  (let [known (set (:sound-preloads @sess))
        fresh (vec (remove known srcs))]
    (when (seq fresh)
      (swap! sess update :sound-preloads (fnil into []) fresh)
      (push-ops! sess [{"op" "resource" "sounds" fresh}])))
  nil)

(defn play!
  "Plays a WAV once on the client, by URL or data: URI. A browser drops sounds
  until the user has clicked or typed."
  [sess src]
  (push-ops! sess [{"op" "play" "src" src}])
  nil)

(defn loop!
  "Plays src on repeat until stop!."
  [sess src]
  (when-not (some #{src} (:loops @sess))
    (swap! sess update :loops (fnil conj []) src)
    (push-ops! sess [{"op" "play" "src" src "loop" true}]))
  nil)

(defn stop!
  "Stops every playing instance of src."
  [sess src]
  (swap! sess update :loops (fn [ls] (vec (remove #{src} ls))))
  (push-ops! sess [{"op" "stop" "src" src}])
  nil)

(defn stop-all!
  "Stops every sound."
  [sess]
  (swap! sess assoc :loops nil)
  (push-ops! sess [{"op" "stop"}])
  nil)

(defn set-shortcuts!
  [sess shortcuts]
  (let [specs (vec (map-indexed (fn [i c] {"id" (inc i) "shortcut" (:shortcut c)}) shortcuts))
        hs (into {} (map-indexed (fn [i c] [(inc i) (:handler c)]) shortcuts))]
    (swap! sess assoc :shortcuts specs :shortcut-handlers hs)
    (push-ops! sess [{"op" "shortcuts" "shortcuts" specs}]))
  nil)

(defn set-aux!
  "Sets the handler for mouse buttons 4 and 5, (fn [state button]). The client
  never navigates on them."
  [sess f]
  (swap! sess assoc :aux-handler f)
  nil)

(defn set-fullscreen!
  "Sets the handler for entering and leaving system fullscreen,
  (fn [state on?])."
  [sess f]
  (swap! sess assoc :fullscreen-handler f)
  nil)

(defn fullscreen?
  "True when the window was last reported in system fullscreen."
  [sess] (boolean (:fullscreen @sess)))

(defn set-focus!
  "Sets the handler for the window gaining and losing focus,
  (fn [state focused?]). A hidden browser tab counts as unfocused."
  [sess f]
  (swap! sess assoc :focus-handler f)
  nil)

(defn focused?
  "The last reported window focus. True until the client says otherwise."
  [sess] (not (:unfocused @sess false)))

(defn set-visible!
  "Sets the handler for the native window being shown or hidden,
  (fn [state visible?])."
  [sess f]
  (swap! sess assoc :visible-handler f)
  nil)

(defn visible?
  "The last reported window visibility. True until the client says otherwise."
  [sess] (not (:hidden @sess false)))

(defn set-file-drop!
  "Sets the handler for files dropped on the window, (fn [state files x y]).
  Each file is {:name :type :data} with :data a byte array. Runs once per drop
  after every byte has arrived."
  [sess f]
  (swap! sess assoc :file-drop-handler f)
  nil)

(defn set-file-drag!
  "Sets the handler for a file drag entering and leaving the window,
  (fn [state over?]). over? is false again when the drop lands."
  [sess f]
  (swap! sess assoc :file-drag-handler f)
  nil)

(defn- save-message
  ^bytes [seq name ^bytes data]
  (let [head (.getBytes (str "{\"t\":\"patch\",\"seq\":" seq ",\"ops\":[{\"op\":\"save\",\"name\":"
                             (json/write-str name) ",\"data\":\"")
                        StandardCharsets/US_ASCII)
        tail (.getBytes "\"}]}" StandardCharsets/US_ASCII)
        encoded (* 4 (quot (+ (alength data) 2) 3))
        out (byte-array (+ (alength head) encoded (alength tail)))]
    ;; the encoder only writes at offset 0, so encode there and shift into place
    (.encode (Base64/getEncoder) data out)
    (System/arraycopy out 0 out (alength head) encoded)
    (System/arraycopy head 0 out 0 (alength head))
    (System/arraycopy tail 0 out (+ (alength head) encoded) (alength tail))
    out))

(defn save-file!
  "Sends a file for the client to save. The browser downloads it and the native
  terminal writes it to Downloads."
  [sess name ^bytes data]
  (when (< max-save-bytes (alength data))
    (throw (ex-info (format "caution: a save of %d bytes is over the limit of %d"
                            (alength data) max-save-bytes)
                    {:name name})))
  (post! sess "save"
         (fn []
           (let [seq (:seq (swap! sess update :seq inc))]
             (when-let [ch (:channel @sess)]
               (send-encoded! sess ch (save-message seq name data))))))
  nil)

(defn write-clipboard!
  "Puts text on the client's clipboard."
  [sess text]
  (push-ops! sess [{"op" "clipboard" "text" text}])
  nil)

(defn set-menu!
  "Replaces the menu bar. See caution.core/set-menu! for the shape."
  [sess menus]
  (let [{:keys [menu handlers]} (w/menus->wire menus)]
    (swap! sess assoc :menu menu :menu-handlers handlers)
    (push-ops! sess [{"op" "menu" "menu" menu}]))
  nil)

(defn identity-of
  "What :authorize returned for the connection that opened this session."
  [sess] (:identity @sess))

(defn request
  "The HTTP request that opened the session."
  [sess] (:request @sess))

(defn viewport
  "The client's last reported window size as [w h] in logical px."
  [sess] [(:vw @sess) (:vh @sess)])

(defn closed?
  "True while no client is attached."
  [sess] (:closed @sess false))

(defn alive?
  "False once the session has expired."
  [sess] (not (:expired @sess false)))

(defn rerender-all!
  "Re-renders every live session against its current state. Returns the count."
  []
  (let [sessions (vals @registry)]
    (doseq [sess sessions] (schedule-render! sess))
    (count sessions)))

(defn- crash-dialog [sess]
  (let [dismiss (fn [state]
                  (swap! sess dissoc :crash-dialog)
                  (schedule-render! sess)
                  state)]
    (w/normalize
     [:dialog {:key ::crash-dialog :title "Internal error" :card-size [540 190]
               :on-dismiss dismiss}
      [:label {:text "a server-side handler threw; the app may be in an inconsistent state"
               :font-size 13 :color "$inkDim" :anchor {:left 20 :top 14 :right 20}}]
      [:label {:text (format "session %d - the details are in the server log" (:sid @sess))
               :font-size 12 :mono true :color "#ff6b6b" :selectable true
               :anchor {:left 20 :top 44 :right 20}}]
      [:button {:label "Dismiss" :on-click dismiss
                :anchor {:right 20 :bottom 16}}]])))

(def ^:private max-drop-files 1024)

(defn- num-or-0 [x] (if (number? x) x 0))

(defn- drop-start [v max-bytes]
  (let [raw (get v "files")]
    (when (and (sequential? raw) (seq raw) (<= (count raw) max-drop-files))
      (when-let [files (reduce (fn [[total files] f]
                                 (let [size (when (map? f) (get f "size"))]
                                   (if (and (number? size) (<= 0 size max-bytes)
                                            (<= (+ total size) max-bytes))
                                     [(+ total size)
                                      (conj files {:name (str (get f "name" ""))
                                                   :type (str (get f "type" ""))
                                                   :size (long size)
                                                   :buf (java.io.ByteArrayOutputStream.)})]
                                     (reduced nil))))
                               [0 []]
                               raw)]
        {:x (num-or-0 (get v "x")) :y (num-or-0 (get v "y")) :files (second files)}))))

(defn apply-drop
  "Applies one filedrop phase to the drop being assembled. Returns
  [next-drop done]. done is {:files :x :y} once every byte has arrived.
  Malformed or oversized input discards the drop."
  [d v max-bytes]
  (case (get v "p")
    "start" [(drop-start v max-bytes) nil]
    "data" (let [i (get v "f")
                 f (when (and d (integer? i) (< -1 i (count (:files d)))) (nth (:files d) i))
                 b (try (.decode (java.util.Base64/getDecoder) (str (get v "b")))
                        (catch IllegalArgumentException _ nil))]
             (if (and f b (<= (+ (.size ^java.io.ByteArrayOutputStream (:buf f)) (alength ^bytes b))
                              (:size f)))
               (do (.write ^java.io.ByteArrayOutputStream (:buf f) ^bytes b) [d nil])
               [nil nil]))
    "end" (if (and d (every? #(= (:size %) (.size ^java.io.ByteArrayOutputStream (:buf %))) (:files d)))
            [nil {:x (:x d) :y (:y d)
                  :files (mapv (fn [f] {:name (:name f) :type (:type f)
                                        :data (.toByteArray ^java.io.ByteArrayOutputStream (:buf f))})
                               (:files d))}]
            [nil nil])
    [d nil]))

(defn apply-paste
  "Applies one large-paste phase from field id to the paste being assembled.
  Returns [next-paste text]. text is the whole paste once every byte has
  arrived. Malformed or oversized input, or input from another field, discards
  the paste."
  [p id v max-bytes]
  (case (get v "p")
    "start" (let [size (get v "size")]
              [(when (and (number? size) (< 0 size) (<= size max-bytes))
                 {:id id :size (long size) :buf (java.io.ByteArrayOutputStream.)})
               nil])
    "data" (let [b (try (.decode (java.util.Base64/getDecoder) (str (get v "b")))
                        (catch IllegalArgumentException _ nil))]
             (if (and p b (= id (:id p))
                      (<= (+ (.size ^java.io.ByteArrayOutputStream (:buf p)) (alength ^bytes b))
                          (:size p)))
               (do (.write ^java.io.ByteArrayOutputStream (:buf p) ^bytes b) [p nil])
               [nil nil]))
    "end" (if (and p (= id (:id p)) (= (:size p) (.size ^java.io.ByteArrayOutputStream (:buf p))))
            [nil (.toString ^java.io.ByteArrayOutputStream (:buf p) "UTF-8")]
            [nil nil])
    [p nil]))

(declare close-session! note-frame!)

(defrecord PassTab [state])

(defrecord Insert [state text])

(def ^:private echo-props
  "Props to update in the server's copy of the tree for events whose value the
  client already shows."
  {"toggle"       (fn [v] {"checked" v})
   "input"        (fn [v] {"value" v})
   "commit"       (fn [v] {"value" v})
   "submit"       (fn [v] {"value" v})
   "select"       (fn [v] {"selected" v})
   ;; Keyed tables send {"row" i "key" k}, and selection identity is the key.
   "row-select"   (fn [v] (if (map? v)
                            {"selectedKey" (get v "key")}
                            {"selected" v}))
   "split-resize" (fn [v] {"pos" v})
   "playing"      (fn [v] {"playing" (boolean v)})
   "muted"        (fn [v] {"muted" (boolean v)})
   "tab"          (fn [v] {"value" (get v "value")})
   "sort"         (fn [v] {"sortBy" {"key" (get v "key")
                                     "dir" (if (get v "asc") "asc" "desc")}})})

(def ^:private bare-events #{"click" "dismiss" "ended"})

(def ^:private row-events #{"toggle" "row-select" "row-activate" "cell-activate" "context"})

(defn- context-pick
  [{:strs [value row key]}]
  (let [on-row? (and (integer? row) (not (neg? row)))]
    (cond-> {"id" value}
      on-row? (assoc "row" row)
      (and on-row? (string? key) (not= "" key)) (assoc "key" key))))

(defn- with-app-key
  [sess id ev value]
  (let [known (get-in @sess [:row-keys id])
        wire-key (when (and known (row-events ev) (map? value)) (get value "key"))]
    (if (contains? known wire-key)
      (assoc value "key" (get known wire-key))
      value)))

(defn- row-toggle!
  "Calls the row-toggle handler (h state key expanded?) for an expandable row
  the client holds."
  [sess node id value]
  (when-let [h (get-in node [:handlers "row-toggle"])]
    (let [wire-key (get value "key")
          meta (get-in @sess [:rows-cache id :meta])
          at (first (keep-indexed (fn [i m] (when (= wire-key (get m "key")) i)) meta))
          row (when at (nth meta at))]
      (when (get row "k")
        (let [expanded? (not (get row "x"))
              k (get-in @sess [:row-keys id wire-key] wire-key)]
          ;; flipped here so a second toggle queued before the next render
          ;; reports the other direction
          (swap! sess assoc-in [:rows-cache id :meta at]
                 (if expanded? (assoc row "x" true) (dissoc row "x")))
          (swap! (:!state @sess) (fn [s] (or (h s k expanded?) s))))))))

(defn- window-report!
  [sess handler-key k invert? flag]
  (when (not= flag (boolean (get @sess k)))
    (swap! sess assoc k flag)
    (when-let [h (get @sess handler-key)]
      (let [v (if invert? (not flag) flag)]
        (swap! (:!state @sess) (fn [s] (or (h s v) s)))))))

(defn- dispatch! [sess {:strs [id ev value] :as msg}]
  (let [id (or id 0)]
    (cond
      ;; Session-level events carry node id 0, because no widget owns them.
      (zero? id)
      (case ev
        "resize" (let [w (get value "w") h (get value "h")]
                   (when (and w h (pos? w))
                     (swap! sess assoc :vw w :vh h)
                     (schedule-render! sess)))
        "menu"   (when-let [h (and (number? value)
                                   (get (:menu-handlers @sess) (long value)))]
                   (swap! (:!state @sess) (fn [s] (or (h s) s))))
        "shortcut" (when-let [h (and (number? value)
                                     (get (:shortcut-handlers @sess) (long value)))]
                   (swap! (:!state @sess) (fn [s] (or (h s) s))))
        "aux"    (when-let [h (and (number? value) (:aux-handler @sess))]
                   (swap! (:!state @sess) (fn [s] (or (h s (long value)) s))))
        "fullscreen" (window-report! sess :fullscreen-handler :fullscreen false (boolean value))
        "focus"  (window-report! sess :focus-handler :unfocused true (not value))
        "visible" (window-report! sess :visible-handler :hidden true (not value))
        "capture" (let [id (when (map? value) (get value "id"))]
                    (when (and (number? id) (:capture-fn @sess) (== id (:capture-at @sess)))
                      (end-capture! sess (or (w/combo (get value "chord")) ""))))
        "frame" (when (and (:win @sess) (map? value))
                  (note-frame! sess value))
        "window-closed" (when-let [c (some #(when (= value (get-in @% [:win :token])) %) (:windows @sess))]
                          (close-session! c))
        "filedrag" (when-let [h (:file-drag-handler @sess)]
                     (swap! (:!state @sess) (fn [s] (or (h s (boolean value)) s))))
        "filedrop" (when (map? value)
                     (let [[d done] (apply-drop (:drop @sess) value (:max-drop-bytes @sess))]
                       (swap! sess assoc :drop d)
                       (when-let [h (and done (:file-drop-handler @sess))]
                         (swap! (:!state @sess)
                                (fn [s] (or (h s (:files done) (:x done) (:y done)) s))))))
        nil)

      :else
      (when-let [node (get (:index @sess) id)]
        (when-let [echo (echo-props ev)]
          (swap! sess update-in [:echoes id] merge (echo value)))
        (if (= ev "visible-range")
          (let [[start end] (row-window value)
                w (table-rows node (state sess) start end)]
            (swap! sess assoc-in [:ranges id] [start end])
            (when w
              (swap! sess hold-rows id w false)
              (send-ops! sess [(rows-op id start false w)])))
          (do
            (when (and (= ev "toggle") (map? value))
              (row-toggle! sess node id value))
            (when-let [h (and (or (not= ev "grid-size")
                                   (and (map? value)
                                        (every? #(let [n (get value %)] (and (number? n) (pos? n)))
                                                ["cols" "rows"])))
                               (or (not= ev "term-focus") (boolean? value))
                               (get (:handlers node) ev))]
              (let [value (cond
                            (and (= ev "pick") (map? value))
                            (assoc value "target" (:key (get (:index @sess) (get value "target"))))

                            (#{"context" "pop-menu"} ev)
                            (with-app-key sess id ev (context-pick msg))

                            (= ev "large-paste")
                            (let [[p text] (apply-paste (:paste @sess) id value (:max-drop-bytes @sess))]
                              (swap! sess assoc :paste p)
                              text)

                            :else
                            (with-app-key sess id ev value))
                    result (atom nil)]
                (when-not (and (= ev "large-paste") (nil? value))
                  (swap! (:!state @sess)
                         (fn [s] (let [s' (or (if (bare-events ev) (h s) (h s value)) s)]
                                   (reset! result s')
                                   (if (or (instance? PassTab s') (instance? Insert s')) (:state s') s'))))
                  (let [r @result]
                    (cond
                      (and (= ev "tab") (instance? PassTab r))
                      (send-ops! sess [{"op" "cmd" "id" id "cmd" "tabout"
                                        "value" (if (get value "shift") "-1" "1")}])

                      (and (= ev "large-paste") (instance? Insert r) (seq (:text r)))
                      (send-ops! sess [{"op" "cmd" "id" id "cmd" "insert" "value" (:text r)}]))))))))))))

(defn open!
  "Binds a session to a channel and mounts it. Sends a resume instead when
  client-seq matches the session's seq."
  ([sess ch client-seq] (open! sess ch client-seq nil))
  ([sess ch client-seq caps]
   (let [[bound? replaced]
         (locking sess
           (if (:expired @sess)
             [false nil]
             (let [{:keys [channel expiry]} @sess]
               (some-> ^Future expiry (.cancel false))
               (swap! sess assoc :channel ch :caps caps :closed false :expiry nil)
               [true channel])))]
     (when bound?
       (when (and replaced (not= replaced ch))
         (hk/close replaced))
       (post! sess "drop reset" (fn [] (swap! sess assoc :drop nil)))
       (post! sess "mount"
              (fn []
                (let [{:keys [tree stale seq]} @sess]
                  (if (and tree client-seq (= client-seq seq))
                    (do (send-json! sess {"t" "resume" "seq" seq})
                        (flush-cookies! sess) ; set while the client was away
                        (when (get-in @sess [:win :frame-ask])
                          (swap! sess assoc-in [:win :frame-ask] false)
                          (send-ops! sess [{"op" "frame" "frame" (get-in @sess [:win :frame])}]))
                        (when stale (render! sess)))
                    (let [{:keys [cmd-ops]} (when (or stale (nil? tree)) (rebuild! sess))]
                      (send-mount! sess)
                      (send-ops! sess cmd-ops)
                      (swap! sess assoc :rows-cache {})
                      (refresh-rows! sess))))))
       true))))

(defonce ^:private pending-windows (atom {}))

(defn- expire!
  [sess disconnect]
  (when (locking sess
          (when (and (= disconnect (:disconnects @sess 0))
                     (nil? (:channel @sess))
                     (not (:expired @sess)))
            (swap! sess assoc :expired true :closed true)
            true))
    (log (format "session %d closed" (:sid @sess)))
    (swap! registry dissoc (:token @sess))
    (remove-watch (:!state @sess) ::render)
    (when (var? (:view @sess))
      (remove-watch (:view @sess)
                    (keyword "caution.session" (str "reload-" (:sid @sess)))))
    (when-let [{:keys [token opener on-close]} (:win @sess)]
      (swap! pending-windows dissoc token)
      (swap! opener update :windows (fn [ws] (vec (remove #{sess} ws))))
      (remove-watch (:!state @opener) (keyword "caution.session" (str "window-" (:sid @sess))))
      (when on-close
        (post! opener "window close" (fn [] (swap! (:!state @opener) (fn [s] (or (on-close s) s)))))))
    (run! close-session! (:windows @sess))
    (when-let [on-close (:on-close @sess)]
      (try (on-close sess) (catch Throwable t (log "on-close threw:" (.getMessage t)))))))

(defn close! [sess ch]
  (locking sess
    (when (and ch (= ch (:channel @sess)))
      (let [disconnect (inc (:disconnects @sess 0))
            grace (long (:grace-ms @sess))]
        (swap! sess assoc :channel nil :closed true :disconnects disconnect
               :expiry (.schedule timer ^Runnable (fn [] (expire! sess disconnect))
                                  grace TimeUnit/MILLISECONDS))
        (post! sess "drop reset" (fn [] (swap! sess assoc :drop nil)))
        (log (format "session %d disconnected - resumable for %dms" (:sid @sess) grace))))))

(defn close-session!
  "Ends the session now. The client reconnects into a new session."
  [sess]
  (when (and (:win @sess) (:channel @sess))
    (send-ops! sess [{"op" "window" "value" "quit"}]))
  (let [ch (locking sess
             (let [{:keys [channel expiry]} @sess]
               (some-> ^Future expiry (.cancel false))
               (swap! sess assoc :channel nil :closed true :expiry nil)
               channel))]
    (expire! sess (:disconnects @sess 0))
    ;; after expire! drops it from the registry, so the client's reconnect
    ;; finds nothing to resume
    (some-> ch hk/close)
    nil))

(defn- only-commands-taken?
  [old new]
  (and (map? old)
       (contains? old :caution.core/cmds)
       (= new (dissoc old :caution.core/cmds))))

(defn- new-token [instance]
  (cond->> (str (java.util.UUID/randomUUID))
    (seq instance) (str instance ".")))

(defn new-session
  [{:keys [view init identity request vw vh on-mount on-close resume-grace-ms
           instance max-drop-bytes bundle-version extra]}]
  (let [!state (atom (if (fn? init) (init) (or init {})))
        sess (atom (merge
                    {:sid      (swap! sid-counter inc)
                    :token    (new-token instance)
                    :max-drop-bytes (if (and max-drop-bytes (not (zero? max-drop-bytes)))
                                      (long max-drop-bytes)
                                      (* 32 1024 1024))
                    :view     view
                    :!state   !state
                    :identity identity
                    :request  request
                    :bundle-version bundle-version
                    :vw       (or vw 0)
                    :vh       (or vh 0)
                    :on-close on-close
                    :grace-ms (or resume-grace-ms 60000)
                    :tree     nil
                    :index    {}
                    :ranges   {}
                    :rows-cache {}
                    :next-id  1
                    :seq      0
                    :dirty    (atom false)
                    :tasks    (ConcurrentLinkedQueue.)
                    :waiting  (AtomicInteger.)}
                    extra))]
    (add-watch !state ::render (fn [_ _ old new]
                                 (when-not (or (= old new) (only-commands-taken? old new))
                                   (schedule-render! sess))))
    ;; Hot reload: when the view is a var (serve {:view #'view ...}), watch it -
    ;; re-defing the view at the REPL re-renders this session immediately.
    (when (var? view)
      (add-watch view (keyword "caution.session" (str "reload-" (:sid @sess)))
                 (fn [_ _ old new]
                   (when-not (identical? old new) (schedule-render! sess)))))
    (swap! registry assoc (:token @sess) sess)
    (when on-mount
      (try (on-mount sess)
           (catch Throwable t (log "on-mount threw:" (.getMessage t)))))
    sess))

(defn lookup [token] (get @registry token))

(def ^:private stream-events
  #{"input" "height" "col-resize" "split-resize" "visible-range" "drag" "rdrag"
    "wheel" "resize" "filedrag" "bounds" "frame"})

(def ^:private pointer-kinds #{"motion" "drag" "wheel"})

(defn- event-bucket
  [ev value]
  (if (= "term-mouse" ev)
    (when (and (map? value) (pointer-kinds (get value "kind"))) :pointer)
    (when (stream-events ev) :events)))

(defn- allow-event?
  "Takes a token from the bucket, which holds 240 and refills at 120 per
  second. Returns false when it is empty."
  [sess bucket]
  (let [now (System/nanoTime)
        {:keys [tokens last]} (get-in @sess [:buckets bucket])
        tokens (if last
                 (min 240.0 (+ tokens (* (/ (- now last) 1e9) 120.0)))
                 240.0)
        ok? (>= tokens 1.0)]
    (swap! sess assoc-in [:buckets bucket] {:tokens (if ok? (dec tokens) tokens) :last now})
    ok?))

(def ^:private max-queued-event-bytes (* 2 1024 1024))

(def ^:private queued-event-overhead 512)

(defn- read-frame
  [raw]
  (let [msg (try (json/read-str raw) (catch Exception _ nil))]
    (when (and (map? msg)
               (or (not= "ev" (get msg "t"))
                   (and (string? (get msg "ev"))
                        (or (nil? (get msg "id")) (integer? (get msg "id"))))))
      msg)))

(defn- queue-event!
  [sess ch msg cost]
  (swap! sess update :queued-event-bytes (fnil + 0) cost)
  (post! sess (str "event " (get msg "ev"))
         (fn []
           (swap! sess update :queued-event-bytes - cost)
           (when (= ch (:channel @sess))
             (dispatch! sess msg)))))

(defn receive! [sess ch raw]
  (when (= ch (:channel @sess))
    (if-let [msg (read-frame raw)]
      (when (= "ev" (get msg "t"))
        (let [ev (get msg "ev")
              bucket (event-bucket ev (get msg "value"))
              cost (+ queued-event-overhead (count raw))]
          (cond
            (#{"filedrop" "large-paste"} ev)
            (let [n (count raw)
                  limit (+ (quot (* 4 (:max-drop-bytes @sess 0)) 3) (* 1024 1024))]
              (when (<= (+ n (:drop-queued @sess 0)) limit)
                (swap! sess update :drop-queued (fnil + 0) n)
                (post! sess (str "event " ev)
                       (fn []
                         (swap! sess update :drop-queued - n)
                         (when (= ch (:channel @sess))
                           (dispatch! sess msg))))))

            (and bucket (not (allow-event? sess bucket)))
            (log (format "session %d event flood - dropping %s" (:sid @sess) ev))

            (> (+ cost (:queued-event-bytes @sess 0)) max-queued-event-bytes)
            (hang-up! sess ch "events arrive faster than the session handles them")

            :else
            (queue-event! sess ch msg cost))))
      (hang-up! sess ch "the client sent a frame that is not a protocol message"))))

(defn resumable?
  "True when sess is live and belongs to identity."
  [sess identity]
  (and sess (not (:expired @sess)) (= (:identity @sess) identity)))

(defn- mounted? [sess] (some? (:tree @sess)))

(defn- client-has?
  [sess cap what]
  (or (contains? (:caps @sess) cap)
      (do (when-not (contains? (:noted @sess) cap)
            (swap! sess update :noted (fnil conj #{}) cap)
            (log (format "session %d: this client lacks the %s capability, so %s does nothing there"
                         (:sid @sess) cap what)))
          false)))

(defn- scale [f lo hi]
  (if (and (number? f) (not (Double/isNaN (double f))))
    (min (max (double f) lo) hi)
    1.0))

(defn zoom
  "The zoom the client draws the UI at, 1 by default."
  [sess] (double (:zoom @sess 1.0)))

(defn set-zoom!
  "Scales the whole UI on the client, clamped to 0.25..4."
  [sess f]
  (let [f (scale f 0.25 4.0)]
    (when (not= f (zoom sess))
      (swap! sess assoc :zoom f)
      (when (and (mounted? sess) (client-has? sess "zoom" "set-zoom!"))
        (push-ops! sess [{"op" "zoom" "zoom" f}]))))
  nil)

(defn text-scale
  "The text scale as [ui mono]. Mono text is scaled by both."
  [sess]
  (let [[ui mono] (:text-scale @sess)]
    [(double (or ui 1.0)) (double (or mono 1.0))]))

(defn set-text-scale!
  "Scales UI text by ui and mono text by ui * mono, each clamped to 0.25..4."
  [sess ui mono]
  (let [scales [(scale ui 0.25 4.0) (scale mono 0.25 4.0)]]
    (when (not= scales (text-scale sess))
      (swap! sess assoc :text-scale scales)
      (when (and (mounted? sess) (client-has? sess "textscale" "set-text-scale!"))
        (push-ops! sess [{"op" "text-scale" "scale" scales}]))))
  nil)

(defn- end-capture!
  [sess chord]
  (let [[old] (swap-vals! sess dissoc :capture-fn)]
    (when-let [f (:capture-fn old)]
      (swap! (:!state @sess) (fn [s] (or (f s chord) s))))))

(defn capture-shortcut!
  "Captures the next key chord and calls f with it, like \"cmd+shift+k\". f is
  (fn [state chord]). chord is \"\" when the capture ends without one. Returns a
  fn that cancels the capture without calling f."
  [sess f]
  (let [id (:capture-id (swap! sess update :capture-id (fnil inc 0)))]
    (post! sess "capture"
           (fn []
             (end-capture! sess "")
             (swap! sess assoc :capture-fn f :capture-at id)
             (when (mounted? sess)
               (if (client-has? sess "capture" "capture-shortcut!")
                 (send-ops! sess [{"op" "capture" "id" id}])
                 (end-capture! sess "")))))
    (fn []
      (post! sess "capture"
             (fn []
               (when (and (= id (:capture-at @sess)) (:capture-fn @sess))
                 (swap! sess dissoc :capture-fn)
                 (when (and (mounted? sess) (contains? (:caps @sess) "capture"))
                   (send-ops! sess [{"op" "capture" "id" 0}])))))
      nil)))

(defn add-font-data!
  "Registers font bytes under a family and serves them at /fonts/<sha256>."
  [sess family & data]
  (apply add-font! sess family (map #(str "/fonts/" (fonts/font-key %)) data)))

(defn- add-faces!
  [sess family srcs]
  (when (and (:caps @sess) (some #(str/includes? % "#") srcs))
    (client-has? sess "fontfaces" "a font collection"))
  (apply add-font! sess family srcs))

(defn add-font-file!
  "Registers font files from disk under a family. A collection adds its faces
  named family, or all its faces when none match."
  [sess family & paths]
  (add-faces! sess family (into [] (mapcat #(fonts/file-faces % family true)) paths)))

(defn add-installed-font!
  "Registers a font family installed on this Mac, by name. Throws when it is
  not installed."
  [sess family]
  (let [paths (fonts/installed-paths family)
        srcs (some (fn [or-all] (not-empty (into [] (mapcat #(fonts/file-faces % family or-all)) paths)))
                   [false true])]
    (when-not srcs
      (throw (ex-info (format "caution: no installed font family %s" (pr-str family)) {:family family})))
    (add-faces! sess family srcs)))

(defrecord Window [session])

(defn- token-instance [token]
  (let [i (some-> token (str/index-of "."))]
    (when (and i (pos? i)) (subs token 0 i))))

(defn open-window!
  "Opens another client window with its own session. opts are :view, :init,
  :on-mount, :title and the frame :x :y :w :h. The window also re-renders when
  the opener's state changes. Throws when the client cannot open windows or is
  disconnected. Returns a Window."
  [sess {:keys [title x y w h view init on-mount]}]
  (let [m @sess]
    (when-not (contains? (:caps m) "windows")
      (throw (ex-info "caution: the client cannot open windows" {:reason :no-windows})))
    (when (or (:expired m) (nil? (:channel m)))
      (throw (ex-info "caution: the session is disconnected" {:reason :disconnected})))
    (when-not view
      (throw (ex-info "caution: a window needs a :view" {:reason :no-view})))
    (let [instance (token-instance (:token m))
          frame (mapv #(long (or % 0)) [x y w h])
          token (new-token instance)
          child (new-session {:view view :init init :identity (:identity m) :request (:request m)
                              :vw (:vw m) :vh (:vh m) :on-mount on-mount :resume-grace-ms (:grace-ms m)
                              :instance instance :max-drop-bytes (:max-drop-bytes m)
                              :bundle-version (:bundle-version m)
                              :extra (cond-> (assoc (select-keys m [:theme :metrics :motion :zoom :text-scale
                                                                    :font-roles :fonts])
                                                    :win {:token token :opener sess :frame frame})
                                       (seq title) (assoc :title title))})]
      (add-watch (:!state m) (keyword "caution.session" (str "window-" (:sid @child)))
                 (fn [_ _ old new]
                   (when-not (or (= old new) (only-commands-taken? old new))
                     (schedule-render! child))))
      (swap! sess update :windows (fnil conj []) child)
      (swap! pending-windows assoc token child)
      (push-ops! sess [(cond-> {"op" "open-window" "token" token "frame" frame}
                         (seq title) (assoc "title" title))])
      (.schedule timer ^Runnable (fn [] (expire! child 0)) (long (:grace-ms m)) TimeUnit/MILLISECONDS)
      (->Window child))))

(defn claim-window
  "The window session waiting for token, or nil. Ends the window when identity
  does not match."
  [token identity]
  (let [[old] (swap-vals! pending-windows dissoc token)]
    (when-let [c (get old token)]
      (if (= identity (:identity @c))
        c
        (do (log (format "session %d window denied - identity mismatch"
                         (:sid @(get-in @c [:win :opener]))))
            (close-session! c)
            nil)))))

(defn window-session [w] (:session w))

(defn close-window!
  "Closes the window and ends its session."
  [w] (close-session! (:session w)))

(defn on-window-close!
  "Sets f to run on the opener's state when the window closes. f is
  (fn [state])."
  [w f]
  (swap! (:session w) assoc-in [:win :on-close] f)
  nil)

(defn on-window-frame!
  "Sets f to run on the opener's state when the window moves or resizes. f is
  (fn [state x y w h])."
  [w f]
  (swap! (:session w) assoc-in [:win :on-frame] f)
  nil)

(defn window-frame
  "The window's last known frame as [x y w h]."
  [w] (get-in @(:session w) [:win :frame]))

(defn set-window-frame!
  "Moves and resizes the window."
  [w x y width height]
  (let [c (:session w)
        frame (mapv long [x y width height])]
    (swap! c assoc-in [:win :frame] frame)
    (if (and (:channel @c) (mounted? c))
      (push-ops! c [{"op" "frame" "frame" frame}])
      (swap! c assoc-in [:win :frame-ask] true)))
  nil)

(defn- note-frame!
  [sess v]
  (let [f (mapv #(long (num-or-0 (get v %))) ["x" "y" "w" "h"])
        {:keys [frame opener on-frame]} (:win @sess)]
    (when (not= f frame)
      (swap! sess assoc-in [:win :frame] f)
      (when on-frame
        (post! opener "window frame"
               (fn [] (swap! (:!state @opener) (fn [s] (or (apply on-frame s f) s)))))))))
