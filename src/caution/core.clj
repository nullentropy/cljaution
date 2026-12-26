(ns caution.core
  (:require [caution.server :as server]
            [caution.session :as session]
            [caution.wire :as wire]
            [clojure.string :as str]))

(def serve
  "Run a caution app. Returns a zero-arg fn that stops the server.

  Options:
    :port    listen port (default 8787)
    :init    initial per-session state - a value or a zero-arg fn
    :view    (fn [state session] hiccup) - required
    :app-js  path to the prebuilt terminal bundle
             (default \"../caution/dist/app.js\", a sibling caution
              checkout's `go run ./cmd/bundle` output; falls back to the
              caution/app.js on the classpath)
    :authorize (fn [req] identity) - runs on every connection including
             resumes; throw to reject. A refused client shows \"access
             denied\" and stops reconnecting. A resume only re-adopts a
             session whose identity matches.
    :resume-grace-ms how long a disconnected session waits for its client
             (default 60000)
    :instance names this process in every session token, so a load
             balancer can send a resume back to it (see resume-instance)
    :max-drop-bytes the most a file drop may carry in total (default 32MB)
    :allowed-origins  vector of allowed Origins (default: same-origin only,
             \"*\" for dev)
    :on-mount (fn [session]) - after a session is created (start tickers here)
    :on-close (fn [session]) - after it expires for good
    :routes  {\"/path\" ring-handler}. A \"/\" route replaces the host
             page, to gate the page load; hand off to host-page
    :static  {\"/prefix/\" \"directory\"}"
  server/serve)

(def state        "Current app state." session/state)
(def swap-state!  "Queue f onto session state; it applies on the session's thread,
  then re-renders and patches the client. Read the result in the next render or
  handler, not right after the call."
  session/swap-state!)
(def set-theme!   "Push design tokens: a map of token name -> color string."
  session/set-theme!)
(def set-metrics! "Push metric tokens: a map of token name -> logical-px number
  (\"radius.control\", \"border.width\", ...) - the geometry half of theming."
  session/set-metrics!)

(def compact-metrics
  "The dense look"
  {"radius.control" 4 "radius.popover" 6 "radius.panel" 8
   "control.height" 26 "control.padX" 10 "row.height" 22
   "table.headerHeight" 26 "table.cellPadX" 8 "checkbox.size" 15
   "slider.thumb" 7 "slider.track" 3 "dialog.titleHeight" 38
   "space.pad" 7 "space.gap" 7})

(def comfortable-metrics
  "The airy look"
  {"radius.control" 8 "radius.popover" 10 "radius.panel" 14
   "control.height" 38 "control.padX" 20 "row.height" 34
   "table.headerHeight" 38 "table.cellPadX" 16 "checkbox.size" 20
   "slider.thumb" 10 "slider.track" 5 "dialog.titleHeight" 56
   "space.pad" 13 "space.gap" 13})
(def set-title!   "Name the window (browser tab title / native titlebar)."
  session/set-title!)
(def set-motion!  "Decorative motion: :system (the OS preference, default),
  :full or :reduced. A :no-fade prop drops the insert fade for a subtree."
  session/set-motion!)
(def set-cookie!  "Store a cookie on the client, sent on every later connection:
  {:name \"login\" :value token :max-age 2592000}. A negative :max-age deletes.
  Read it back with (cookie (request s) \"login\")."
  session/set-cookie!)
(def close-session! "End the session now. The client reconnects into a fresh
  session and mount." session/close-session!)
(def host-page    "Ring handler for the terminal's host page, for a custom \"/\" route."
  server/host-page-handler)
(def set-shortcuts! session/set-shortcuts!)
(def set-aux!     "Handle mouse buttons 4 (back) and 5 (forward): (fn [state button])."
  session/set-aux!)
(def set-fullscreen! "Handle entering/leaving system fullscreen: (fn [state on?])."
  session/set-fullscreen!)
(def set-focus!   "Handle the window gaining/losing focus: (fn [state focused?])."
  session/set-focus!)
(def focused?     "Last known window focus, true until the client says otherwise."
  session/focused?)
(def fullscreen?  "Whether the window is in system fullscreen, as last reported."
  session/fullscreen?)
(def add-font!    "Register font files under a family: (add-font! s \"Inter\" \"/fonts/Inter.ttf\")."
  session/add-font!)
(def set-fonts!   "Pick the UI and mono families and the fallbacks tried in order:
  (set-fonts! s \"Inter\" \"JetBrains Mono\" \"Noto Sans\")."
  session/set-fonts!)
(def set-visible! "Handle the native window becoming visible or hidden: (fn [state visible?])."
  session/set-visible!)
(def visible?     "Last known window visibility, true until the client says otherwise."
  session/visible?)
(def set-file-drop! "Handle files dropped onto the window: (fn [state files x y]),
  files being {:name :type :data} with :data a byte array. Runs once per drop,
  after every byte has arrived. A drop over :max-drop-bytes is skipped by the
  client, and one cut off by a disconnect delivers nothing."
  session/set-file-drop!)
(def set-file-drag! "Handle a file drag entering and leaving the window: (fn [state over?])."
  session/set-file-drag!)
(def save-file!   "Hand the client a file to save: (save-file! s \"report.csv\" bytes).
  The browser downloads it and the native terminal writes it to Downloads."
  session/save-file!)
(def write-clipboard! "Put text on the client's clipboard." session/write-clipboard!)
(def resume-instance "The :instance a reconnecting client's session belongs to,
  from a ring request, or nil. Route on it to keep resumes sticky."
  server/resume-instance)
(def preload!     "Warm client resource caches (images) ahead of first use."
  session/preload!)
(def preload-sounds! "Decode WAV sources on the client ahead of their first play!."
  session/preload-sounds!)
(def set-sounds!  "Set the gesture sound table: {\"press\" \"/click.wav\" ...}."
  session/set-sounds!)
(def play!        "Play a WAV once on the client (URL or data: URI)."
  session/play!)
(def loop!        "Play a WAV on repeat until stop!." session/loop!)
(def stop!        "Stop every playing instance of a source." session/stop!)
(def stop-all!    "Stop every sound." session/stop-all!)
(def set-menu!    "Replace the menu bar: a vector of {:title _ :items [...]},
  where an item is {:title _ :key \"n\" :on-pick (fn [state])}, {:sep true},
  or a submenu {:title _ :items [...]}. Realized natively (NSMenu) by the
  native terminal; picks run like any other handler. Rides mounts - set it
  in :on-mount and it arrives with the first paint."
  session/set-menu!)
(defn cookie
  "The value of cookie name on a ring request, or nil"
  [req name]
  (some (fn [pair]
          (let [[k v] (str/split (str/trim pair) #"=" 2)]
            (when (= k name) v)))
        (some-> (get-in req [:headers "cookie"]) (str/split #";"))))

(def identity-of  "Whatever :authorize returned for this session." session/identity-of)
(def request      "The HTTP request that opened the session." session/request)
(def viewport     "Client window size as [w h] logical px." session/viewport)
(def alive?       "False once the session has expired - stop background loops."
  session/alive?)
(def closed?      "True while no client is attached." session/closed?)
(def rerender-all!
  "Hot reload: re-render every live session in place (state survives). Views
  passed as vars (#'view) re-render on re-def automatically; call this after
  redefining helpers."
  session/rerender-all!)

(defn- queue-cmd
  ([state k cmd]
   (update state ::cmds (fnil conj []) {:k k :cmd cmd}))
  ([state k cmd value]
   (update state ::cmds (fnil conj []) {:k k :cmd cmd :value value})))

(defn focus
  "Ask the client to focus (and reveal) the node keyed k: its :key, or its
  \"name\" in a ui document. Compose into any handler:
      (fn [s] (-> s (assoc :panel :compose) (focus :composer)))
  The commands queue in state and go out with the next render."
  [state k]
  (queue-cmd state k "focus"))

(defn reveal
  "Scroll the node keyed k into view without taking focus."
  [state k]
  (queue-cmd state k "reveal"))

(defn pass-tab
  "Return this from an :on-tab handler to let focus move on, as Tab or
  Shift+Tab would without the handler"
  [state]
  (session/->PassTab state))

(defn insert-text
  "Return this from an :on-large-paste handler to type text into the field at
  its caret, in place of the paste the field refused"
  [state text]
  (session/->Insert state text))

(defn clear-value
  "Force-clear a text field even while the user is editing it.
      (-> state (assoc :note \"\") (clear-value :composer))"
  [state k]
  (queue-cmd state k "clear"))

(defn override-value
  "Make the client take the value this render gives the node keyed k, even
  while the user is editing
      (-> state (assoc :prefix v') (override-value :prefix))"
  [state k]
  (queue-cmd state k "value"))

(defn set-clock
  [state k seconds]
  (when-not (and (number? seconds) (Double/isFinite (double seconds)))
    (throw (ex-info "caution: a shader clock is set to a finite number of seconds"
                    {:key k :seconds seconds})))
  (queue-cmd state k "clock" (str (double seconds))))

(defn ask-clock
  [state k]
  (queue-cmd state k "clock"))

;; -- trees -----------------------------------------------------------------------
;;
;; A :tree node is the table in tree mode: same columns, same virtualized
;; rows, plus per-row hierarchy meta. The app owns the items and the expanded
;; set and these pure helpers flatten the visible slice into the shape the :rows fn must return.
;;
;;   [:tree {:columns [{:key "n" :title "Name" :weight 1}]
;;           :row-count (c/tree-row-count items (:open s))
;;           :rows (fn [s start end] (c/tree-rows items (:open s) start end))
;;           :on-toggle (fn [s v] (update s :open c/toggle-member (get v "key")))
;;           :on-row-select (fn [s v] (assoc s :picked (get v "key")))}]

(defn- walk-rows
  [items expanded depth ^longs at start end out]
  (let [start (long start)
        end (long end)]
    (reduce (fn [out {:keys [key cells kids]}]
              (let [row (aget at 0)]
                (if (< end row)
                  (reduced out)
                  (let [open? (and (seq kids) (contains? expanded key))]
                    (aset at 0 (inc row))
                    (cond-> (if (<= start row)
                              (conj! out {:cells cells
                                          :meta (cond-> {:key key :d depth}
                                                  (seq kids) (assoc :k true)
                                                  open? (assoc :x true))})
                              out)
                      open? (as-> out (walk-rows kids expanded (inc depth) at start end out)))))))
            out
            items)))

(defn tree-rows
  "The [start, end] window of a tree's visible rows, for a :tree node's
  :rows fn. items are {:key _ :cells [..] :kids [..]}; expanded is a set of
  open keys."
  [items expanded start end]
  (persistent! (walk-rows items expanded 0 (long-array 1) start end (transient []))))

(defn tree-row-count
  "How many rows the tree shows with this expanded set - the :row-count prop."
  [items expanded]
  (let [at (long-array 1)]
    (walk-rows items expanded 0 at Long/MAX_VALUE Long/MAX_VALUE nil)
    (aget at 0)))

(defn toggle-member
  "Set helper for :on-toggle handlers: flip k's membership."
  [s k]
  (let [s (or s #{})]
    (if (contains? s k) (disj s k) (conj s k))))

;; -- for tests and tooling --------------------------------------------------------

(def normalize "Hiccup -> internal node (types, props, handlers, kids)." wire/normalize)
(def ->wire    "Internal node -> the JSON shape the client inflates." wire/->wire)
