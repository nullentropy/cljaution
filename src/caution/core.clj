(ns caution.core
  (:require [caution.fonts :as fonts]
            [caution.server :as server]
            [caution.session :as session]
            [caution.wire :as wire]
            [clojure.string :as str]))

(def serve
  "Runs a caution app. Returns a zero-arg fn that stops the server.

  Options:
    :port             listen port, default 8787
    :init             initial state, a value or a zero-arg fn
    :view             (fn [state session] hiccup), required
    :app-js           path to the terminal bundle, default ../caution/dist/app.js
    :authorize        (fn [req] identity), throws to refuse a connection
    :resume-grace-ms  how long a disconnected session waits, default 60000
    :instance         name of this process, put in every session token
    :max-drop-bytes   largest total file drop, default 32MB
    :allowed-origins  allowed Origins, default same origin only
    :on-mount         (fn [session]) run after a session starts
    :on-close         (fn [session]) run after a session ends
    :routes           {\"/path\" ring-handler}, a \"/\" route replaces the host page
    :static           {\"/prefix/\" \"directory\"}"
  server/serve)

(def host-page
  "Ring handler for the terminal's host page. Use it from a custom \"/\" route."
  server/host-page-handler)

(def resume-instance
  "The :instance of a reconnecting client's session from a ring request, or
  nil."
  server/resume-instance)

(def state
  "The current app state."
  session/state)

(def swap-state!
  "Applies f to the session state on the session's thread and re-renders. The
  new state shows up in the next render or handler."
  session/swap-state!)

(def rerender-all!
  "Re-renders every live session and keeps its state. Views passed as vars
  re-render on re-def by themselves."
  session/rerender-all!)

(def identity-of
  "What :authorize returned for this session."
  session/identity-of)

(def request
  "The HTTP request that opened the session."
  session/request)

(def viewport
  "The client window size as [w h] in logical px."
  session/viewport)

(def alive?
  "False once the session has expired."
  session/alive?)

(def closed?
  "True while no client is attached."
  session/closed?)

(def close-session!
  "Ends the session now. The client reconnects into a new session."
  session/close-session!)

(def set-cookie!
  "Stores a cookie on the client that is sent on every later connection. A
  negative :max-age deletes it.
  (set-cookie! s {:name \"login\" :value token :max-age 2592000})"
  session/set-cookie!)

(defn cookie
  "The value of cookie name on a ring request, or nil."
  [req name]
  (some (fn [pair]
          (let [[k v] (str/split (str/trim pair) #"=" 2)]
            (when (= k name) v)))
        (some-> (get-in req [:headers "cookie"]) (str/split #";"))))

(def set-theme!
  "Sets the color tokens, a map of token name to color string."
  session/set-theme!)

(def set-metrics!
  "Sets the metric tokens, a map of token name to a number in logical px."
  session/set-metrics!)

(def compact-metrics
  "Compact metrics for set-metrics!."
  {"radius.control" 4 "radius.popover" 6 "radius.panel" 8
   "control.height" 26 "control.padX" 10 "row.height" 22
   "table.headerHeight" 26 "table.cellPadX" 8 "checkbox.size" 15
   "slider.thumb" 7 "slider.track" 3 "dialog.titleHeight" 38
   "space.pad" 7 "space.gap" 7})

(def comfortable-metrics
  "Roomy metrics for set-metrics!."
  {"radius.control" 8 "radius.popover" 10 "radius.panel" 14
   "control.height" 38 "control.padX" 20 "row.height" 34
   "table.headerHeight" 38 "table.cellPadX" 16 "checkbox.size" 20
   "slider.thumb" 10 "slider.track" 5 "dialog.titleHeight" 56
   "space.pad" 13 "space.gap" 13})

(def set-motion!
  "Sets decorative motion to :system, :full or :reduced. :system is the
  default. A :no-fade prop turns off the insert fade for a subtree."
  session/set-motion!)

(def set-title!
  "Sets the window title."
  session/set-title!)

(def set-aux!
  "Sets the handler for mouse buttons 4 and 5, (fn [state button])."
  session/set-aux!)

(def set-fullscreen!
  "Sets the handler for entering and leaving system fullscreen,
  (fn [state on?])."
  session/set-fullscreen!)

(def fullscreen?
  "True when the window was last reported in system fullscreen."
  session/fullscreen?)

(def set-focus!
  "Sets the handler for the window gaining and losing focus,
  (fn [state focused?])."
  session/set-focus!)

(def focused?
  "The last reported window focus. True until the client says otherwise."
  session/focused?)

(def set-visible!
  "Sets the handler for the native window being shown or hidden,
  (fn [state visible?])."
  session/set-visible!)

(def visible?
  "The last reported window visibility. True until the client says otherwise."
  session/visible?)

(def set-file-drop!
  "Sets the handler for files dropped on the window, (fn [state files x y]).
  Each file is {:name :type :data} with :data a byte array. Runs once per drop
  after every byte has arrived."
  session/set-file-drop!)

(def set-file-drag!
  "Sets the handler for a file drag entering and leaving the window,
  (fn [state over?])."
  session/set-file-drag!)

(def save-file!
  "Sends a file for the client to save. The browser downloads it and the native
  terminal writes it to Downloads."
  session/save-file!)

(def write-clipboard!
  "Puts text on the client's clipboard."
  session/write-clipboard!)

(def preload!
  "Loads images into the client's cache before first use."
  session/preload!)

(def preload-sounds!
  "Decodes WAV sources on the client before their first play!."
  session/preload-sounds!)

(def set-sounds!
  "Sets the gesture sounds, a map of token to WAV source like
  {\"press\" \"/click.wav\"}."
  session/set-sounds!)

(def play!
  "Plays a WAV once on the client, by URL or data: URI."
  session/play!)

(def loop!
  "Plays a WAV on repeat until stop!."
  session/loop!)

(def stop!
  "Stops every playing instance of a source."
  session/stop!)

(def stop-all!
  "Stops every sound."
  session/stop-all!)

(def add-font!
  "Registers font files under a family, by URL or data: URI.
  (add-font! s \"Inter\" \"/fonts/Inter.ttf\")"
  session/add-font!)

(def add-font-data!
  "Registers font bytes under a family and serves them at /fonts/<sha256>."
  session/add-font-data!)

(def add-font-file!
  "Registers font files from disk under a family."
  session/add-font-file!)

(def add-installed-font!
  "Registers a font family installed on this Mac, by name."
  session/add-installed-font!)

(def installed-fonts
  "The installed font families as {:family :mono}, sorted by name. Empty off
  macOS."
  fonts/installed-fonts)

(def set-fonts!
  "Sets the UI family, the mono family and the fallback families tried in
  order.
  (set-fonts! s \"Inter\" \"JetBrains Mono\" \"Noto Sans\")"
  session/set-fonts!)

(def set-zoom!
  "Scales the whole UI on the client, clamped to 0.25..4."
  session/set-zoom!)

(def zoom
  "The zoom set with set-zoom!, 1 by default."
  session/zoom)

(def set-text-scale!
  "Scales UI text by ui and mono text by ui * mono.
  (set-text-scale! s 1.2 1)"
  session/set-text-scale!)

(def text-scale
  "The text scale as [ui mono], [1.0 1.0] by default."
  session/text-scale)

(def set-shortcuts! session/set-shortcuts!)

(def capture-shortcut!
  "Captures the next key chord and calls (fn [state chord]) with it. Returns a
  fn that cancels the capture."
  session/capture-shortcut!)

(def open-window!
  "Opens another client window with its own session. Returns a Window.
  (open-window! s {:title \"Inspector\" :w 480 :h 360 :view (fn [state s] ...)})"
  session/open-window!)

(def window-session
  "The session a Window renders in."
  session/window-session)

(def close-window!
  "Closes a Window and ends its session."
  session/close-window!)

(def on-window-close!
  "Sets (fn [state]) to run on the opener's state when the window closes."
  session/on-window-close!)

(def window-frame
  "The last known frame of a Window as [x y w h]."
  session/window-frame)

(def set-window-frame!
  "Moves and resizes a Window to x y width height."
  session/set-window-frame!)

(def on-window-frame!
  "Sets (fn [state x y w h]) to run on the opener's state when the window moves
  or resizes."
  session/on-window-frame!)

(defn- queue-cmd
  ([state k cmd]
   (update state ::cmds (fnil conj []) {:k k :cmd cmd}))
  ([state k cmd value]
   (update state ::cmds (fnil conj []) {:k k :cmd cmd :value value})))

(defn focus
  "Asks the client to focus the node keyed k, by its :key or its \"name\" in a ui
  document. The command goes out with the next render."
  [state k]
  (queue-cmd state k "focus"))

(defn reveal
  "Scrolls the node keyed k into view without focusing it."
  [state k]
  (queue-cmd state k "reveal"))

(defn pass-tab
  "Return this from an :on-tab handler to let focus move on as Tab would."
  [state]
  (session/->PassTab state))

(defn insert-text
  "Return this from an :on-large-paste handler to type text at the field's
  caret instead."
  [state text]
  (session/->Insert state text))

(defn clear-value
  "Clears the text field keyed k, even while the user is editing it."
  [state k]
  (queue-cmd state k "clear"))

(defn override-value
  "Makes the client take this render's value for the node keyed k, even while
  the user is editing."
  [state k]
  (queue-cmd state k "value"))

(defn seek
  "Jumps the :video node keyed k to seconds."
  [state k seconds]
  (when-not (and (number? seconds) (Double/isFinite (double seconds)))
    (throw (ex-info "caution: a video seeks to a finite number of seconds" {:key k :seconds seconds})))
  (queue-cmd state k "seek" (.toPlainString (.stripTrailingZeros (BigDecimal/valueOf (double seconds))))))

(defn set-clock
  [state k seconds]
  (when-not (and (number? seconds) (Double/isFinite (double seconds)))
    (throw (ex-info "caution: a shader clock is set to a finite number of seconds"
                    {:key k :seconds seconds})))
  (queue-cmd state k "clock" (str (double seconds))))

(defn ask-clock
  [state k]
  (queue-cmd state k "clock"))

(def set-menu!
  "Replaces the menu bar. A menu is {:title :items}. An item is
  {:title :shortcut :on-pick (fn [state])}, {:sep true} or a submenu
  {:title :items}. Set it in :on-mount to send it with the first mount."
  session/set-menu!)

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
  "The visible rows from start to end of a tree, for a :tree node's :rows fn.
  items are {:key :cells :kids} and expanded is a set of open keys."
  [items expanded start end]
  (persistent! (walk-rows items expanded 0 (long-array 1) start end (transient []))))

(defn tree-row-count
  "The number of rows the tree shows with this expanded set, for :row-count."
  [items expanded]
  (let [at (long-array 1)]
    (walk-rows items expanded 0 at Long/MAX_VALUE Long/MAX_VALUE nil)
    (aget at 0)))

(defn toggle-member
  "Adds k to set s, or removes it when present."
  [s k]
  (let [s (or s #{})]
    (if (contains? s k) (disj s k) (conj s k))))

(def normalize
  "Turns hiccup into an internal node."
  wire/normalize)

(def ->wire
  "Turns an internal node into the JSON the client reads."
  wire/->wire)
