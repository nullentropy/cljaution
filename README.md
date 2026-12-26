# cljaution

The Clojure server SDK for caution. A view is a pure function from session
state to a hiccup tree; the server diffs trees and sends patches to the
caution terminal (browser or native).

## Install

    io.github.nullentropy/caution {:mvn/version "0.1.0"}

## Example

```clojure
(require '[caution.core :as c])

(defn view [state _]
  [:vstack {:gap 8}
   [:label {:text (str "count " (:n state))}]
   [:button {:label "+" :on-click (fn [s] (update s :n inc))}]])

(c/serve {:init {:n 0} :view #'view})
```

Open http://localhost:8787.

## Video

A `:video` node plays while `:playing` is true. Change `:src` to load another file, and call `(c/seek state :clip 30)` to jump to a time.

```clojure
[:video {:key :clip :src "/clip.mp4" :playing (:playing state)
         :on-ended (fn [s] (assoc s :playing false))}]
```

## Windows

`open-window!` opens another window with its own state and view. It re-renders when the opener's state changes, so its view can read it.

```clojure
(c/open-window! session {:title "Inspector" :w 480 :h 360
                         :init {}
                         :view (fn [state s] [:label {:text "hello"}])})
```

    clj -M:demo     # the demo app on :8788
    clj -M:test     # tests

## Terminal assets

`resources/caution/app.js` and `resources/caution/term.wasm.gz` are copies
of the terminal built in the caution repo, and
`resources/caution/THIRD_PARTY_NOTICES.txt` holds the licenses of what
`term.wasm.gz` contains. After rebundling there, refresh all three:

    cp ../caution/embedded/app.js ../caution/embedded/term.wasm.gz resources/caution/
    (cd ../caution && go run ./cmd/notices -wasm -o ../cljaution/resources/caution/THIRD_PARTY_NOTICES.txt)

Ship `THIRD_PARTY_NOTICES.txt` with any app that serves the terminal.

During development the server prefers `../caution/dist/app.js` when it
exists (override with `:app-js`).
