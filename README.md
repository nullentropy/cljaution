# cljaution

The Clojure server SDK for caution. A view is a pure function from session
state to a hiccup tree; the server diffs trees and sends patches to the
caution terminal (browser or native).

    clj -M:demo     # the demo app on :8787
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
