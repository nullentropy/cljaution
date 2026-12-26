(ns caution.server-test
  (:require [caution.server :as server]
            [caution.session :as session]
            [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]])
  (:import [java.net ServerSocket Socket URI]
           [java.net.http HttpClient WebSocket WebSocket$Listener]
           [java.util.concurrent LinkedBlockingQueue TimeUnit]))

(def ^:private grace-ms 1000)

(def ^:private port (with-open [s (ServerSocket. 0)] (.getLocalPort s)))

(def ^:private mounts (atom 0))

(def ^:private closes (atom {}))

(defn- view [state _]
  [:panel {}
   [:label {:key :n :text (str "count " (:n state))}]
   [:button {:key :b :label "+" :on-click (fn [s] (update s :n inc))}]
   [:label {:key :filler :text (:filler state "")}]
   (into [:vstack {:key :marks}] (for [i (range (:marks state 0))] [:label {:key i :text "x"}]))])

(def ^:private files
  (io/file (System/getProperty "java.io.tmpdir") (str "cljaution-server-test-" port)))

(defn- serving [run]
  (-> (io/file files "assets" "ok.txt") (doto io/make-parents) (spit "public\n"))
  (-> (io/file files "assets-private" "secret.txt") (doto io/make-parents) (spit "private\n"))
  (let [stop (server/serve {:port port
                            :view view
                            :init (fn [] {:n 0})
                            :resume-grace-ms grace-ms
                            :on-mount (fn [_] (swap! mounts inc))
                            :on-close (fn [sess] (swap! closes update (:token @sess) (fnil inc 0)))
                            :app-js (str (io/file files "no-build" "app.js"))
                            :static {"/assets/" (str (io/file files "assets"))}})]
    (try (run)
         (finally
           (stop)
           (run! io/delete-file (reverse (file-seq files)))))))

(use-fixtures :once serving)

(defn- read-reply [^java.io.InputStream in]
  (let [head (loop [sb (StringBuilder.)]
               (let [b (.read in)]
                 (when-not (neg? b) (.append sb (char b)))
                 (if (or (neg? b) (str/ends-with? sb "\r\n\r\n"))
                   (str sb)
                   (recur sb))))
        [status & lines] (str/split-lines (str/trim head))
        headers (into {} (map (fn [l] (let [[k v] (str/split l #":\s*" 2)] [(str/lower-case k) v]))) lines)
        length (some-> (get headers "content-length") Long/parseLong)]
    {:status (Long/parseLong (second (str/split status #" ")))
     :headers headers
     :body (when length (String. (.readNBytes in length) "ISO-8859-1"))}))

(defn- request [path & headers]
  (with-open [sock (Socket. "127.0.0.1" (int port))]
    (.setSoTimeout sock 3000)
    (.write (.getOutputStream sock)
            (.getBytes (str (str/join "\r\n" (concat [(str "GET " path " HTTP/1.1")
                                                       (str "Host: 127.0.0.1:" port)]
                                                      headers))
                            "\r\n\r\n")
                       "UTF-8"))
    (read-reply (.getInputStream sock))))

(defn- connect [query]
  (let [inbox (LinkedBlockingQueue.)
        text (StringBuilder.)
        listener (reify WebSocket$Listener
                   (onOpen [_ ws] (.request ws 1))
                   (onText [_ ws data last?]
                     (.append text data)
                     (when last? (.put inbox (json/read-str (str text))) (.setLength text 0))
                     (.request ws 1)
                     nil)
                   (onClose [_ _ _ _] (.put inbox :closed) nil)
                   (onError [_ _ _] (.put inbox :closed)))]
    {:inbox inbox
     :ws (-> (HttpClient/newHttpClient) .newWebSocketBuilder
             (.buildAsync (URI. (str "ws://127.0.0.1:" port "/ws" query)) listener)
             (.get 5 TimeUnit/SECONDS))}))

(defn- next-message [{:keys [^LinkedBlockingQueue inbox]}]
  (.poll inbox 3 TimeUnit/SECONDS))

(defn- click! [{:keys [^WebSocket ws]} id]
  (.get (.sendText ws (json/write-str {"t" "ev" "id" id "ev" "click"}) true) 5 TimeUnit/SECONDS))

(defn- hang-up! [{:keys [^WebSocket ws]}]
  (.get (.sendClose ws WebSocket/NORMAL_CLOSURE "") 5 TimeUnit/SECONDS))

(defn- nodes [root] (tree-seq map? #(get % "kids") root))

(defn- button-id [mount]
  (some #(when (= "button" (get % "type")) (get % "id")) (nodes (get mount "root"))))

(defn- wait-until [done?]
  (let [deadline (+ (System/currentTimeMillis) 3000)]
    (while (and (not (done?)) (< (System/currentTimeMillis) deadline))
      (Thread/sleep 20))
    (done?)))

(defn- server-log [f]
  (let [root (.getRawRoot #'*out*)
        log (java.io.StringWriter.)]
    (alter-var-root #'*out* (constantly log))
    (try (f log)
         (finally (alter-var-root #'*out* (constantly root))))))

(deftest bad-upgrade
  (let [before @mounts]
    (testing "an upgrade without a key"
      (is (= 400 (:status (request "/ws" "Upgrade: websocket" "Connection: Upgrade"
                                   "Sec-WebSocket-Version: 13")))))
    (testing "a plain GET"
      (let [reply (request "/ws")]
        (is (= 400 (:status reply)))
        (is (not (str/includes? (:body reply) "mount")))))
    (is (= before @mounts) "neither one made a session")))

(deftest resume-takeover
  (let [a (connect "")
        mount (next-message a)
        sid (get mount "sid")]
    (click! a (button-id mount))
    (let [patch (next-message a)
          b (connect (str "?resume=" sid "&seq=" (get patch "seq")))]
      (is (= {"t" "resume" "seq" (get patch "seq")} (next-message b)))
      (is (= :closed (next-message a)) "the old socket is closed")
      (click! b (button-id mount))
      (is (= "count 2" (get-in (next-message b) ["ops" 0 "p" "text"])))
      (hang-up! b))))

(deftest resume-grace
  (let [a (connect "")
        mount (next-message a)
        sid (get mount "sid")]
    (hang-up! a)
    (Thread/sleep 300)
    (let [b (connect (str "?resume=" sid "&seq=" (get mount "seq")))]
      (is (= "resume" (get (next-message b) "t")))
      (Thread/sleep 400)
      (hang-up! b)
      (Thread/sleep 600)
      (is (some? (session/lookup sid)) "grace runs from the last disconnect")
      (is (wait-until #(nil? (session/lookup sid))))
      (is (= 1 (get @closes sid))))))

(deftest clear-cap
  (let [a (connect "?caps=clear,arrays,menurow")
        sid (get (next-message a) "sid")
        sess (session/lookup sid)
        emptied (fn [client]
                  (session/swap-state! sess assoc :marks 3)
                  (next-message client)
                  (session/swap-state! sess assoc :marks 0)
                  (frequencies (map #(get % "op") (get (next-message client) "ops"))))]
    (is (= {"clear" 1} (emptied a)))
    (testing "a resume that lists no caps gets removes"
      (let [b (connect (str "?resume=" sid "&seq=" (:seq @sess)))]
        (is (= "resume" (get (next-message b) "t")))
        (is (= {"remove" 3} (emptied b)))
        (hang-up! b)))))

(deftest remount-reason
  (let [a (connect "")
        sid (get (next-message a) "sid")
        why (java.net.URLEncoder/encode "set op for unknown node 99\ncaution: forged" "UTF-8")
        remount (fn [resume]
                  (let [client (connect (str "?resume=" resume "&seq=-1&why=" why))]
                    (is (= "mount" (get (next-message client) "t")))
                    client))]
    (server-log
     (fn [log]
       (let [b (remount sid)
             c (remount "gone")]
         (is (wait-until #(= 2 (count (re-seq #"node 99\\ncaution: forged" (str log)))))
             "each remount logs the reason on one line")
         (run! hang-up! [b c]))))))

(deftest static-traversal
  (is (= 200 (:status (request "/assets/ok.txt"))))
  (is (= 404 (:status (request "/assets/../assets-private/secret.txt")))))

(deftest static-files
  (let [reply (request "/assets/ok.txt")]
    (is (= "public\n" (:body reply)))
    (is (= "text/plain; charset=utf-8" (get-in reply [:headers "content-type"])))
    (is (= 304 (:status (request "/assets/ok.txt"
                                 (str "If-Modified-Since: " (get-in reply [:headers "last-modified"]))))))))

(deftest bundle-version
  (let [version (second (re-find #"/app\.js\?v=([0-9a-f]{16})\"" (:body (request "/"))))
        forever "public, max-age=31536000, immutable"]
    (is (some? version))
    (is (= forever (get-in (request (str "/app.js?v=" version)) [:headers "cache-control"])))
    (is (= forever (get-in (request (str "/term.wasm?v=" version) "Accept-Encoding: gzip")
                           [:headers "cache-control"])))
    (testing "a request that names no version, or an old one, revalidates"
      (let [reply (request "/app.js?v=0000000000000000")]
        (is (= "no-cache" (get-in reply [:headers "cache-control"])))
        (is (= 304 (:status (request "/app.js" (str "If-None-Match: " (get-in reply [:headers "etag"]))))))))
    (testing "the mount names the bundle"
      (let [a (connect "")]
        (is (= version (get (next-message a) "bundle")))
        (hang-up! a)))))

(deftest partial-build
  (let [bundle-source #'server/bundle-source
        shipped ((bundle-source (str (io/file files "no-build" "app.js"))))
        half (doto (io/file files "half" "app.js") io/make-parents (spit "half()"))
        whole (doto (io/file files "whole" "app.js") io/make-parents (spit "whole()"))]
    (spit (io/file files "whole" "term.wasm") "wasm")
    (is (= (:version shipped) (:version ((bundle-source (str half)))))
        "an app.js with no term.wasm beside it is not paired with the shipped wasm")
    (let [built ((bundle-source (str whole)))]
      (is (= "whole()" (String. ^bytes (:js built))))
      (is (= "wasm" (String. ^bytes @(:wasm built))))
      (is (not= (:version shipped) (:version built))))))

(deftest stalled-client
  (with-redefs [session/max-unsent-bytes (* 256 1024)]
    (with-open [sock (Socket. "127.0.0.1" (int port))]
      (.setReceiveBufferSize sock 4096)
      (.setSoTimeout sock 3000)
      (let [known (set (keys @@#'session/registry))]
        (.write (.getOutputStream sock)
                (.getBytes (str (str/join "\r\n" ["GET /ws HTTP/1.1" (str "Host: 127.0.0.1:" port)
                                                  "Upgrade: websocket" "Connection: Upgrade"
                                                  "Sec-WebSocket-Key: dGhlIHNhbXBsZSBub25jZQ=="
                                                  "Sec-WebSocket-Version: 13"])
                                "\r\n\r\n")))
        (is (wait-until #(some (complement known) (keys @@#'session/registry))))
        (let [sess (some (fn [[token s]] (when-not (known token) s)) @@#'session/registry)
              key (.get ^java.lang.reflect.Field @#'session/channel-key (:channel @sess))
              server-end (.channel ^java.nio.channels.SelectionKey key)]
          (dotimes [i 64]
            (session/swap-state! sess assoc :filler (apply str i (repeat (* 256 1024) "x"))))
          (is (wait-until #(session/closed? sess)) "the session stops queueing for it")
          (is (wait-until #(not (.isOpen server-end))) "the server closes its end")
          (is (try (loop [] (if (neg? (.read (.getInputStream sock) (byte-array 65536))) true (recur)))
                   (catch java.net.SocketTimeoutException _ false)
                   (catch java.net.SocketException _ true))
              "the client reads to the end of the stream"))))))

(deftest save-file
  (let [client (connect "")
        mount (next-message client)
        sess (session/lookup (get mount "sid"))
        file (byte-array (map #(mod % 251) (range 300001)))]
    (session/save-file! sess "big.bin" file)
    (session/save-file! sess "small.txt" (.getBytes "hi" "UTF-8"))
    (let [[big small] (map #(first (get % "ops")) [(next-message client) (next-message client)])]
      (is (= ["save" "big.bin"] [(get big "op") (get big "name")]))
      (is (java.util.Arrays/equals file (.decode (java.util.Base64/getDecoder) ^String (get big "data"))))
      (is (= {"op" "save" "name" "small.txt" "data" "aGk="} small)))
    (hang-up! client)))
