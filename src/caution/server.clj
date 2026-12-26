(ns caution.server
  (:require [caution.fonts :as fonts]
            [caution.session :as sess]
            [caution.video :as video]
            [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [org.httpkit.server :as hk])
  (:import [java.io ByteArrayInputStream ByteArrayOutputStream File]
           [java.security MessageDigest]
           [java.time Instant ZoneOffset]
           [java.time.format DateTimeFormatter DateTimeParseException]
           [java.util Locale]
           [java.util.zip GZIPInputStream]))

(declare bundle-of)

(defn- host-page [version]
  (str "<!doctype html>\n"
       "<html><head><meta charset=\"utf-8\"/>"
       "<meta name=\"viewport\" content=\"width=device-width, initial-scale=1\"/>"
       "<title>caution</title><style>"
       "html,body{margin:0;height:100%;overflow:hidden;background:#16181d}"
       "canvas{display:block;width:100vw;height:100vh}"
       "</style></head><body><canvas id=\"root\"></canvas>"
       "<script type=\"module\" src=\"/app.js" (some->> version (str "?v=")) "\"></script></body></html>\n"))

(defn host-page-handler
  "Ring handler for the host page that boots the browser terminal."
  [req]
  {:status 200
   :headers {"Content-Type" "text/html; charset=utf-8"
             "Cache-Control" "no-cache"}
   :body (host-page (:version (bundle-of req)))})

(defn- query-params [req]
  (into {}
        (comp (remove str/blank?)
              (map #(str/split % #"=" 2))
              (keep (fn [[k v]]
                      (try [k (some-> v (java.net.URLDecoder/decode "UTF-8"))]
                           (catch IllegalArgumentException _ nil)))))
        (str/split (or (:query-string req) "") #"&")))

(defn resume-instance
  "The instance in a reconnecting client's resume or window token, or nil. A
  load balancer can route on it."
  [req]
  (let [params (query-params req)
        token (or (get params "resume") (get params "window"))
        i (some-> token (str/index-of "."))]
    (when (and i (pos? i)) (subs token 0 i))))

(defn- num-param [params k]
  (try (some-> (get params k) Double/parseDouble) (catch Exception _ nil)))

(defn- same-origin?
  [req allowed]
  (let [origin (get-in req [:headers "origin"])]
    (cond
      (str/blank? origin) true
      (some #{"*"} allowed) true
      (seq allowed) (boolean (some #{origin} allowed))
      :else (= (some-> origin (str/replace #"^https?://" ""))
               (get-in req [:headers "host"])))))

(defn- read-bytes ^bytes [source]
  (with-open [in (io/input-stream source)
              out (ByteArrayOutputStream.)]
    (io/copy in out)
    (.toByteArray out)))

(defn- gunzip ^bytes [^bytes gz]
  (read-bytes (GZIPInputStream. (ByteArrayInputStream. gz))))

(defn- version-of
  [& files]
  (let [digest (MessageDigest/getInstance "SHA-256")]
    (run! #(.update digest ^bytes %) files)
    (subs (apply str (map #(format "%02x" %) (.digest digest))) 0 16)))

(def ^:private shipped-bundle
  (delay (let [js (io/resource "caution/app.js")
               wasm (io/resource "caution/term.wasm.gz")]
           (when (and js wasm)
             (let [js (read-bytes js)
                   gz (read-bytes wasm)]
               {:js js :wasm-gz gz :wasm (delay (gunzip gz)) :version (version-of js gz)})))))

(defn- bundle-source
  [app-js]
  (let [js (io/file app-js)
        wasm (io/file (.getParentFile (.getAbsoluteFile js)) "term.wasm")
        built (atom nil)]
    (fn []
      (if (and (.isFile js) (.isFile wasm))
        (locking built
          (let [stamp [(.lastModified js) (.lastModified wasm)]]
            (when (not= stamp (:stamp @built))
              (let [js (read-bytes js)
                    wasm (read-bytes wasm)]
                (reset! built {:stamp stamp :js js :wasm (delay wasm) :version (version-of js wasm)})))
            @built))
        @shipped-bundle))))

(defn- bundle-of [req]
  (or (::bundle req) @shipped-bundle))

(defn- versioned
  [req {:keys [version]} response]
  (let [etag (str "W/\"" version "\"")]
    (cond
      (= version (get (query-params req) "v"))
      (assoc-in response [:headers "Cache-Control"] "public, max-age=31536000, immutable")

      (some-> (get-in req [:headers "if-none-match"]) (str/includes? etag))
      {:status 304 :headers {"Cache-Control" "no-cache" "ETag" etag}}

      :else
      (update response :headers assoc "Cache-Control" "no-cache" "ETag" etag))))

(def ^:private no-bundle
  {:status 500
   :headers {"Content-Type" "text/plain"}
   :body (str "caution: no terminal bundle: caution/app.js and caution/term.wasm.gz are not"
              " on the classpath\nbuild them with: go run ./cmd/bundle (in a caution checkout)\n")})

(defn- app-js-handler [req]
  (if-let [bundle (bundle-of req)]
    (versioned req bundle
               {:status 200
                :headers {"Content-Type" "text/javascript; charset=utf-8"}
                :body (ByteArrayInputStream. (:js bundle))})
    no-bundle))

(defn wasm-handler [req]
  (if-let [{:keys [wasm-gz wasm] :as bundle} (bundle-of req)]
    (let [gzip? (and wasm-gz
                     (some-> (get-in req [:headers "accept-encoding"])
                             str/lower-case
                             (str/includes? "gzip")))]
      (versioned req bundle
                 {:status 200
                  :headers (cond-> {"Content-Type" "application/wasm"
                                    "Vary" "Accept-Encoding"}
                             gzip? (assoc "Content-Encoding" "gzip"))
                  :body (ByteArrayInputStream. (if gzip? wasm-gz @wasm))}))
    no-bundle))

(defn- deny
  "Upgrades the connection, sends denied and closes it. A browser cannot read
  the status of a failed upgrade."
  [req]
  (hk/as-channel req
    {:on-open (fn [ch]
                (hk/send! ch (json/write-str {"t" "denied"}))
                (hk/close ch))}))

(defn- caps-of
  [params]
  (into #{} (remove str/blank?) (str/split (get params "caps" "") #",")))

(defn- quoted
  [text]
  (json/write-str (subs text 0 (min 200 (count text))) :escape-slash false))

(defn- bind-session
  [{:keys [view init on-mount on-close resume-grace-ms instance max-drop-bytes bundle]} req identity ch]
  (let [params (query-params req)
        caps (caps-of params)
        remount-reason (some-> (get params "why") not-empty quoted)
        resumed (some-> (get params "resume") sess/lookup)
        resumable? (sess/resumable? resumed identity)]
    (when (and resumed (not resumable?))
      (println "caution: resume denied - identity mismatch"))
    (if (and resumable? (sess/open! resumed ch (some-> (num-param params "seq") long) caps))
      (do (println (format "caution: session %d resumed" (:sid @resumed)))
          (when remount-reason
            (println (format "caution: session %d client asked for a remount: %s"
                             (:sid @resumed) remount-reason)))
          resumed)
      (if-let [token (get params "window")]
        (let [c (sess/claim-window token identity)]
          (when c
            (swap! c merge (cond-> {:request (dissoc req :async-channel ::bundle)}
                             (some-> (num-param params "vw") pos?)
                             (assoc :vw (num-param params "vw") :vh (num-param params "vh")))))
          (if (and c (sess/open! c ch nil caps))
            (do (println (format "caution: session %d connected as a window of session %d"
                                 (:sid @c) (:sid @(get-in @c [:win :opener]))))
                c)
            (do (hk/send! ch (json/write-str {"t" "denied"}))
                (hk/close ch)
                nil)))
      (let [s (sess/new-session {:view view :init init :identity identity
                                 :bundle-version (fn [] (:version (bundle)))
                                 :request (dissoc req :async-channel ::bundle)
                                 :vw (num-param params "vw") :vh (num-param params "vh")
                                 :on-mount on-mount :on-close on-close
                                 :resume-grace-ms resume-grace-ms
                                 :instance instance
                                 :max-drop-bytes max-drop-bytes})]
        (println (format "caution: session %d connected (%s)" (:sid @s) (:remote-addr req)))
        (when remount-reason
          (println (format "caution: session %d replaces one the client gave up on: %s"
                           (:sid @s) remount-reason)))
        (sess/open! s ch nil caps)
        s)))))

(defn- ws-handler [{:keys [authorize allowed-origins] :as opts} req]
  (cond
    (not (same-origin? req allowed-origins))
    {:status 403 :body "forbidden"}

    (not (and (:websocket? req) (hk/websocket-handshake-check req)))
    {:status 400 :headers {"Content-Type" "text/plain"}
     :body "caution: /ws takes websocket connections\n"}

    :else
    (let [identity (try (when authorize (authorize req))
                        (catch Throwable t {::denied (.getMessage t)}))]
      (if (and (map? identity) (::denied identity))
        (do (println "caution: connection rejected:" (::denied identity))
            (deny req))
        (let [channel (:async-channel req)
              bound (delay (try (bind-session opts req identity channel)
                                (catch Throwable t
                                  (println "caution: session failed to start:" (.getMessage t))
                                  (hk/close channel)
                                  nil)))]
          (hk/as-channel req
            {:on-open    (fn [_] @bound)
             :on-receive (fn [ch msg] (some-> @bound (sess/receive! ch msg)))
             :on-close   (fn [ch _status]
                           (when (realized? bound)
                             (some-> @bound (sess/close! ch))))}))))))

(def ^:private content-types
  {"css" "text/css; charset=utf-8" "gif" "image/gif" "html" "text/html; charset=utf-8"
   "ico" "image/x-icon" "jpeg" "image/jpeg" "jpg" "image/jpeg"
   "js" "text/javascript; charset=utf-8" "json" "application/json" "mp3" "audio/mpeg"
   "ogg" "audio/ogg" "otf" "font/otf" "png" "image/png" "svg" "image/svg+xml"
   "ttf" "font/ttf" "txt" "text/plain; charset=utf-8" "wasm" "application/wasm"
   "wav" "audio/wav" "webp" "image/webp" "woff" "font/woff" "woff2" "font/woff2"})

(defn- content-type [^File f]
  (let [name (.getName f)]
    (get content-types
         (str/lower-case (subs name (inc (.lastIndexOf name "."))))
         "application/octet-stream")))

(def ^:private ^DateTimeFormatter http-date
  (.withZone (DateTimeFormatter/ofPattern "EEE, dd MMM yyyy HH:mm:ss 'GMT'" Locale/US)
             ZoneOffset/UTC))

(defn- http-date-ms [s]
  (try (some->> s (.parse http-date) Instant/from .toEpochMilli)
       (catch DateTimeParseException _ nil)))

(defn- static-handler [prefix dir]
  (fn [req]
    (let [root (.toPath (.getCanonicalFile (io/file dir)))
          f (.getCanonicalFile (io/file dir (subs (:uri req) (count prefix))))]
      (when (and (.isFile f) (.startsWith (.toPath f) root))
        (let [modified (* 1000 (quot (.lastModified f) 1000))
              headers {"Content-Type" (content-type f)
                       "Last-Modified" (.format http-date (Instant/ofEpochMilli modified))}
              seen (http-date-ms (get-in req [:headers "if-modified-since"]))]
          (if (and seen (<= modified seen))
            {:status 304 :headers headers}
            {:status 200 :headers headers :body f}))))))

(defn- font-handler [req]
  (if-let [data (fonts/font-bytes (subs (:uri req) (count "/fonts/")))]
    {:status 200
     :headers {"Content-Type" (fonts/font-type data)
               "Cache-Control" "public, max-age=31536000, immutable"}
     :body (ByteArrayInputStream. data)}
    {:status 404 :headers {"Content-Type" "text/plain"} :body "not found"}))

(defn- make-handler [{:keys [routes static app-js] :as opts}]
  (let [bundle (bundle-source app-js)
        opts (assoc opts :bundle bundle)
        statics (mapv (fn [[prefix dir]] [prefix (static-handler prefix dir)]) static)]
    (fn [req]
      (let [uri (:uri req)
            req (assoc req ::bundle (bundle))]
        (or (when-let [h (get routes uri)] (h req))
            (some (fn [[prefix h]] (when (str/starts-with? uri prefix) (h req))) statics)
            (cond
              (str/starts-with? uri "/fonts/") (font-handler req)
              (str/starts-with? uri video/proxy-path) (video/relay-handler req))
            (case uri
              "/"       (host-page-handler req)
              "/app.js" (app-js-handler req)
              "/term.wasm" (wasm-handler req)
              "/ws"     (ws-handler opts req)
              {:status 404 :headers {"Content-Type" "text/plain"} :body "not found"}))))))

(defn serve
  "Runs a caution app. Returns a zero-arg fn that stops the server. See
  caution.core/serve for the options."
  [{:keys [port app-js] :or {port 8787 app-js "../caution/dist/app.js"} :as opts}]
  (let [opts (assoc opts :app-js app-js)
        ;; :max-ws is http-kit's per-frame size limit. A file drop chunk is
        ;; about 512KB of base64
        stop (hk/run-server (make-handler opts)
                            {:port port :legacy-return-value? false
                             :max-ws (* 1024 1024)})]
    (println (format "caution: listening on :%d" port))
    (fn [] (hk/server-stop! stop))))
