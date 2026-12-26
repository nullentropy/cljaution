(ns caution.video
  (:require [clojure.string :as str])
  (:import [java.net URI]
           [java.net.http HttpClient HttpClient$Redirect HttpRequest HttpRequest$BodyPublishers
            HttpResponse HttpResponse$BodyHandlers]
           [java.security SecureRandom]
           [java.util LinkedHashMap Map$Entry]
           [javax.crypto Mac]
           [javax.crypto.spec SecretKeySpec]))

(def proxy-path "/caution/video/")

(def ^:private max-routes 4096)

(def ^:private ^LinkedHashMap routes
  (proxy [LinkedHashMap] [16 0.75 true]
    (removeEldestEntry [^Map$Entry _]
      (< max-routes (.size ^LinkedHashMap this)))))

(def ^:private ^SecretKeySpec secret
  (SecretKeySpec. (let [b (byte-array 32)] (.nextBytes (SecureRandom.) b) b) "HmacSHA256"))

(defn absolute? [src]
  (and (string? src) (or (str/starts-with? src "http://") (str/starts-with? src "https://"))))

(defn route!
  "Returns the proxy path that fetches src with headers. The same source always
  gets the same path."
  [src headers]
  (let [mac (doto (Mac/getInstance "HmacSHA256") (.init secret))
        token (->> (.doFinal mac (.getBytes (pr-str [src (into (sorted-map) headers)]) "UTF-8"))
                   (take 16)
                   (map #(format "%02x" %))
                   (apply str))]
    (locking routes
      (.put routes token {:src src :headers headers}))
    (str proxy-path token)))

(defn- source [token]
  (locking routes (.get routes token)))

(def ^:private asked ["range" "if-range" "if-none-match" "if-modified-since"])

(def ^:private answered ["content-type" "content-length" "content-range" "accept-ranges" "etag" "last-modified"])

(def ^:private ^HttpClient client
  (delay (-> (HttpClient/newBuilder) (.followRedirects HttpClient$Redirect/NORMAL) .build)))

(defn relay-handler
  "Ring handler for the proxy path."
  [req]
  (let [{:keys [src headers]} (source (subs (:uri req) (count proxy-path)))
        method (:request-method req)]
    (cond
      (nil? src) {:status 404 :headers {"Content-Type" "text/plain"} :body "not found"}

      (not (#{:get :head} method))
      {:status 405 :headers {"Allow" "GET, HEAD" "Content-Type" "text/plain"} :body "method not allowed"}

      :else
      (try
        (let [b (HttpRequest/newBuilder (URI. src))
              _ (doseq [[k v] headers] (.setHeader b (name k) (str v)))
              _ (doseq [k asked :let [v (get-in req [:headers k])] :when v] (.setHeader b k v))
              _ (.setHeader b "Accept-Encoding" "identity")
              r (.build (.method b (if (= method :head) "HEAD" "GET") (HttpRequest$BodyPublishers/noBody)))
              ^HttpResponse resp (.send ^HttpClient @client r (HttpResponse$BodyHandlers/ofInputStream))]
          {:status (.statusCode resp)
           :headers (into {} (keep (fn [k] (some->> (.orElse (.firstValue (.headers resp) k) nil) (vector k))))
                          answered)
           :body (.body resp)})
        (catch Exception _
          {:status 502 :headers {"Content-Type" "text/plain"} :body "video source unreachable"})))))
