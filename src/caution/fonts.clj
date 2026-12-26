(ns caution.fonts
  (:require [clojure.java.io :as io]
            [clojure.string :as str])
  (:import [java.io File]
           [java.nio ByteBuffer]
           [java.nio.channels FileChannel FileChannel$MapMode]
           [java.nio.charset Charset StandardCharsets]
           [java.nio.file OpenOption StandardOpenOption]
           [java.security MessageDigest]
           [java.util.concurrent ConcurrentHashMap]))

(def ^:private ^ConcurrentHashMap store (ConcurrentHashMap.))

(defn font-key
  "Stores font bytes and returns their sha256, served at /fonts/<key>."
  [^bytes data]
  (let [key (apply str (map #(format "%02x" %) (.digest (MessageDigest/getInstance "SHA-256") data)))]
    (.putIfAbsent store key data)
    key))

(defn font-bytes ^bytes [key] (.get store key))

(defn font-type
  [^bytes data]
  (let [magic (when (<= 4 (alength data)) (String. data 0 4 StandardCharsets/ISO_8859_1))]
    (case magic
      "wOF2" "font/woff2"
      "wOFF" "font/woff"
      "OTTO" "font/otf"
      "ttcf" "font/collection"
      "font/ttf")))

(defn face-src [file face] (str file "#" face))

(defn- u16 ^long [^ByteBuffer b i] (bit-and (.getShort b (int i)) 0xffff))

(defn- u32 ^long [^ByteBuffer b i] (bit-and (.getInt b (int i)) 0xffffffff))

(defn- tag [^ByteBuffer b i]
  (String. (byte-array (map #(.get b (int (+ i %))) (range 4))) StandardCharsets/ISO_8859_1))

(defn- face-offsets
  [^ByteBuffer b]
  (case (tag b 0)
    "ttcf" (mapv #(u32 b (+ 12 (* 4 %))) (range (u32 b 8)))
    ("\u0000\u0001\u0000\u0000" "OTTO" "true") [0]
    (throw (IllegalArgumentException. "not an OpenType font or collection"))))

(defn- tables
  [^ByteBuffer b off]
  (into {}
        (map (fn [i]
               (let [at (+ off 12 (* 16 i))]
                 [(tag b at) [(u32 b (+ at 8)) (u32 b (+ at 12))]])))
        (range (u16 b (+ off 4)))))

(def ^:private mac-roman
  (if (Charset/isSupported "x-MacRoman") (Charset/forName "x-MacRoman") StandardCharsets/ISO_8859_1))

(defn- name-records
  [^ByteBuffer b [at]]
  (let [strings (+ at (u16 b (+ at 4)))]
    (mapv (fn [i]
            (let [r (+ at 6 (* 12 i))]
              {:platform (u16 b r) :encoding (u16 b (+ r 2)) :language (u16 b (+ r 4))
               :id (u16 b (+ r 6)) :length (u16 b (+ r 8)) :at (+ strings (u16 b (+ r 10)))}))
          (range (u16 b (+ at 2))))))

(defn- record-rank
  [{:keys [platform encoding language]}]
  (case (long platform)
    3 (if (= 9 (bit-and language 0x3ff)) 0 1)
    1 (if (or (zero? language) (zero? encoding)) 2 5)
    (0 2) 3
    5))

(defn- decode
  [^ByteBuffer b {:keys [platform encoding at length]}]
  (let [bytes (byte-array length)]
    (.get (.duplicate b) (int at) bytes)
    (String. bytes ^Charset (cond
                              (or (= 0 platform) (and (= 3 platform) (#{0 1 10} encoding))) StandardCharsets/UTF_16BE
                              (and (= 1 platform) (= 0 encoding)) mac-roman
                              :else StandardCharsets/UTF_8))))

(defn- name-of [b records id]
  (when-let [r (first (sort-by record-rank (filter #(and (= id (:id %)) (pos? (:length %))) records)))]
    (not-empty (decode b r))))

(defn- face
  [^ByteBuffer b off]
  (let [ts (tables b off)
        records (some->> (get ts "name") (name-records b))
        [os2] (get ts "OS/2")
        wws? (and os2 (bit-test (u16 b (+ os2 62)) 8))
        family (or (when-not wws? (name-of b records 21))
                   (name-of b records 16)
                   (name-of b records 1)
                   "")
        [post] (get ts "post")]
    {:family family
     :mono (boolean (or (and post (pos? (u32 b (+ post 12))))
                        (and os2 (= 2 (.get b (int (+ os2 32)))) (= 9 (.get b (int (+ os2 35)))))))}))

(defn- faces-of [^ByteBuffer b]
  (mapv #(face b %) (face-offsets b)))

(defn face-families
  "The family name of each face in a font file or collection, in order."
  [^bytes data]
  (mapv :family (faces-of (ByteBuffer/wrap data))))

(defn file-faces
  "The srcs a font file adds under family. A single-face file adds the whole
  file. A collection adds its faces named family, or all faces when or-all and
  none match."
  [path family or-all]
  (let [data (with-open [in (io/input-stream path)] (.readAllBytes in))
        names (try (face-families data)
                   (catch Exception e
                     (throw (ex-info (format "caution: font %s: %s" path (.getMessage e)) {:path path} e))))
        src (str "/fonts/" (font-key data))
        named? #(.equalsIgnoreCase ^String % family)]
    (if (= 1 (count names))
      (if (or or-all (named? (first names))) [src] [])
      (let [hits (keep-indexed (fn [i n] (when (named? n) (face-src src i))) names)]
        (vec (if (and (empty? hits) or-all)
               (map #(face-src src %) (range (count names)))
               hits))))))

(def ^:private font-dirs
  ["/System/Library/Fonts" "/Library/Fonts" (str (System/getProperty "user.home") "/Library/Fonts")])

(def ^:private font-file #"(?i).*\.(ttf|otf|ttc|otc)")

(defn- mapped ^ByteBuffer [^File f]
  (with-open [ch (FileChannel/open (.toPath f) (into-array OpenOption [StandardOpenOption/READ]))]
    (.map ch FileChannel$MapMode/READ_ONLY 0 (.size ch))))

(defn- scan []
  (for [dir font-dirs
        ^File f (file-seq (io/file dir))
        :when (and (.isFile f) (re-matches font-file (.getName f)))
        face (try (faces-of (mapped f)) (catch Exception _ nil))
        :when (seq (:family face))]
    (assoc face :path (.getPath f))))

(defonce ^:private installed (atom nil))

(defn- read-installed []
  (let [faces (scan)
        paths (reduce (fn [m {:keys [family path]}]
                        (update m (str/lower-case family) #(if (some #{path} %) % (conj (or % []) path))))
                      {}
                      faces)
        fonts (->> faces
                   (remove #(str/starts-with? (:family %) "."))
                   (reduce (fn [m {:keys [family mono]}] (update m family #(or % mono))) {})
                   (map (fn [[family mono]] {:family family :mono mono}))
                   (sort-by (comp str/lower-case :family))
                   vec)]
    (reset! installed {:fonts fonts :paths paths})))

(def ^:private mac? (str/starts-with? (System/getProperty "os.name") "Mac"))

(defn installed-fonts
  "The installed font families as {:family :mono}, sorted by name. Empty off
  macOS."
  []
  (if mac?
    (:fonts (or @installed (read-installed)))
    []))

(defn installed-paths
  [family]
  (when-not mac?
    (throw (ex-info "caution: installed fonts are only looked up on macOS" {:family family})))
  (let [key (str/lower-case family)]
    (or (not-empty (get-in @installed [:paths key]))
        (get-in (read-installed) [:paths key]))))
