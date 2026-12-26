(ns caution.font-test
  (:require [caution.core :as c]
            [caution.fonts :as fonts]
            [caution.server :as server]
            [caution.session :as session]
            [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing]])
  (:import [java.io File]
           [java.nio ByteBuffer]
           [java.nio.charset StandardCharsets]))

(defn- name-table [family]
  (let [s (.getBytes ^String family StandardCharsets/UTF_16BE)]
    (.array (doto (ByteBuffer/allocate (+ 18 (alength s)))
              (.putShort 0) (.putShort 1) (.putShort 18)
              (.putShort 3) (.putShort 1) (.putShort 0x409) (.putShort 1)
              (.putShort (alength s)) (.putShort 0)
              (.put s)))))

(defn- face-at
  [^ByteBuffer b at family]
  (let [table (name-table family)]
    (doto b
      (.position (int at))
      (.putInt 0x00010000) (.putShort 1) (.putShort 0) (.putShort 0) (.putShort 0)
      (.put (.getBytes "name" StandardCharsets/ISO_8859_1)) (.putInt 0)
      (.putInt (+ at 28)) (.putInt (alength table))
      (.put table))))

(defn- sfnt ^bytes [family]
  (.array (face-at (ByteBuffer/allocate 256) 0 family)))

(defn- collection ^bytes [& families]
  (let [b (ByteBuffer/allocate 1024)
        offsets (map #(+ 64 (* 128 %)) (range (count families)))]
    (.put b (.getBytes "ttcf" StandardCharsets/ISO_8859_1))
    (.putInt b 0x00010000)
    (.putInt b (count families))
    (doseq [o offsets] (.putInt b o))
    (doseq [[o f] (map vector offsets families)] (face-at b o f))
    (.array b)))

(defn- temp-font ^File [^bytes data]
  (let [f (doto (File/createTempFile "cljaution-font" ".ttc") (.deleteOnExit))]
    (io/copy data f)
    f))

(defmacro ^:private capturing [sent & body]
  `(with-redefs [caution.session/send-json! (fn [_# msg#] (swap! ~sent conj msg#) true)
                 caution.session/post! (fn [_# _# f#] (f#))]
     ~@body))

(defn- mounted []
  (doto (session/new-session {:view (fn [_ _] [:panel {}])})
    (swap! assoc :channel :ch :caps #{"fontfaces"})))

(deftest face-families
  (is (= ["Test Sans"] (fonts/face-families (sfnt "Test Sans"))))
  (is (= ["Alpha" "Beta" "Alpha"] (fonts/face-families (collection "Alpha" "Beta" "Alpha"))))
  (is (thrown? Exception (fonts/face-families (.getBytes "not a font")))))

(deftest add-font-data
  (let [s (mounted) sent (atom [])
        data (sfnt "Test Sans")
        key (fonts/font-key data)]
    (capturing sent (c/add-font-data! s "Test Sans" data))
    (is (= [{"op" "resource" "fonts" [{"family" "Test Sans" "srcs" [(str "/fonts/" key)]}]}]
           (mapcat #(get % "ops") @sent)))
    (testing "the server serves the bytes at that path"
      (let [resp ((#'server/make-handler {:app-js "missing/app.js"}) {:uri (str "/fonts/" key) :headers {}})]
        (is (= 200 (:status resp)))
        (is (= "font/ttf" (get-in resp [:headers "Content-Type"])))
        (is (= (seq data) (seq (.readAllBytes ^java.io.InputStream (:body resp)))))))))

(deftest add-font-file
  (let [ttc (collection "Alpha" "Beta" "Alpha")
        src (str "/fonts/" (fonts/font-key ttc))
        file (str (temp-font ttc))
        srcs (fn [family]
               (let [s (mounted) sent (atom [])]
                 (capturing sent (c/add-font-file! s family file))
                 (get-in (first (get (first @sent) "ops")) ["fonts" 0 "srcs"])))]
    (is (= [(str src "#0") (str src "#2")] (srcs "alpha")) "a collection adds the faces named family")
    (is (= [(str src "#0") (str src "#1") (str src "#2")] (srcs "Gamma")) "or all of them when none are")
    (is (= [(str "/fonts/" (fonts/font-key (sfnt "One")))]
           (let [s (mounted) sent (atom [])]
             (capturing sent (c/add-font-file! s "Anything" (str (temp-font (sfnt "One")))))
             (get-in (first (get (first @sent) "ops")) ["fonts" 0 "srcs"]))))))
