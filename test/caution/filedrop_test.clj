(ns caution.filedrop-test
  (:require [clojure.test :refer [deftest is testing]]
            [caution.core :as c]
            [caution.session :as session]
            [clojure.data.json]))

(def ^:private dispatch! #'caution.session/dispatch!)

(defn- b64 [s] (.encodeToString (java.util.Base64/getEncoder) (.getBytes ^String s "UTF-8")))

(defn- start [& specs]
  {"p" "start" "x" 12.5 "y" 40
   "files" (mapv (fn [[n t size]] {"name" n "type" t "size" size}) specs)})

(defn- run [phases max-bytes]
  (reduce (fn [[d done] v] (let [[d' done'] (session/apply-drop d v max-bytes)]
                             [d' (or done' done)]))
          [nil nil] phases))

(defn- text [f] (String. ^bytes (:data f) "UTF-8"))

(deftest a-complete-drop-delivers-every-file
  (let [[d done] (run [(start ["a.txt" "text/plain" 5] ["b.bin" "" 3])
                       {"p" "data" "f" 0 "b" (b64 "hel")}
                       {"p" "data" "f" 1 "b" (b64 "xyz")}
                       {"p" "data" "f" 0 "b" (b64 "lo")}
                       {"p" "end"}]
                      100)]
    (is (nil? d))
    (is (= [12.5 40] [(:x done) (:y done)]))
    (is (= ["a.txt" "b.bin"] (mapv :name (:files done))))
    (is (= ["text/plain" ""] (mapv :type (:files done))))
    (is (= ["hello" "xyz"] (mapv text (:files done))))))

(deftest refused-drops-deliver-nothing
  (testing "over the total cap"
    (is (nil? (first (run [(start ["a" "" 60] ["b" "" 60])] 100)))))
  (testing "one file over the cap"
    (is (nil? (first (run [(start ["a" "" 101])] 100)))))
  (testing "no files"
    (is (nil? (first (run [{"p" "start" "files" []}] 100)))))
  (testing "more than 1024 files"
    (is (nil? (first (run [(apply start (repeat 1025 ["a" "" 0]))] 100)))))
  (testing "a chunk past the file's size discards the drop"
    (is (nil? (second (run [(start ["a" "" 2]) {"p" "data" "f" 0 "b" (b64 "abc")} {"p" "end"}] 100)))))
  (testing "a short file at end discards the drop"
    (is (nil? (second (run [(start ["a" "" 4]) {"p" "data" "f" 0 "b" (b64 "ab")} {"p" "end"}] 100)))))
  (testing "a bad index or bad base64 discards the drop"
    (is (nil? (second (run [(start ["a" "" 2]) {"p" "data" "f" 3 "b" (b64 "ab")} {"p" "end"}] 100))))
    (is (nil? (second (run [(start ["a" "" 2]) {"p" "data" "f" 0 "b" "!!"} {"p" "end"}] 100)))))
  (testing "a null entry is refused, not skipped"
    (is (nil? (first (run [{"p" "start" "files" [nil {"name" "a" "size" 999}]}] 100)))))
  (testing "data or end without a start does nothing"
    (is (= [nil nil] (run [{"p" "data" "f" 0 "b" (b64 "ab")} {"p" "end"}] 100)))))

(deftest drops-reach-the-handler-and-drags-report-over
  (let [!state (atom {})
        sess (atom {:sid 0 :!state !state :max-drop-bytes 100})]
    (session/set-file-drop! sess (fn [s files x y] (assoc s :dropped [(mapv text files) x y])))
    (session/set-file-drag! sess (fn [s over?] (assoc s :over over?)))
    (dispatch! sess {"id" 0 "ev" "filedrag" "value" true})
    (is (true? (:over @!state)))
    (doseq [v [(start ["n.txt" "text/plain" 2]) {"p" "data" "f" 0 "b" (b64 "hi")} {"p" "end"}]]
      (dispatch! sess {"id" 0 "ev" "filedrop" "value" v}))
    (is (= [["hi"] 12.5 40] (:dropped @!state)))))

(deftest drop-chunks
  (let [posted (atom [])
        sess (atom {:sid 0 :channel :current})
        msg "{\"t\":\"ev\",\"id\":0,\"ev\":\"filedrop\",\"value\":{\"p\":\"end\"}}"]
    (with-redefs [caution.session/post! (fn [_ what _] (swap! posted conj what))
                  caution.session/allow-event? (fn [_ _] false)]
      (session/receive! sess :current msg)
      (session/receive! sess :stale msg)
      (session/receive! sess :current "{\"t\":\"ev\",\"id\":0,\"ev\":\"filedrag\",\"value\":true}"))
    (is (= ["event filedrop"] @posted)
        "the current connection's chunk passes an empty bucket, a stale one and a flooded filedrag do not")))

(deftest the-mount-carries-the-drop-cap
  (let [sent (atom [])
        sess (atom {:sid 0 :seq 0 :max-drop-bytes 1234 :tree {:id 1 :type "panel" :props {} :kids []}})]
    (with-redefs [caution.session/send-json! (fn [_ msg] (swap! sent conj msg))]
      (#'caution.session/send-mount! sess))
    (is (= 1234 (get (first @sent) "fileCap")))))

(deftest fractional-drop-cap
  (let [s (session/new-session {:view (fn [_ _] [:panel {}]) :max-drop-bytes 1.5e6})]
    (try
      (is (= 1500000 (:max-drop-bytes @s)) "the client decodes fileCap as an integer")
      (finally (c/close-session! s)))))

(deftest queued-chunks-from-a-replaced-connection-are-skipped
  (let [latch (promise)
        s (session/new-session {:view (fn [_ _] [:panel {}]) :max-drop-bytes 100})
        msg (fn [v] (clojure.data.json/write-str {"t" "ev" "id" 0 "ev" "filedrop" "value" v}))
        drain! (fn [] (let [p (promise)] (#'caution.session/post! s "drain" #(deliver p true)) (deref p 3000 nil)))]
    (try
      (swap! s assoc :channel :a)
      (drain!)
      (#'caution.session/post! s "hold" #(deref latch 3000 nil))
      (session/receive! s :a (msg (start ["a" "" 10])))
      (session/receive! s :a (msg {"p" "data" "f" 0 "b" (b64 "hello")}))
      (swap! s assoc :channel :b)
      (deliver latch true)
      (drain!)
      (is (nil? (:drop @s)) "chunks queued before the channel changed do not build a drop")
      (finally (swap! s assoc :channel nil) (c/close-session! s)))))

(deftest a-drop-point-that-is-not-a-number-is-zero
  (let [[d] (session/apply-drop nil {"p" "start" "x" nil "y" "7" "files" [{"name" "a" "size" 1}]} 100)]
    (is (= [0 0] [(:x d) (:y d)]))))

(deftest queued-drop-chunks-are-capped
  (let [posted (atom 0)
        sess (atom {:sid 0 :channel :ch :max-drop-bytes 3})
        chunk (str "{\"t\":\"ev\",\"id\":0,\"ev\":\"filedrop\",\"value\":{\"p\":\"data\",\"f\":0,\"b\":\""
                   (apply str (repeat (* 600 1024) "A")) "\"}}")]
    (with-redefs [caution.session/post! (fn [_ _ _] (swap! posted inc))]
      (session/receive! sess :ch chunk)
      (session/receive! sess :ch chunk))
    (is (= 1 @posted) "the second chunk would put the queue over the cap while the first is still waiting")))

(deftest a-reconnect-discards-a-partly-received-drop
  (let [dropped (atom nil)
        s (session/new-session {:view (fn [_ _] [:panel {}]) :max-drop-bytes 100})
        msg (fn [v] (clojure.data.json/write-str {"t" "ev" "id" 0 "ev" "filedrop" "value" v}))
        drain! (fn [] (let [p (promise)] (#'caution.session/post! s "drain" #(deliver p true)) (deref p 3000 nil)))]
    (try
      (with-redefs [caution.session/send-json! (fn [_ _] true)]
        (session/set-file-drop! s (fn [st files _ _] (reset! dropped files) st))
        (swap! s assoc :channel :a)
        (session/receive! s :a (msg (start ["a" "" 10])))
        (session/receive! s :a (msg {"p" "data" "f" 0 "b" (b64 "hello")}))
        (drain!)
        (is (some? (:drop @s)) "half the file has arrived")
        (session/close! s :a)
        (session/open! s :b nil)
        (drain!)
        (is (nil? (:drop @s)))
        (session/receive! s :b (msg {"p" "data" "f" 0 "b" (b64 "world")}))
        (session/receive! s :b (msg {"p" "end"}))
        (drain!)
        (is (nil? @dropped)))
      (finally (swap! s assoc :channel nil) (c/close-session! s)))))
