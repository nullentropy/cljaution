(ns caution.zoom-test
  (:require [caution.core :as c]
            [caution.session :as session]
            [caution.wire :as w]
            [clojure.test :refer [deftest is testing]]))

(defn- fresh [] (session/new-session {:view (fn [_ _] [:panel {}]) :init {}}))

(defn- mount [sess caps]
  (swap! sess assoc :channel :ch :caps caps :tree {:id 1 :type "panel" :props {} :kids []}))

(defmacro ^:private capturing [sent & body]
  `(with-redefs [caution.session/send-json! (fn [_# msg#] (swap! ~sent conj msg#) true)
                 caution.session/post! (fn [_# _# f#] (f#))]
     ~@body))

(defn- ops [sent] (mapcat #(get % "ops") @sent))

(deftest zoom-and-text-scale
  (let [s (fresh) sent (atom [])]
    (capturing sent
      (is (= 1.0 (c/zoom s)))
      (is (= [1.0 1.0] (c/text-scale s)))
      (testing "set before mount rides the mount"
        (c/set-zoom! s 1.5)
        (c/set-text-scale! s 1.2 1)
        (is (empty? @sent))
        (mount s #{"zoom" "textscale"})
        (#'caution.session/send-mount! s)
        (is (= [1.5 [1.2 1.0]] ((juxt #(get % "zoom") #(get % "textScale")) (last @sent)))))
      (testing "after mount they are ops, clamped"
        (reset! sent [])
        (c/set-zoom! s 10)
        (c/set-text-scale! s 0.1 ##NaN)
        (c/set-zoom! s 4)
        (is (= [{"op" "zoom" "zoom" 4.0} {"op" "text-scale" "scale" [0.25 1.0]}] (ops sent)))
        (is (= 4.0 (c/zoom s)))))))

(deftest zoom-needs-the-capability
  (let [s (fresh) sent (atom [])]
    (capturing sent
      (mount s #{})
      (c/set-zoom! s 2)
      (c/set-text-scale! s 2 2)
      (is (empty? (ops sent)))
      (is (= 2.0 (c/zoom s))))))

(deftest capture
  (let [s (fresh) sent (atom [])
        dispatch! #(#'caution.session/dispatch! s {"id" 0 "ev" "capture" "value" %})]
    (capturing sent
      (mount s #{"capture"})
      (c/capture-shortcut! s (fn [st chord] (update st :chords (fnil conj []) [:first chord])))
      (is (= [{"op" "capture" "id" 1}] (ops sent)))
      (testing "a newer capture ends the older one with no chord"
        (c/capture-shortcut! s (fn [st chord] (update st :chords (fnil conj []) [:second chord])))
        (is (= [[:first ""]] (:chords (c/state s)))))
      (testing "the chord comes back normalized, and only for the current capture"
        (dispatch! {"id" 1 "chord" "k"})
        (dispatch! {"id" 2 "chord" "Shift+Cmd+K"})
        (dispatch! {"id" 2 "chord" "j"})
        (is (= [[:first ""] [:second "cmd+shift+k"]] (:chords (c/state s))))))))

(deftest capture-cancel
  (let [s (fresh) sent (atom [])
        called (atom nil)]
    (capturing sent
      (mount s #{"capture"})
      (let [cancel (c/capture-shortcut! s (fn [st chord] (reset! called chord) st))]
        (cancel)
        (is (= {"op" "capture" "id" 0} (last (ops sent))))
        (#'caution.session/dispatch! s {"id" 0 "ev" "capture" "value" {"id" 1 "chord" "a"}})
        (is (nil? @called))))
    (testing "a client without the capability ends the capture at once"
      (let [s (fresh)]
        (capturing sent
          (mount s #{})
          (c/capture-shortcut! s (fn [st chord] (reset! called chord) st))
          (is (= "" @called)))))
    (testing "a capture set before mount rides the mount"
      (let [s (fresh) sent (atom [])]
        (capturing sent
          (c/capture-shortcut! s (fn [st _] st))
          (mount s #{"capture"})
          (#'caution.session/send-mount! s)
          (is (= 1 (get (last @sent) "capture"))))))))

(deftest combo
  (is (= "cmd+shift+k" (w/combo "shift+command+K")))
  (is (= "cmd++" (w/combo "cmd++")))
  (is (= "escape" (w/combo "esc")))
  (is (= "ctrl+space" (w/combo "ctrl+ ")))
  (is (nil? (w/combo "a+b")))
  (is (nil? (w/combo "cmd+shift"))))
