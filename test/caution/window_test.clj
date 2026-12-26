(ns caution.window-test
  (:require [caution.core :as c]
            [caution.session :as session]
            [clojure.test :refer [deftest is testing]]))

(def ^:private dispatch! #'caution.session/dispatch!)

(defn- connected [caps]
  (doto (session/new-session {:view (fn [_ _] [:panel {}]) :init {} :identity :me :instance "i1"})
    (swap! assoc :channel :ch :caps caps :tree {:id 1 :type "panel" :props {} :kids []})))

(defmacro ^:private capturing [sent & body]
  `(with-redefs [caution.session/send-json! (fn [s# msg#] (swap! ~sent conj [s# msg#]) true)
                 caution.session/post! (fn [_# _# f#] (f#))
                 org.httpkit.server/close (fn [_#] nil)]
     ~@body))

(defn- ops-to [sent sess] (for [[s msg] @sent :when (= s sess) op (get msg "ops")] op))

(deftest open-window
  (is (= :no-windows (:reason (ex-data (try (c/open-window! (connected #{}) {:view (fn [_ _] [:panel {}])})
                                            (catch Exception e e))))))
  (let [opener (connected #{"windows"})
        sent (atom [])]
    (capturing sent
      (let [win (c/open-window! opener {:title "Two" :x 10 :y 20 :w 300 :h 200
                                        :view (fn [_ _] [:panel {}])})
            child (c/window-session win)
            [op] (ops-to sent opener)
            token (get op "token")]
        (is (= {"op" "open-window" "title" "Two" "frame" [10 20 300 200]} (dissoc op "token")))
        (is (re-matches #"i1\..+" token) "the window token routes to the same instance")
        (is (= [10 20 300 200] (c/window-frame win)))
        (is (= "Two" (:title @child)))
        (testing "only the opener's identity claims it, once"
          (is (= child (session/claim-window token :me)))
          (is (nil? (session/claim-window token :me))))))))

(deftest window-claim-by-stranger
  (let [opener (connected #{"windows"})
        sent (atom [])]
    (capturing sent
      (let [win (c/open-window! opener {:view (fn [_ _] [:panel {}])})
            token (get (first (ops-to sent opener)) "token")]
        (is (nil? (session/claim-window token :someone-else)))
        (is (not (session/alive? (c/window-session win))))
        (is (empty? (:windows @opener)))))))

(deftest window-frame-and-close
  (let [opener (connected #{"windows"})
        sent (atom [])]
    (capturing sent
      (let [win (c/open-window! opener {:view (fn [_ _] [:panel {}])})
            child (c/window-session win)
            token (get (first (ops-to sent opener)) "token")]
        (c/on-window-frame! win (fn [s x y w h] (assoc s :frame [x y w h])))
        (c/on-window-close! win (fn [s] (assoc s :closed true)))
        (dispatch! child {"id" 0 "ev" "frame" "value" {"x" 5 "y" 6 "w" 700.0 "h" 500}})
        (is (= [5 6 700 500] (:frame (c/state opener)) (c/window-frame win)))
        (testing "a frame set before the window mounts rides its mount"
          (c/set-window-frame! win 1 2 3 4)
          (swap! child assoc :channel :ch :tree {:id 1 :type "panel" :props {} :kids []})
          (#'caution.session/send-mount! child)
          (is (= [1 2 3 4] (get (second (last @sent)) "frame")))
          (#'caution.session/send-mount! child)
          (is (not (contains? (second (last @sent)) "frame"))))
        (testing "once mounted it is a frame op"
          (c/set-window-frame! win 9 9 90 90)
          (is (= {"op" "frame" "frame" [9 9 90 90]} (last (ops-to sent child)))))
        (testing "the client closing the window ends its session and tells the opener"
          (dispatch! opener {"id" 0 "ev" "window-closed" "value" token})
          (is (= {"op" "window" "value" "quit"} (last (ops-to sent child))))
          (is (not (session/alive? child)))
          (is (empty? (:windows @opener)))
          (is (:closed (c/state opener))))))))

(deftest opener-close-ends-windows
  (let [opener (connected #{"windows"})
        sent (atom [])]
    (capturing sent
      (let [win (c/open-window! opener {:view (fn [_ _] [:panel {}])})]
        (c/close-session! opener)
        (is (not (session/alive? (c/window-session win))))))))
