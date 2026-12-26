(ns caution.video-test
  (:require [caution.core :as c]
            [caution.session :as session]
            [caution.video :as video]
            [caution.wire :as w]
            [clojure.test :refer [deftest is testing]]
            [org.httpkit.server :as hk])
  (:import [java.net ServerSocket]))

(defn- props [hiccup] (:props (w/normalize hiccup)))

(deftest video-props
  (let [p (props [:video {:src "/clip.mp4" :controls true :fit :cover :loop true :muted true
                          :volume 1.5 :poster "/poster.png" :radius 8 :playing true
                          :on-ready identity :on-time identity :on-ended identity :on-error identity}])]
    (is (= {"src" "/clip.mp4" "controls" true "fit" "cover" "loop" true "muted" true "volume" 1
            "poster" "/poster.png" "radius" 8 "playing" true
            "on" ["ended" "error" "muted" "playing" "ready" "time"]}
           p)))
  (testing "playing and muted are always subscribed, so the client's changes echo back"
    (is (= ["muted" "playing"] (get (props [:video {:src "/a.mp4"}]) "on"))))
  (testing "a fit that is not contain, cover or fill is refused"
    (is (thrown? clojure.lang.ExceptionInfo (props [:video {:src "/a.mp4" :fit :stretch}])))))

(deftest video-proxy
  (let [p (props [:video {:src "https://cdn.example/a.mp4" :headers {"X-Api-Key" "k" "Empty" ""}}])]
    (is (re-matches #"/caution/video/[0-9a-f]{32}" (get p "proxy")))
    (is (= (get p "proxy") (get (props [:video {:src "https://cdn.example/a.mp4" :headers {"X-Api-Key" "k"}}]) "proxy")))
    (is (not= (get p "proxy") (get (props [:video {:src "https://cdn.example/b.mp4"}]) "proxy")))
    (is (not (contains? p "headers")) "a client without videoheaders never sees them"))
  (testing "a client with videoheaders gets the header names as written"
    (binding [w/*caps* #{"videoheaders"}]
      (is (= {"X-Api-Key" "k"} (get (props [:video {:src "/a.mp4" :headers {"X-Api-Key" "k"}}]) "headers")))))
  (is (nil? (get (props [:video {:src "/local.mp4"}]) "proxy"))))

(deftest video-relay
  (let [port (with-open [s (ServerSocket. 0)] (.getLocalPort s))
        seen (atom nil)
        stop (hk/run-server (fn [req]
                              (reset! seen (:headers req))
                              {:status 206 :headers {"Content-Type" "video/mp4" "Content-Range" "bytes 0-2/10"
                                                     "X-Other" "dropped"}
                               :body "abc"})
                            {:port port :legacy-return-value? false})]
    (try
      (let [path (video/route! (str "http://localhost:" port "/v.mp4") {"Authorization" "Bearer t"})
            resp (video/relay-handler {:uri path :request-method :get :headers {"range" "bytes=0-2"}})]
        (is (= 206 (:status resp)))
        (is (= {"content-type" "video/mp4" "content-range" "bytes 0-2/10" "content-length" "3"} (:headers resp)))
        (is (= "abc" (slurp (:body resp))))
        (is (= ["Bearer t" "bytes=0-2" "identity"] (map @seen ["authorization" "range" "accept-encoding"])))
        (is (= 405 (:status (video/relay-handler {:uri path :request-method :post :headers {}})))))
      (is (= 404 (:status (video/relay-handler {:uri "/caution/video/nope" :request-method :get :headers {}}))))
      (finally (hk/server-stop! stop)))))

(deftest video-events
  (let [!state (atom {})
        tree (:tree (caution.diff/reconcile
                     nil
                     (w/normalize [:video {:key :clip :src "/a.mp4" :playing true
                                           :on-ready (fn [s v] (assoc s :ready v))
                                           :on-time (fn [s t] (assoc s :t t))
                                           :on-ended (fn [s] (assoc s :ended true))
                                           :on-error (fn [s m] (assoc s :error m))
                                           :on-playing (fn [s p] (assoc s :playing p))}])
                     1))
        sess (atom {:sid 0 :tree tree :index (w/index-tree tree) :!state !state})
        dispatch! #(#'caution.session/dispatch! sess {"id" 1 "ev" %1 "value" %2})]
    (dispatch! "ready" {"duration" 12.5 "width" 640 "height" 360})
    (dispatch! "time" 3.25)
    (dispatch! "ended" nil)
    (dispatch! "error" "decode failed")
    (dispatch! "playing" false)
    (is (= {:ready {"duration" 12.5 "width" 640 "height" 360} :t 3.25 :ended true
            :error "decode failed" :playing false}
           @!state))
    (dispatch! "muted" true)
    (is (= {"playing" false "muted" true} (get-in @sess [:echoes 1]))
        "the next render does not patch the client's own changes back")
    (testing "seek is a command to the keyed node"
      (is (= [{"op" "cmd" "id" 1 "cmd" "seek" "value" "12.5"}
              {"op" "cmd" "id" 1 "cmd" "seek" "value" "3"}]
             (#'caution.session/cmd-ops tree (w/index-tree tree)
                                        (:caution.core/cmds (-> {} (c/seek :clip 12.5) (c/seek :clip 3.0)))))))
    (is (thrown? clojure.lang.ExceptionInfo (c/seek {} :clip ##NaN)))))
