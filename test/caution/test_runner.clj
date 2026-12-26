(ns caution.test-runner
  (:require [caution.diff-test]
            [caution.filedrop-test]
            [caution.server-test]
            [caution.session-test]
            [caution.font-test]
            [caution.video-test]
            [caution.window-test]
            [caution.zoom-test]
            [clojure.test :as t]))

(defn -main [& _]
  (let [{:keys [fail error]} (t/run-tests 'caution.diff-test 'caution.filedrop-test 'caution.server-test
                                           'caution.session-test 'caution.font-test 'caution.video-test
                                           'caution.window-test 'caution.zoom-test)]
    (System/exit (if (zero? (+ fail error)) 0 1))))
