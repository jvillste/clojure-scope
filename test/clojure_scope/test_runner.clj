(ns clojure-scope.test-runner
  (:require [clojure-scope.call-tree]
            [clojure-scope.chip]
            [clojure-scope.chip-selection]
            [clojure-scope.group-layout]
            [clojure-scope.core-test]
            [clojure-scope.line-region-test]
            [clojure-scope.move-test]
            [clojure-scope.crossing-minimization]
            [clojure-scope.dependency-graph]
            [clojure-scope.namespace-filter]
            [clojure-scope.neighbours]
            [clojure-scope.state]
            [clojure-scope.tag]
            [clojure-scope.text-editor]
            [clojure-scope.async-renderer]
            [clojure-scope.clodin-spring-layout]
            [clojure-scope.core]
            [clojure.test :as test]))

(defn -main [& _]
  (let [{:keys [fail error]} (test/run-tests 'clojure-scope.call-tree
                                             'clojure-scope.chip
                                             'clojure-scope.chip-selection
                                             'clojure-scope.group-layout
                                             'clojure-scope.core-test
                                             'clojure-scope.line-region-test
                                             'clojure-scope.move-test
                                             'clojure-scope.crossing-minimization
                                             'clojure-scope.core
                                             'clojure-scope.dependency-graph
                                             'clojure-scope.namespace-filter
                                             'clojure-scope.neighbours
                                             'clojure-scope.state
                                             'clojure-scope.tag
                                             'clojure-scope.text-editor
                                             'clojure-scope.async-renderer
                                             'clojure-scope.clodin-spring-layout)]
    (when (pos? (+ fail error))
      (System/exit 1))))
