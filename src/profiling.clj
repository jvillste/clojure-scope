(ns profiling
  "REPL helpers for profiling clojure-scope with clj-async-profiler.

  Start a REPL with the :prof alias, for example:

    clojure -M:prof

  Then load this namespace and start the profiler UI:

    (require 'profiling)
    (profiling/serve-profiler-ui!)
    (profiling/start-app!)

  Pan the graph, then stop the profile:

    (profiling/start-profiling!)
    ;; pan the graph for a while
    (profiling/stop-profiling!)

  The flamegraph is written under clj-async-profiler's results directory and
  is also listed in the profiler UI."
  (:require
   [clj-async-profiler.core :as async-profiler]
   [clojure-scope.dependency-graph :as dependency-graph]))

(def default-profiler-port
  "The port of the clj-async-profiler web UI."
  8080)

(def default-sampling-interval-nanoseconds
  "A 0.2 ms sampling interval, which is fine enough for short panning tests."
  200000)

(defn start-app!
  "Starts the clojure-scope spring view application."
  []
  (dependency-graph/start)
  :application-started)

(defn serve-profiler-ui!
  "Starts the clj-async-profiler web UI and returns its URL."
  ([] (serve-profiler-ui! default-profiler-port))
  ([port]
   (async-profiler/serve-ui port)
   (str "http://localhost:" port)))

(defn start-profiling!
  "Starts sampling the current process. Options are passed to
  clj-async-profiler.core/start. The default interval is shorter than the
  profiler's one millisecond default so that a short panning test gets enough
  samples."
  ([] (start-profiling! {}))
  ([options]
   (async-profiler/start (merge {:interval default-sampling-interval-nanoseconds}
                                options))
   :profiling-started))

(defn stop-profiling!
  "Stops sampling and generates a flamegraph. Returns its file name. Options
  are passed to clj-async-profiler.core/stop, for example :title."
  ([] (stop-profiling! {}))
  ([options]
   (async-profiler/stop (merge {:title "clojure-scope"}
                               options))))

(defn profile-panning!
  "Starts a CPU profile and reminds you to pan the graph. Call
  stop-profiling! when the panning test is done."
  []
  (start-profiling! {:event :cpu})
  :pan-the-graph-then-call-stop-profiling!)

(defn profile-panning-with-wall-clock!
  "Starts a profile that also sees waiting and locking time. Call
  stop-profiling! when the panning test is done."
  []
  (start-profiling! {:event :wall})
  :pan-the-graph-then-call-stop-profiling!)
