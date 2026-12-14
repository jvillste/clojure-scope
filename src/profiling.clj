(ns profiling
  "Rich comment with REPL helpers for profiling clojure-scope with
  clj-async-profiler.

  Start the REPL with the :prof alias so that clj-async-profiler is on the
  classpath:

    clojure -M:prof

  Then evaluate the forms in the comment below one by one."
  (:require
   [clj-async-profiler.core :as clj-async-profiler]
   [clojure-scope.dependency-graph :as dependency-graph]))

(comment

  ;; Open the profiler web UI at http://localhost:8080. The generated
  ;; flamegraphs are also listed there.
  (clj-async-profiler/serve-ui 8080)

  ;; Use a shorter sampling interval than the default 1 ms. This gives enough
  ;; samples for a short panning test.
  (clj-async-profiler/set-default-profiling-options {:interval 200000})

  ;; Start the clojure-scope spring view application.
  (dependency-graph/start)

  ;; Profile CPU time. Pan the graph for 10-20 seconds after this form, then
  ;; evaluate the clj-async-profiler/stop form below.
  (clj-async-profiler/start {:event :cpu})

  ;; If the slowness is in waiting or locking rather than CPU work, use the
  ;; wall clock event instead.
  #_(clj-async-profiler/start {:event :wall})

  ;; Stop the profile and generate a flamegraph. The form returns the path to
  ;; the generated HTML file.
  (clj-async-profiler/stop {:title "pan with filters panel"})

  ;; List the events that this platform supports.
  #_(clj-async-profiler/list-event-types)

  ;; Profile a fixed duration. This is useful for automated experiments, but
  ;; not for manual panning because the form blocks for the whole duration.
  #_(clj-async-profiler/profile-for 10 {:title "ten second profile"}))
