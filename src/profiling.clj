(ns profiling
  "Rich comment with REPL helpers for profiling clojure-scope with
  clj-async-profiler.

  Start the REPL with the :prof alias so that clj-async-profiler is on the
  classpath:

    clojure -M:prof

  Then evaluate the forms in the comment below one by one.")

(comment
  ;; Load the profiler and the application namespaces.
  (require '[clj-async-profiler.core :as prof])
  (require '[clojure-scope.dependency-graph :as graph])

  ;; Open the profiler web UI at http://localhost:8080. The generated
  ;; flamegraphs are also listed there.
  (prof/serve-ui 8080)

  ;; Use a shorter sampling interval than the default 1 ms. This gives enough
  ;; samples for a short panning test.
  (prof/set-default-profiling-options {:interval 200000})

  ;; Start the clojure-scope spring view application.
  (graph/start)

  ;; Profile CPU time. Pan the graph for 10-20 seconds after this form, then
  ;; evaluate the prof/stop form below.
  (prof/start {:event :cpu})

  ;; If the slowness is in waiting or locking rather than CPU work, use the
  ;; wall clock event instead.
  #_(prof/start {:event :wall})

  ;; Stop the profile and generate a flamegraph. The form returns the path to
  ;; the generated HTML file.
  (prof/stop {:title "pan with filters panel"})

  ;; List the events that this platform supports.
  #_(prof/list-event-types)

  ;; Profile a fixed duration. This is useful for automated experiments, but
  ;; not for manual panning because the form blocks for the whole duration.
  #_(prof/profile-for 10 {:title "ten second profile"}))
