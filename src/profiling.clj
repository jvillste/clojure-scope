(ns profiling
  "Rich comment with REPL helpers for profiling clojure-scope with
  clj-async-profiler.

  Start the REPL with the :prof alias so that clj-async-profiler is on the
  classpath:

    clojure -M:prof

  Then evaluate the forms in the comment below one by one."
  (:require
   [clj-async-profiler.core :as clj-async-profiler]
   [clojure-scope.dependency-graph :as dependency-graph]
   [clojure.java.io :as io]))

(comment
  ;; Keep the profiles inside the project instead of /tmp. The property is
  ;; read when clj-async-profiler.core is loaded, so also update the already
  ;; loaded private temp-directory var.
  (let [profiler-directory (str (System/getProperty "user.dir")
                                "/target")]
    (System/setProperty "clj-async-profiler.output-dir"
                        profiler-directory)
    (alter-var-root (ns-resolve 'clj-async-profiler.core
                                'temp-directory)
                    (let [root (io/file profiler-directory "clj-async-profiler")]
                      (.mkdirs (io/file root "results"))
                      (.mkdirs (io/file root "internal"))
                      (constantly root)))
    (clj-async-profiler/set-default-profiling-options {:interval 200000})
    (clj-async-profiler/serve-ui 8080))

  (dependency-graph/start)

  (clj-async-profiler/start {:event :cpu})

  ;; If the slowness is in waiting or locking rather than CPU work, use the
  ;; wall clock event instead.
  #_(clj-async-profiler/start {:event :wall})

  (clj-async-profiler/stop {:title "a test"})

  ;; List the events that this platform supports.
  #_(clj-async-profiler/list-event-types)

  ;; Profile a fixed duration. This is useful for automated experiments, but
  ;; not for manual panning because the form blocks for the whole duration.
  #_(clj-async-profiler/profile-for 10 {:title "ten second profile"}))
