(ns profiling
  "Rich comment with REPL helpers for profiling clojure-scope with
  clj-async-profiler, plus a repeatable headless benchmark of view compilation
  and layout with labels visible.

  Start the REPL with the :prof alias so that clj-async-profiler is on the
  classpath:

    clojure -M:prof

  Then evaluate the forms in the comment below one by one."
  (:require
   [clj-async-profiler.core :as clj-async-profiler]
   [clojure-scope.dependency-graph :as dependency-graph]
   [clojure.java.io :as io]
   [flow-gl.graphics.font :as font]
   [flow-gl.gui.visuals :as visuals]
   [fungl.application :as application]
   [fungl.cache :as cache]
   [fungl.hierarchical-identity-cache :as hierarchical-identity-cache]
   [fungl.layout :as layout]
   [fungl.layouts :as layouts]
   [fungl.parallel :as parallel]
   [fungl.view-compiler :as view-compiler])
  (:import
   (com.sun.management OperatingSystemMXBean)
   (java.lang.management ManagementFactory)
   (java.util.concurrent Executors ForkJoinPool ThreadFactory)))

;;; ---------------------------------------------------------------------------
;;; Repeatable zoom-with-labels benchmark
;;; ---------------------------------------------------------------------------

(defn- process-cpu-nanoseconds
  "The CPU time used by the whole JVM process in nanoseconds."
  []
  (.getProcessCpuTime ^OperatingSystemMXBean
   (ManagementFactory/getOperatingSystemMXBean)))

(defn- benchmark-fonts
  "The fonts of the label lines. A built-in font is used so that the benchmark
  does not enumerate the installed system fonts, which is headless-safe and
  repeatable."
  []
  {:name-line (font/built-in-font {:name :monospaced :size 30})
   :namespace-line (font/built-in-font {:name :monospaced :size 24})})

(defn benchmark-label-node
  "One var label: the name line and the namespace line, like the graph shows
  when the labels are visible and zoomed in."
  [iteration index {:keys [name-line namespace-line]}]
  (layouts/vertically-2
   {}
   (assoc (visuals/static-text (str "defn var-" iteration "-" index " 12/3/9")
                               [1.0 1.0 1.0]
                               name-line
                               10000
                               10000)
          :local-id [:name index])
   (assoc (visuals/static-text "private clojure-scope.dependency-graph"
                               [1.0 1.0 1.0]
                               namespace-line
                               10000
                               10000)
          :local-id [:namespace index])))

(defn benchmark-label-layer
  "A label layer of label-count labels. When cold-labels? is true, the label
  text includes the frame iteration, so every frame compiles a fresh layer
  (the cost of labels first appearing while zooming). When it is false the
  labels are reused and only layout changes between frames (steady state)."
  [iteration label-count fonts cold-labels?]
  (let [index-base (if cold-labels? iteration 0)]
    (apply layouts/vertically-2 {}
           (mapv (fn [index]
                   {:local-id index
                    :node [benchmark-label-node index-base
                           index
                           fonts]})
                 (range label-count)))))

(defn zooming-size
  "The available size of the graph for a frame. Varying it exercises the
  measure and make-layout passes of every frame, like zooming and reshaping
  the window does."
  [frame]
  [(+ 600 (* 200 (mod frame 5)))
   (+ 400 (* 200 (mod (inc frame) 4)))])

(defn run-zoom-frame
  "Compiles and lays out one frame of a zoomed label layer."
  [frame label-count fonts cold-labels?]
  (let [[width height] (zooming-size frame)
        scene (benchmark-label-layer frame label-count fonts cold-labels?)]
    (-> scene
        view-compiler/compile-view-calls
        (layout/layout-scene-graph width height))))

(defn- executor-for
  "A fixed pool of thread-count daemon threads for the parallel workers."
  [thread-count]
  (Executors/newFixedThreadPool
   (max 1 (long thread-count))
   (reify ThreadFactory
     (newThread [_ runnable]
       (doto (Thread. ^Runnable runnable "profiling-parallel")
         (.setDaemon true))))))

(defn- with-thread-config
  "Runs function with a compile cache sharded into thread-count atoms and a
  parallelism config of thread-count worker threads, so each configuration is
  an isolated, fair run."
  [thread-count parallel-implementation function]
  (let [pool (case parallel-implementation
               :chunked (ForkJoinPool. (max 1 (long thread-count)))
               :futures nil)]
    (with-bindings (merge (application/create-event-handling-state)
                          (cache/state-bindings))
      (binding [view-compiler/compile-node-cache-atom
                (hierarchical-identity-cache/create-sharded-cache-atom
                 (max 1 (long thread-count))
                 "profile-compile")
                parallel/maximum-parallel-depth 1
                parallel/*parallel-map-impl*
                (case parallel-implementation
                  :chunked parallel/parallel-map-chunked
                  parallel/parallel-map-futures)
                parallel/*forkjoin-pool* pool
                parallel/*executor*
                (when (= parallel-implementation :futures)
                  (executor-for thread-count))]
        (try
          (function)
          (finally
            (when pool
              (.shutdown ^ForkJoinPool pool))
            (when parallel/*executor*
              (.shutdown ^java.util.concurrent.ExecutorService parallel/*executor*))))))))

(defn run-zoom-benchmark
  "Runs the zoom-with-labels workload with the given worker thread counts and
  prints, for each, the median frame time and the total CPU time (in seconds
  summed over the measured frames).

  A fresh label layer is compiled and laid out every frame so the result is
  deterministic and repeatable. Options:

    :label-count   how many labels (default 600)
    :frames        number of measured frames per thread count (default 21)
    :warmup        frames run before measuring (default 5)
    :thread-counts worker counts to compare (default [1 2 4 8 17])
    :cold-labels?  recompile every label every frame (default true)
    :parallel-implementation  :chunked (ForkJoinPool, default) or :futures
                            (one CompletableFuture per child)."
  [& {:keys [label-count frames warmup thread-counts cold-labels? parallel-implementation]
      :or {label-count 600
           frames 21
           warmup 5
           thread-counts [1 2 4 8 17]
           cold-labels? true
           parallel-implementation :chunked}}]
  (let [fonts (benchmark-fonts)
        measured-frames (take frames (drop warmup (range)))]
    (println (format "zoom-with-labels benchmark: %d labels/frame, %d measured frames, cold-labels? %s"
                     label-count frames cold-labels?))
    (doseq [thread-count thread-counts]
      (with-thread-config
        thread-count
        parallel-implementation
        (fn []
          ;; warm up the JIT and this configuration
          (dotimes [frame warmup]
            (run-zoom-frame frame label-count fonts cold-labels?))
          (let [wall-times (atom [])
                cpu-times (atom [])]
            (doseq [frame measured-frames]
              (let [cpu-start (process-cpu-nanoseconds)
                    wall-start (System/nanoTime)]
                (run-zoom-frame frame label-count fonts cold-labels?)
                (swap! wall-times
                       conj
                       (/ (- (System/nanoTime) wall-start) 1e6))
                (swap! cpu-times
                       conj
                       (/ (- (process-cpu-nanoseconds) cpu-start) 1e6))))
            (let [median-wall (nth (vec (sort @wall-times))
                                   (quot frames 2))
                  total-cpu-seconds (/ (reduce + @cpu-times) 1000)]
              (println (format "  threads %2d : median frame %6.1f ms, total CPU %6.2f s over %d frames"
                               thread-count
                               median-wall
                               total-cpu-seconds
                               frames)))))))))

(comment
  ;; set this before jack in
  ;; (setq cider-clojure-cli-aliases ":prof")
  ;; (setq cider-clojure-cli-aliases nil)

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
  (clj-async-profiler/start {:event :wall})

  (println (clj-async-profiler/stop {:title "zoom with labels"}))

  ;; List the events that this platform supports.
  (clj-async-profiler/list-event-types)

  ;; Profile a fixed duration. This is useful for automated experiments, but
  ;; not for manual panning because the form blocks for the whole duration.
  (clj-async-profiler/profile-for 10 {:title "ten second profile"})

  ;; Repeatable headless benchmark: zoom the graph with labels visible, using
  ;; 1, 2, 4, 8 and 17 worker threads.
  (run-zoom-benchmark)

  (do (clj-async-profiler/start {:event :cpu})
      (run-zoom-benchmark :thread-counts [17] :frames 100)
      (println (clj-async-profiler/stop {:title "zoom-benchmark"})))

  ;; Profile a fixed duration of the same benchmark workload and open the
  ;; flame graph in the browser (http://localhost:8080).
  (clj-async-profiler/profile-for 15 {:title "zoom with labels visible"}))
