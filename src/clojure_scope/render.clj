(ns clojure-scope.render
  "Render a fungl scene graph to PNG files without opening a Swing window.

  This is for inspecting the UI headlessly, for example when the graph is
  animated by a native clodin simulation and the result has to be checked on
  a machine without a display."
  (:require
   [clojure.java.io :as io]
   [clojure-scope.dependency-graph :as dependency-graph]
   [flow-gl.gui.scene-graph :as scene-graph]
   [flow-gl.gui.visuals :as visuals]
   [fungl.application :as application]
   [fungl.node-image-cache :as node-image-cache]
   [fungl.renderer :as renderer]
   [fungl.swing.root-renderer :as swing-root-renderer])
  (:import
   (java.awt Color)
   (java.awt.image BufferedImage)
   (javax.imageio ImageIO)))

(def ^:private text-node-type :flow-gl.gui.visuals/text-area)

(defn- text-node?
  [node]
  (= (:type node) text-node-type))

(defn settled?
  "True when the scene graph contains the text labels that the spring view
  adds after the simulation has settled."
  [scene-graph]
  (boolean (some text-node? (scene-graph/flatten scene-graph))))

(defn render-scene-graph
  "Draws a layouted scene graph into a new RGB BufferedImage. This follows
  the same steps as fungl.application/render! for the Swing backend."
  [scene-graph width height & [{:keys [previous-scene-graph]}]]
  (let [image (BufferedImage. width height BufferedImage/TYPE_INT_RGB)
        graphics (.createGraphics image)]
    (try
      (.setColor graphics Color/BLACK)
      (.fillRect graphics 0 0 width height)
      (let [rendered-scene-graph
            (node-image-cache/render-recurring-nodes-to-images
             visuals/nodes-to-buffered-image-node
             previous-scene-graph
             scene-graph)
            rendered-scene-graph (renderer/apply-renderers! graphics
                                                            rendered-scene-graph)]
        (->> (scene-graph/scene-graph-nodes-in-view rendered-scene-graph width height)
             (filter :draw-function)
             (swing-root-renderer/render-nodes graphics)))
      (finally
        (.dispose graphics)))
    image))

(defn- write-image!
  [^BufferedImage image file]
  (io/make-parents file)
  (ImageIO/write image "png" file))

(defn render-view!
  "Renders root-view frame by frame and writes the frames as PNG files.

  Options:
    :output-directory      where to write the PNGs, default target/render
    :width :height         image size, default 1000 x 1000
    :frame-interval-ms     delay between frames, default 16
    :max-frames            hard frame limit, default 600
    :settle-frame-count    frames to render after the labels appear, default 4
    :frame-stride          write every Nth frame, default 1
    :on-frame              optional function called with [frame-index image settled?]

  Returns the output directory."
  [root-view & [{:keys [output-directory width height frame-interval-ms
                        max-frames settle-frame-count frame-stride on-frame]
                 :or {output-directory "target/render"
                      width 1000
                      height 1000
                      frame-interval-ms 16
                      max-frames 600
                      settle-frame-count 4
                      frame-stride 1}}]]
  (let [directory (io/file output-directory)
        root-view-call [root-view]]
    (with-bindings (application/create-bindings-without-window root-view-call)
      (swap! application/application-loop-state-atom
             assoc :window-width width :window-height height)
      (let [previous-scene-graph (atom nil)]
        (loop [frame-index 0
               frames-after-settle 0]
          (let [scene (application/create-scene-graph root-view-call)
                image (render-scene-graph scene width height
                                          {:previous-scene-graph @previous-scene-graph})
                settled (settled? scene)]
            (when (or settled
                      (zero? (mod frame-index frame-stride)))
              (write-image! image
                            (io/file directory
                                     (format "frame-%04d%s.png"
                                             frame-index
                                             (if settled "-settled" "")))))
            (when on-frame
              (on-frame frame-index image settled))
            (reset! previous-scene-graph scene)
            (println (format "frame %04d %s" frame-index (if settled "settled" "animating")))
            (cond
              (>= frames-after-settle settle-frame-count)
              (do (println "done:" (.getAbsolutePath directory))
                  (.getAbsolutePath directory))

              (>= frame-index max-frames)
              (do (println "stopped at max frames:" max-frames)
                  (.getAbsolutePath directory))

              :else
              (do
                (Thread/sleep (long frame-interval-ms))
                (recur (inc frame-index)
                       (if settled (inc frames-after-settle) 0))))))))))

(defn- small-graph-view
  []
  [dependency-graph/spring-view
   [{:dependent ["example" "a"] :dependency ["example" "b"]}
    {:dependent ["example" "b"] :dependency ["example" "c"]}
    {:dependent ["example" "c"] :dependency ["example" "a"]}]])

(defn -main
  [& [mode output-directory]]
  (let [root-view (case (or mode "demo")
                    "demo" #'dependency-graph/spring-view-demo
                    "small" #'small-graph-view
                    (throw (ex-info (str "Unknown render mode: " mode
                                         ". Use demo or small.")
                                    {:mode mode})))]
    (render-view! root-view
                  {:output-directory (or output-directory "target/render")})))
