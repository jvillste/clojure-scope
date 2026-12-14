(ns clojure-scope.async-renderer
  "Renders a scene graph into an image in a background thread and renders the
  image instead of the scene graph when the image is ready. The scene graph
  stays in the layout, so its event handlers keep working, but the main thread
  does not have to render it. This keeps for example zooming smooth when the
  scene graph contains text."
  (:require
   [clojure.test :refer [deftest is testing]]
   [flow-gl.gui.scene-graph :as scene-graph]
   [flow-gl.gui.visuals :as visuals]
   [fungl.application :as application]
   [fungl.callable :as callable]
   [fungl.dependable-atom :as dependable-atom]
   [fungl.development-tools-state :as development-tools-state])
  (:import
   (java.util.concurrent Executors ThreadFactory)))

(def ^:private renderer-count
  (.availableProcessors (Runtime/getRuntime)))

(defonce ^:private renderers
  (Executors/newFixedThreadPool
   renderer-count
   (reify ThreadFactory
     (newThread [_ runnable]
       (doto (Thread. ^Runnable runnable "async-renderer")
         (.setDaemon true))))))

(defn- initialize-state
  []
  {:content nil
   :image nil
   :x 0
   :y 0
   :rendering? false})

(defn- content-identity
  "Returns the node whose identity tells whether the content of the image has
  changed. The view compiler returns the same node object while the content
  stays the same, and placing a node keeps the unplaced node in :unplaced-node."
  [node]
  (or (:unplaced-node node) node))

(deftest test-content-identity
  (let [node {:type :content}]
    (testing "returns the node itself when it has not been placed"
      (is (identical? node (content-identity node))))
    (testing "returns the unplaced node of a placed node"
      (is (identical? node (content-identity {:x 10 :y 20 :unplaced-node node}))))))

(defn- render-to-image
  "Renders the drawable leaf nodes of the given laid out node into an image.
  Returns a map with the image and the position of the image relative to the
  node, or nil when there is nothing to render."
  [node]
  (let [leaf-nodes (filter :draw-function
                           (scene-graph/leaf-nodes node))]
    (when (seq leaf-nodes)
      (let [bounding-box (scene-graph/bounding-box leaf-nodes)]
        (when (and (pos? (double (:width bounding-box)))
                   (pos? (double (:height bounding-box))))
          {:image (visuals/render-to-buffered-image
                   (:width bounding-box)
                   (:height bounding-box)
                   (visuals/transpose-nodes-to-bounding-box bounding-box leaf-nodes))
           :x (- (:x bounding-box)
                 (or (:x node) 0))
           :y (- (:y bounding-box)
                 (or (:y node) 0))})))))

(deftest test-render-to-image
  (with-bindings (development-tools-state/state-bindings)
    (let [node {:type :test
                :x 100
                :y 50
                :children [(assoc (visuals/rectangle [1.0 1.0 1.0 1.0] 0 0)
                                  :x 10
                                  :y 5
                                  :width 30
                                  :height 20)]}
          {:keys [image x y]} (render-to-image node)]
      (is (= 30 (.getWidth ^java.awt.image.BufferedImage image)))
      (is (= 20 (.getHeight ^java.awt.image.BufferedImage image)))
      (is (= 10 x))
      (is (= 5 y)))))

(deftest test-render-to-image-returns-nil-for-an-empty-node
  (is (nil? (render-to-image {:type :empty :x 0 :y 0}))))

(defn- redraw-request
  "Returns a function that asks the application to render a new frame, or nil
  when the application is not running with a window. The application event loop
  waits for events, so it has to be woken up when a background rendering is
  ready."
  []
  (when (and (bound? #'application/application-loop-state-atom)
             (:window @application/application-loop-state-atom))
    (let [event-channel (application/event-channel)]
      (fn []
        (application/redraw! event-channel)))))

(defn- start-rendering!
  "Starts rendering the given node into an image in a background thread unless
  a rendering for the same content is already running. Calls request-redraw
  when the rendering is done so that the application renders a new frame."
  [state-atom content node render-function request-redraw]
  (let [start? (volatile! false)]
    (swap! state-atom
           (fn [state]
             (if (and (identical? content (:content state))
                      (:rendering? state))
               state
               (do
                 (vreset! start? true)
                 (assoc (initialize-state)
                        :content content
                        :rendering? true)))))
    (when @start?
      (.execute ^java.util.concurrent.ExecutorService renderers
                ^Runnable
                (fn []
                  ;; The renderer writes to the development tools rendering log.
                  ;; The background renders get their own log so that the
                  ;; dynamic binding of the main thread is not needed and the
                  ;; rendering log of the application stays about the main
                  ;; thread.
                  (with-bindings {#'development-tools-state/state-atom
                                  (atom {:show-development-tools? false})}
                    (try
                      (let [rendered (render-function node)]
                        (swap! state-atom
                               (fn [state]
                                 (if (identical? content (:content state))
                                   (merge state
                                          {:image (:image rendered)
                                           :x (:x rendered)
                                           :y (:y rendered)
                                           :rendering? false})
                                   state))))
                      (catch Throwable throwable
                        (println "async image rendering failed:" throwable)
                        (swap! state-atom
                               (fn [state]
                                 (if (identical? content (:content state))
                                   (assoc state :rendering? false)
                                   state))))
                      (finally
                        (when request-redraw
                          (request-redraw))))))))))

(defn- wait-until-rendered
  [state-atom timeout-milliseconds]
  (loop [remaining-milliseconds timeout-milliseconds]
    (if (or (not (:rendering? @state-atom))
            (not (pos? remaining-milliseconds)))
      @state-atom
      (do
        (Thread/sleep 10)
        (recur (- remaining-milliseconds 10))))))

(deftest test-start-rendering-stores-the-image
  (let [state-atom (dependable-atom/atom (initialize-state))
        content {:type :content}
        image :rendered-image]
    (start-rendering! state-atom
                      content
                      {:type :test}
                      (fn [_node]
                        {:image image :x 1 :y 2})
                      nil)
    (is (= {:content content
            :image image
            :x 1
            :y 2
            :rendering? false}
           (wait-until-rendered state-atom 5000)))))

(deftest test-start-rendering-requests-a-redraw-when-the-image-is-ready
  (let [state-atom (dependable-atom/atom (initialize-state))
        redraw-count (atom 0)]
    (start-rendering! state-atom
                      {:type :content}
                      {:type :test}
                      (fn [_node]
                        {:image :image :x 0 :y 0})
                      (fn []
                        (swap! redraw-count inc)))
    (wait-until-rendered state-atom 5000)
    (loop [remaining-milliseconds 5000]
      (when (and (pos? remaining-milliseconds)
                 (zero? @redraw-count))
        (Thread/sleep 10)
        (recur (- remaining-milliseconds 10))))
    (is (= 1 @redraw-count))))

(deftest test-start-rendering-does-not-render-twice-for-the-same-content
  (let [state-atom (dependable-atom/atom (initialize-state))
        content {:type :content}
        render-count (atom 0)]
    (dotimes [_ 10]
      (start-rendering! state-atom
                        content
                        {:type :test}
                        (fn [_node]
                          (swap! render-count inc)
                          {:image :image :x 0 :y 0})
                        nil))
    (wait-until-rendered state-atom 5000)
    (is (= 1 @render-count))
    (is (= :image (:image @state-atom)))))

(defn- render
  "Replaces the children of the node with the rendered image when it is ready
  and with nothing while the image is being rendered."
  [state-atom _graphics node]
  (if-let [image (:rendered-image node)]
    (assoc node :children [(assoc (visuals/image image)
                                  :x (:rendered-image-x node)
                                  :y (:rendered-image-y node))])
    (do
      (when-not (:rendering? node)
        (start-rendering! state-atom (:content node) node render-to-image (redraw-request)))
      (assoc node :children []))))

(defn async-renderer
  "A component that renders the given scene graph into an image in a background
  thread and renders the image when it is ready. The node is rendered empty
  until then. The image is rendered again when the node changes, which is
  detected from the identity of the node: the view compiler returns the same
  node object while the content stays the same. The given node stays in the
  layout, so its event handlers keep working.

  The state atom is read in the view function, so the scene graph changes when
  a rendering starts and when the image is ready. The application renders a
  frame only when the scene graph changes, so without this the image would not
  be drawn until something else changed the scene graph."
  [node]
  (let [state-atom (dependable-atom/atom (initialize-state))]
    (fn [node]
      (let [state @state-atom
            content (content-identity node)
            up-to-date? (identical? content (:content state))]
        {:type ::async-renderer
         :children [node]
         :content content
         :rendered-image (when up-to-date? (:image state))
         :rendered-image-x (:x state)
         :rendered-image-y (:y state)
         :rendering? (and up-to-date? (:rendering? state))
         :render-on-descend? true
         :get-size (fn [node _available-width _available-height]
                     (let [child (first (:children node))]
                       {:width (or (:width child) 0)
                        :height (or (:height child) 0)}))
         :render [render state-atom]}))))

(defn- render-until-image
  "Renders a new node of the component until the render function returns a node
  with children or the timeout expires."
  [view-function content timeout-milliseconds]
  (loop [remaining-milliseconds timeout-milliseconds]
    (let [node (view-function content)
          rendered (callable/call (:render node) nil node)]
      (if (seq (:children rendered))
        rendered
        (when (pos? remaining-milliseconds)
          (Thread/sleep 10)
          (recur (- remaining-milliseconds 10)))))))

(defn- test-node
  []
  {:type :test
   :x 0
   :y 0
   :children [(assoc (visuals/rectangle [1.0 1.0 1.0 1.0] 0 0)
                     :x 0
                     :y 0
                     :width 20
                     :height 10)]})

(deftest test-async-renderer-is-empty-until-the-image-is-ready
  (let [content (test-node)
        view-function (async-renderer content)
        node (view-function content)]
    (testing "renders nothing before the image is ready"
      (is (nil? (:rendered-image node)))
      (is (= [] (:children (callable/call (:render node) nil node)))))
    (testing "renders the image when it is ready"
      (let [rendered (render-until-image view-function content 5000)]
        (is (= 1 (count (:children rendered))))
        (is (= :image (:type (first (:children rendered)))))))
    (testing "keeps the image while the content stays the same"
      (let [node (view-function content)]
        (is (some? (:rendered-image node)))
        (is (= 1 (count (:children (callable/call (:render node) nil node)))))))))

(deftest test-async-renderer-node-changes-when-the-image-is-ready
  (let [content (test-node)
        view-function (async-renderer content)
        before (view-function content)]
    (is (nil? (:rendered-image before)))
    (render-until-image view-function content 5000)
    (let [after (view-function content)]
      (is (some? (:rendered-image after)))
      (is (false? (:rendering? after))))))

(deftest test-async-renderer-renders-again-when-the-content-changes
  (let [content (test-node)
        view-function (async-renderer content)]
    (is (some? (render-until-image view-function content 5000)))
    (testing "a new content renders an empty node until the new image is ready"
      (let [new-content (test-node)
            node (view-function new-content)]
        (is (= [] (:children (callable/call (:render node) nil node))))
        (is (some? (render-until-image view-function new-content 5000)))))))
