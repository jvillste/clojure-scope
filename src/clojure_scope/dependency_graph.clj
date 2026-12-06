(ns clojure-scope.dependency-graph
  (:require
   [clojure-scope.call-tree :as call-tree]
   [clojure-scope.clodin-spring-layout :as clodin-spring-layout]
   [clojure-scope.core :as clojure-scope]
   [clojure-scope.ui :as ui]
   [clojure.test :refer [deftest is testing]]
   [flow-gl.graphics.font :as font]
   [flow-gl.gui.animation :as animation]
   [flow-gl.gui.path :as path]
   [flow-gl.gui.polygon :as polygon]
   [flow-gl.gui.scene-graph :as scene-graph]
   [flow-gl.gui.visuals :as visuals]
   [fungl.application :as application]
   [fungl.dependable-atom :as dependable-atom]
   [fungl.layout :as layout]
   [fungl.layout.placing :as placing]
   [fungl.layouts :as layouts]
   [fungl.view-compiler :as view-compiler]
   [medley.core :as medley])
  (:import
   (java.awt BasicStroke Color RenderingHints)
   (java.awt.geom Ellipse2D$Double Path2D$Double)
   (java.lang.foreign Arena MemorySegment ValueLayout)))

(defn dependency-chain-depth
  "returns the length of the longest dependency path starting from the given var"
  [dependency-graph var]
  (let [dependencies-by-var (clojure-scope/dependencies-by-var dependency-graph)]
    (letfn [(length-from [current-var visited-vars]
              (let [dependencies (remove visited-vars
                                         (get dependencies-by-var current-var))]
                (if (empty? dependencies)
                  0
                  (apply max
                         (map (fn [dependency-var]
                                (inc (length-from dependency-var
                                                  (conj visited-vars current-var))))
                              dependencies)))))]
      (length-from var #{var}))))

(deftest test-dependency-chain-depth
  (testing "returns the longest chain length in edges"
    (is (= 3
           (dependency-chain-depth [{:dependent ["ns" "a"]
                                     :dependency ["ns" "b"]}
                                    {:dependent ["ns" "b"]
                                     :dependency ["ns" "c"]}
                                    {:dependent ["ns" "b"]
                                     :dependency ["ns" "d"]}
                                    {:dependent ["ns" "d"]
                                     :dependency ["ns" "e"]}]
                                   ["ns" "a"]))))

  (testing "returns zero for vars with no dependencies"
    (is (= 0
           (dependency-chain-depth []
                                   ["ns" "a"]))))

  (testing "ignores cycles when computing the longest simple path"
    (is (= 2
           (dependency-chain-depth [{:dependent ["ns" "a"]
                                     :dependency ["ns" "b"]}
                                    {:dependent ["ns" "b"]
                                     :dependency ["ns" "a"]}
                                    {:dependent ["ns" "b"]
                                     :dependency ["ns" "c"]}]
                                   ["ns" "a"])))))

(defn partition-by-dependency-chain-depth [dependency-graph vars]
  (->> (group-by (partial dependency-chain-depth dependency-graph)
                 vars)
       (sort-by first)
       (map second)))

(deftest test-partition-by-dependency-chain-depth
  (is (= '([["ns" "b"] ["ns" "d"]]
           [["ns" "c"]]
           [["ns" "a"]])
         (partition-by-dependency-chain-depth [{:dependent ["ns" "a"]
                                                :dependency ["ns" "b"]}
                                               {:dependent ["ns" "a"]
                                                :dependency ["ns" "c"]}
                                               {:dependent ["ns" "c"]
                                                :dependency ["ns" "d"]}]
                                              [["ns" "a"]
                                               ["ns" "b"]
                                               ["ns" "c"]
                                               ["ns" "d"]]))))

(defn- line-from-node [from-node to-node]
  "returns a line from the middle of the right edge of from-node
   to the middle of the left edge of to-node"
  [{:x (+ (:x from-node)
          (:width from-node))
    :y (+ (:y from-node)
          (quot (:height from-node)
                2))}
   {:x (:x to-node)
    :y (+ (:y to-node)
          (quot (:height to-node)
                2))}])

(defn dependency-lines
  "returns lines connecting given nodes based on the dependency
  graph. Each line goes from the middle of the right edge of the
  dependent to middle the left edge of the dependency"
  [dependency-graph nodes]
  (let [node-map (medley/index-by :var nodes)]
    (->> dependency-graph
         (keep (fn [{:keys [dependent dependency]}]
                 (when-let [from-node (get node-map dependent)]
                   (when-let [to-node (get node-map dependency)]
                     (line-from-node from-node to-node)))))
         (distinct))))

(deftest test-dependency-lines
  (is (= [[{:x 50 :y 55}
           {:x 100 :y 10}]]
         (dependency-lines [{:dependent ["ns" "a"],
                             :dependency ["ns" "b"]}]

                           [{:width 50
                             ;;:height 10
                             :x 0,
                             :y 50
                             :var ["ns" "a"]}

                            {:width 50
                             ;;:height 20
                             :x 100,
                             :y 0
                             :var ["ns" "b"]}]))))

(defn dependency-graph-to-vars [dependency-graph]
  (->> dependency-graph
       (mapcat (fn [dependency]
                 [(:dependency dependency)
                  (:dependent dependency)]))
       (distinct)))

(comment
  (let [dependency-graph [{:dependent :a1
                           :dependency :c2}
                          {:dependent :b1
                           :dependency :a2}
                          {:dependent :c1
                           :dependency :b2}]]
    (partition-by-dependency-chain-depth dependency-graph
                                         (dependency-graph-to-vars dependency-graph))))

(defn dependency-graph-view [dependency-graph vars]
  (let [scene-graph (layouts/horizontally-2 {:margin 500 :centered false}
                                            (for [vars-in-layer (->> (reverse (take 2 (partition-by-dependency-chain-depth dependency-graph vars)))
                                                                     #_(crossing-minimization/minimize-crossings dependency-graph))]
                                              (layouts/vertically-2 {:margin 5 :fill-width? true}
                                                                    (for [var vars-in-layer]
                                                                      {:node (ui/box (ui/text (second var)))
                                                                       :var var}))))]
    #_(run! prn (map (partial scene-graph/select-node-keys [:x :y :var :width :height])  (filter :var (scene-graph/flatten (layout/layout-scene-graph (view-compiler/compile-view-calls scene-graph)
                                                                                                                                                      Integer/MAX_VALUE
                                                                                                                                                      Integer/MAX_VALUE))))) ;; TODO: remove me

    #_scene-graph
    (layouts/superimpose scene-graph
                         (for [line (dependency-lines dependency-graph
                                                      (filter :var (scene-graph/flatten (layout/layout-scene-graph (view-compiler/compile-view-calls scene-graph)
                                                                                                                   Integer/MAX_VALUE
                                                                                                                   Integer/MAX_VALUE))))]
                           (path/path [1.0 1.0 1.0]
                                      2
                                      line)))))

(declare analysis source-by-var)

(defn demo-view []
  [dependency-graph-view (:dependency-graph analysis) source-by-var])

(defn tagging-view [analysis]
  [dependency-graph-view
   (:dependency-graph analysis)
   (->> (:var-definitions analysis)
        (map clojure-scope/var-definition-to-var))]
  #_(ui/text "foo"))

(comment
  (first (partition-by-dependency-chain-depth (:dependency-graph analysis)
                                              (->> (:var-definitions analysis)
                                                   (map clojure-scope/var-definition-to-var)))))

(def spring-graph-font (font/create-by-name "CourierNewPSMT" 30))

(defn spring-graph-text [string & [{:keys [color]}]]
  (visuals/text-area string (or color [1.0 1.0 1.0]) spring-graph-font))

(defn scale-coordinates [scale {:keys [x y]}]
  {:x (* scale x)
   :y (* scale y)})

(defn arrow-head-coordinates
  "Returns the three points of an arrow head at `to`, pointing from `from` to `to`."
  [{from-x :x from-y :y} {to-x :x to-y :y}]
  (let [delta-x (- to-x from-x)
        delta-y (- to-y from-y)
        distance (Math/hypot delta-x delta-y)
        [unit-x unit-y] (if (zero? distance)
                          [0.0 0.0]
                          [(/ delta-x distance) (/ delta-y distance)])
        perpendicular-x (- unit-y)
        perpendicular-y unit-x
        head-length 25.0
        head-width 10.0
        base-x (- to-x (* head-length unit-x))
        base-y (- to-y (* head-length unit-y))]
    [{:x to-x :y to-y}
     {:x (+ base-x (* head-width perpendicular-x))
      :y (+ base-y (* head-width perpendicular-y))}
     {:x (- base-x (* head-width perpendicular-x))
      :y (- base-y (* head-width perpendicular-y))}]))

(deftest test-arrow-head-coordinates
  (testing "the arrow head tip is at to and the base is behind it"
    (is (= [{:x 20 :y 0}
            {:x 5 :y 7}
            {:x 5 :y -7}]
           (map (fn [coordinate]
                  (update-vals coordinate (fn [value] (Math/round (double value)))))
                (arrow-head-coordinates {:x 0 :y 0} {:x 20 :y 0})))))
  (testing "the arrow head points in the direction of travel"
    (let [[tip left right] (arrow-head-coordinates {:x 0 :y 0} {:x 0 :y 10})]
      (is (= {:x 0 :y 10} tip))
      (is (< (:y left) 10))
      (is (< (:y right) 10)))))

(defn polygon-origin [points]
  {:x (apply min (map :x points))
   :y (apply min (map :y points))})

(defn line-origin [point-1 point-2]
  (polygon-origin [point-1 point-2]))

(defn translate-to-origin [new-origin point]
  {:x (- (:x point)
         (:x new-origin))
   :y (- (:y point)
         (:y new-origin))})

(defn path [color line-width points]
  (let [local-origin (polygon-origin points)]

    (merge (path/path color
                      line-width
                      (map (partial translate-to-origin local-origin)
                           points))
           local-origin)))

(defn polygon [line-color fill-color line-width points]
  (let [local-origin (polygon-origin points)]
    (merge (polygon/polygon line-color
                            fill-color
                            line-width
                            (map (partial translate-to-origin local-origin)
                                 points))
           local-origin)))

(defn arrow [from to]
  {:type :arrow
   :get-size layouts/fit-to-children-get-size
   :children [(path [1.0 1.0 1.0]
                    2
                    [from
                     to])

              (polygon [1.0 1.0 1.0]
                       [1.0 1.0 1.0]
                       2
                       (arrow-head-coordinates from to))]})

(defn spring-view-keyboard-event-handler [state-atom _node event]
  (when (and (= (:type event) :key-pressed)
             (= :meta (:key event)))
    (swap! state-atom assoc :meta-down? true))
  (when (and (= (:type event) :key-released)
             (= :meta (:key event)))
    (swap! state-atom assoc :meta-down? false)))

(declare anchored-zoom zoom-factor)

(defn- wheel-zoom-multiplier
  [event]
  (let [precise (:precise-wheel-rotation event)
        amount (- (if (and precise (not (zero? (double precise))))
                    precise
                    (or (:wheel-rotation event) 0.0)))]
    (Math/pow zoom-factor (double amount))))

(deftest test-wheel-zoom-multiplier
  (is (< 1.0 (wheel-zoom-multiplier {:precise-wheel-rotation 0.5})))
  (is (< (wheel-zoom-multiplier {:precise-wheel-rotation 0.5})
         (wheel-zoom-multiplier {:precise-wheel-rotation 1.0})))
  (is (< (wheel-zoom-multiplier {:precise-wheel-rotation -1.0}) 1.0))
  (is (= 1.0 (wheel-zoom-multiplier {:precise-wheel-rotation 0.0})))
  (is (< 1.0 (wheel-zoom-multiplier {:precise-wheel-rotation 0.0 :wheel-rotation 1})))
  (is (< (Math/abs (- (wheel-zoom-multiplier {:wheel-rotation -1})
                      (/ 1.0 zoom-factor)))
         1.0e-9)))

(defn spring-view-mouse-event-handler [state-atom _node event]
  (if (and (= :mouse-wheel-rotated
              (:type event))
           (:meta-down? @state-atom)
           (or (= :going-down
                  (:handling-phase event))
               (= :on-target
                  (:handling-phase event))))
    (let [{:keys [scale positions-array node-count canvas-width canvas-height
                  scroll-state-atom]} @state-atom
          scroll @scroll-state-atom
          zoom-multiplier (wheel-zoom-multiplier event)
          [new-scale new-scroll-x new-scroll-y]
          (anchored-zoom scale zoom-multiplier (:x event) (:y event)
                         (:x scroll) (:y scroll)
                         canvas-width canvas-height positions-array node-count)]
      (swap! scroll-state-atom assoc :x new-scroll-x :y new-scroll-y)
      (swap! state-atom assoc :scale new-scale)
      :stop)
    event))

;;; ---------------------------------------------------------------------------
;;; Native spring animation
;;; ---------------------------------------------------------------------------

(def ^:private graph-canvas-width 1000)
(def ^:private graph-canvas-height 1000)
(def ^:private graph-content-width 100000)
(def ^:private graph-content-height 100000)
(def ^:private graph-content-offset-x (/ (- graph-content-width graph-canvas-width) 2.0))
(def ^:private graph-content-offset-y (/ (- graph-content-height graph-canvas-height) 2.0))
(def ^:private zoom-factor 1.1)
(def ^:private minimum-zoom 0.1)
(def ^:private maximum-zoom 100.0)

(def ^:private view-cull-margin
  120.0)

(defn- point-in-view?
  [x y scroll-x scroll-y viewport-width viewport-height margin]
  (let [window-x (+ x scroll-x)
        window-y (+ y scroll-y)]
    (and (<= (- margin) window-x (+ viewport-width margin))
         (<= (- margin) window-y (+ viewport-height margin)))))

(defn- segment-in-view?
  [x1 y1 x2 y2 scroll-x scroll-y viewport-width viewport-height margin]
  (let [window-x1 (+ x1 scroll-x)
        window-x2 (+ x2 scroll-x)
        window-y1 (+ y1 scroll-y)
        window-y2 (+ y2 scroll-y)]
    (and (<= (min window-x1 window-x2) (+ viewport-width margin))
         (>= (max window-x1 window-x2) (- margin))
         (<= (min window-y1 window-y2) (+ viewport-height margin))
         (>= (max window-y1 window-y2) (- margin)))))

(deftest test-point-in-view?
  (is (point-in-view? 9600 9600 -9500 -9500 1000 1000 120))
  (is (not (point-in-view? 20000 500 -9500 -9500 1000 1000 120))))

(deftest test-segment-in-view?
  (is (segment-in-view? 9000 9500 11000 9500 -9500 -9500 1000 1000 120))
  (is (not (segment-in-view? 20000 500 21000 500 -9500 -9500 1000 1000 120))))

(defn- current-viewport-size
  [fallback-width fallback-height]
  (if (bound? #'application/window-size-atom)
    (let [{:keys [width height]} @application/window-size-atom]
      [(or width fallback-width) (or height fallback-height)])
    [fallback-width fallback-height]))

(defn- centered-scroll
  [viewport-width viewport-height]
  {:x (- (/ (double viewport-width) 2.0)
         (+ graph-content-offset-x (/ graph-canvas-width 2.0)))
   :y (- (/ (double viewport-height) 2.0)
         (+ graph-content-offset-y (/ graph-canvas-height 2.0)))})

(def ^:private graph-padding 60.0)
(def ^:private graph-node-distance 50)
(def ^:private simulation-total-iterations 2000)
(def ^:private simulation-chunk-size 25)
(def ^:private simulation-front-buffer-count 3)
(def ^:private animation-wake-up-milliseconds 16)
(def ^:private settled-chunk-count 3)
(def ^:private edge-color (Color. 140 140 155))
(def ^:private node-color (Color. 80 150 255))
(def ^:private selected-node-color (Color. 255 210 80))

(defn- element-count
  [node-count]
  (* 2 (long node-count)))

(defn- copy-positions!
  [^MemorySegment source ^MemorySegment target node-count]
  (MemorySegment/copy source 0 target 0 (* 2 (long node-count) 4)))

(defn- copy-positions-to-array!
  [^MemorySegment source ^floats target node-count]
  (MemorySegment/copy source ValueLayout/JAVA_FLOAT 0 target 0
                      (int (element-count node-count))))

(defn- max-segment-delta
  [^MemorySegment first-segment ^MemorySegment second-segment node-count]
  (loop [element-index 0
         maximum-delta 0.0]
    (if (< element-index (long (element-count node-count)))
      (recur (inc element-index)
             (max maximum-delta
                  (Math/abs (- (double (.getAtIndex first-segment ValueLayout/JAVA_FLOAT element-index))
                               (double (.getAtIndex second-segment ValueLayout/JAVA_FLOAT element-index))))))
      maximum-delta)))

(defn- array-bounds
  "Returns [min-x min-y max-x max-y] for an interleaved [x y ...] float array."
  [^floats positions node-count]
  (if (zero? (long node-count))
    [0.0 0.0 0.0 0.0]
    (let [first-x (double (aget positions 0))
          first-y (double (aget positions 1))]
      (loop [node-index 1
             minimum-x first-x
             minimum-y first-y
             maximum-x first-x
             maximum-y first-y]
        (if (< node-index (long node-count))
          (let [x (double (aget positions (int (* 2 node-index))))
                y (double (aget positions (int (inc (* 2 node-index)))))]
            (recur (inc node-index)
                   (min minimum-x x)
                   (min minimum-y y)
                   (max maximum-x x)
                   (max maximum-y y)))
          [minimum-x minimum-y maximum-x maximum-y])))))

(deftest test-array-bounds
  (is (= [0.0 0.0 10.0 10.0]
         (array-bounds (float-array [0.0 0.0 10.0 10.0]) 2)))
  (is (= [0.0 0.0 0.0 0.0]
         (array-bounds (float-array 0) 0))))

(defn- fit-transform
  "Returns [scale translate-x translate-y] mapping world coordinates to
  pixel coordinates with y pointing down, fitting the positions into the
  canvas."
  [width height positions node-count zoom]
  (let [[minimum-x minimum-y maximum-x maximum-y] (array-bounds positions node-count)
        span-x (max 1.0 (- maximum-x minimum-x))
        span-y (max 1.0 (- maximum-y minimum-y))
        available-width (max 1.0 (- (double width) (* 2.0 graph-padding)))
        available-height (max 1.0 (- (double height) (* 2.0 graph-padding)))
        fit-scale (min (/ available-width span-x)
                       (/ available-height span-y))
        scale (* fit-scale (double zoom))
        center-x (/ (+ minimum-x maximum-x) 2.0)
        center-y (/ (+ minimum-y maximum-y) 2.0)]
    [scale
     (- (/ (double width) 2.0) (* center-x scale))
     (+ (/ (double height) 2.0) (* center-y scale))]))

(deftest test-fit-transform
  (testing "centers the positions in the canvas and flips y"
    (let [positions (float-array [0.0 0.0 10.0 10.0])
          [scale translate-x translate-y] (fit-transform 200 100 positions 2 1.0)]
      (is (pos? scale))
      (is (< (Math/abs (- (+ translate-x (* 5.0 scale)) 100.0)) 1.0e-6))
      (is (< (Math/abs (- (- translate-y (* 5.0 scale)) 50.0)) 1.0e-6)))))

(defn- clamp-zoom
  [zoom]
  (max minimum-zoom (min maximum-zoom zoom)))

(defn- anchored-zoom
  [old-scale zoom-multiplier mouse-x mouse-y scroll-x scroll-y
   canvas-width canvas-height positions node-count]
  (let [new-scale (clamp-zoom (* old-scale zoom-multiplier))]
    (if (nil? positions)
      [new-scale scroll-x scroll-y]
      (let [[old-fit old-translate-x old-translate-y]
            (fit-transform canvas-width canvas-height positions node-count old-scale)
            content-x (- (double mouse-x) (double scroll-x))
            content-y (- (double mouse-y) (double scroll-y))
            world-x (/ (- content-x (+ graph-content-offset-x old-translate-x)) old-fit)
            world-y (/ (- (+ graph-content-offset-y old-translate-y) content-y) old-fit)
            [new-fit new-translate-x new-translate-y]
            (fit-transform canvas-width canvas-height positions node-count new-scale)
            new-content-x (+ graph-content-offset-x new-translate-x (* world-x new-fit))
            new-content-y (- (+ graph-content-offset-y new-translate-y) (* world-y new-fit))]
        [new-scale
         (- (double mouse-x) new-content-x)
         (- (double mouse-y) new-content-y)]))))

(deftest test-anchored-zoom
  (testing "keeps the world point under the mouse in place"
    (let [positions (float-array [0.0 0.0 10.0 10.0])
          node-count 2
          old-scale 1.0
          mouse-x 700.0
          mouse-y 320.0
          scroll-x -9000.0
          scroll-y -9200.0
          [new-scale new-scroll-x new-scroll-y]
          (anchored-zoom old-scale 2.0 mouse-x mouse-y scroll-x scroll-y
                         1000 1000 positions node-count)
          [old-fit old-translate-x old-translate-y]
          (fit-transform 1000 1000 positions node-count old-scale)
          content-x (- mouse-x scroll-x)
          content-y (- mouse-y scroll-y)
          world-x (/ (- content-x (+ graph-content-offset-x old-translate-x)) old-fit)
          world-y (/ (- (+ graph-content-offset-y old-translate-y) content-y) old-fit)
          [new-fit new-translate-x new-translate-y]
          (fit-transform 1000 1000 positions node-count new-scale)
          new-content-x (+ graph-content-offset-x new-translate-x (* world-x new-fit))
          new-content-y (- (+ graph-content-offset-y new-translate-y) (* world-y new-fit))]
      (is (< (Math/abs (- mouse-x (+ new-content-x new-scroll-x))) 1.0e-6))
      (is (< (Math/abs (- mouse-y (+ new-content-y new-scroll-y))) 1.0e-6))
      (is (= 2.0 new-scale)))))

(defn- draw-arrow!
  [^Path2D$Double line-path ^Path2D$Double head-path x1 y1 x2 y2]
  (let [delta-x (- x2 x1)
        delta-y (- y2 y1)
        distance (Math/hypot delta-x delta-y)]
    (when (> distance 1.0e-6)
      (let [unit-x (/ delta-x distance)
            unit-y (/ delta-y distance)
            head-length (min 30.0 (* 0.3 distance))
            head-width (* 0.5 head-length)
            base-x (- x2 (* head-length unit-x))
            base-y (- y2 (* head-length unit-y))
            perpendicular-x (- unit-y)
            perpendicular-y unit-x]
        (.moveTo line-path x1 y1)
        (.lineTo line-path x2 y2)
        (.moveTo head-path x2 y2)
        (.lineTo head-path (+ base-x (* head-width perpendicular-x))
                 (+ base-y (* head-width perpendicular-y)))
        (.lineTo head-path (- base-x (* head-width perpendicular-x))
                 (- base-y (* head-width perpendicular-y)))
        (.closePath head-path)))))

(defn- draw-graph!
  [state-atom graphics width height _version zoom]
  (let [{:keys [node-count edges position-array positions-array front-segments front-index selected-index
                canvas-width canvas-height]
         :as state}
        @state-atom
        ^floats positions (or positions-array position-array)
        scroll @(:scroll-state-atom state)
        [viewport-width viewport-height] (current-viewport-size canvas-width canvas-height)]
    (when-not positions-array
      (locking (:position-lock state)
        (copy-positions-to-array! (nth front-segments front-index) position-array node-count)))
    (when (pos? (long node-count))
      (let [[fit-scale fit-translate-x fit-translate-y] (fit-transform canvas-width canvas-height
                                                                       positions node-count zoom)
            scale fit-scale
            translate-x (+ graph-content-offset-x fit-translate-x)
            translate-y (+ graph-content-offset-y fit-translate-y)
            line-path (Path2D$Double.)
            head-path (Path2D$Double.)
            node-shape (Ellipse2D$Double.)
            screen-x (fn [x] (+ (double translate-x) (* (double x) (double scale))))
            screen-y (fn [y] (- (double translate-y) (* (double y) (double scale))))]

        (doseq [[from-index to-index] edges]
          (let [from-x (screen-x (aget positions (int (* 2 from-index))))
                from-y (screen-y (aget positions (int (inc (* 2 from-index)))))
                to-x (screen-x (aget positions (int (* 2 to-index))))
                to-y (screen-y (aget positions (int (inc (* 2 to-index)))))]
            (when (segment-in-view? from-x from-y to-x to-y
                                    (:x scroll) (:y scroll)
                                    viewport-width viewport-height view-cull-margin)
              (draw-arrow! line-path head-path from-x from-y to-x to-y))))
        (let [old-clip (.getClip graphics)]
          (try
            (.clipRect graphics 0 0 (int width) (int height))
            (.setRenderingHint graphics RenderingHints/KEY_ANTIALIASING RenderingHints/VALUE_ANTIALIAS_ON)
            (.setColor graphics edge-color)
            (.setStroke graphics (BasicStroke. 1.5))
            (.draw graphics line-path)
            (.fill graphics head-path)
            (let [node-radius 5.0
                  node-diameter 10.0]
              (.setColor graphics node-color)
              (dotimes [node-index node-count]
                (let [x (screen-x (aget positions (int (* 2 node-index))))
                      y (screen-y (aget positions (int (inc (* 2 node-index)))))]
                  (when (point-in-view? x y (:x scroll) (:y scroll)
                                        viewport-width viewport-height view-cull-margin)
                    (.setFrame node-shape (- x node-radius) (- y node-radius) node-diameter node-diameter)
                    (.fill graphics node-shape))))
              (when (and selected-index (< (long selected-index) (long node-count)))
                (let [x (screen-x (aget positions (int (* 2 selected-index))))
                      y (screen-y (aget positions (int (inc (* 2 selected-index)))))]
                  (when (point-in-view? x y (:x scroll) (:y scroll)
                                        viewport-width viewport-height view-cull-margin)
                    (.setColor graphics selected-node-color)
                    (.setFrame node-shape (- x 8.0) (- y 8.0) 16.0 16.0)
                    (.fill graphics node-shape)))))
            (finally
              (.setClip graphics old-clip))))))))

(declare create-label-node)

(defn- start-simulation!
  [layout state-atom node-distance total-iterations chunk-size settle-threshold]
  (let [^MemorySegment positions (:positions layout)
        node-count (long (:node-count layout))]
    (doto (Thread.
           (fn []
             (try
               (loop [iteration 0
                      small-delta-count 0]
                 (if (or (>= iteration (long total-iterations))
                         (>= small-delta-count settled-chunk-count))
                   (let [positions-array (float-array (int (element-count node-count)))
                         state @state-atom
                         vars (:vars state)
                         label-nodes (mapv (fn [node-index var]
                                             (create-label-node state-atom var node-index
                                                                [1.0 1.0 1.0]))
                                           (range (count vars))
                                           vars)
                         selected-label-nodes (mapv (fn [node-index var]
                                                      (create-label-node state-atom var node-index
                                                                         [1.0 0.82 0.3]))
                                                    (range (count vars))
                                                    vars)]
                     (copy-positions-to-array! positions positions-array node-count)
                     (swap! state-atom
                            (fn [state]
                              (-> state
                                  (assoc :settled? true
                                         :positions-array positions-array
                                         :label-nodes label-nodes
                                         :selected-label-nodes selected-label-nodes)
                                  (update :version inc)))))
                   (let [steps (long (min chunk-size (- total-iterations iteration)))]
                     (clodin-spring-layout/run-simulation-chunk! layout node-distance
                                                                 iteration total-iterations
                                                                 steps)
                     (let [iteration-after (+ iteration steps)
                           state @state-atom
                           previous-index (long (:front-index state))
                           target-index (long (mod (inc previous-index)
                                                   (count (:front-segments state))))
                           target-segment (nth (:front-segments state) target-index)
                           previous-segment (nth (:front-segments state) previous-index)]
                       (locking (:position-lock state)
                         (copy-positions! positions target-segment node-count))
                       (let [delta (max-segment-delta previous-segment target-segment node-count)]
                         (swap! state-atom
                                (fn [state]
                                  (-> state
                                      (assoc :front-index target-index)
                                      (update :version inc))))
                         (recur iteration-after
                                (if (< delta settle-threshold)
                                  (inc small-delta-count)
                                  0)))))))
               (catch Throwable throwable
                 (println "spring layout simulation failed:" throwable)
                 (swap! state-atom assoc :settled? true :simulation-error throwable)))))
      (.setDaemon true)
      (.start))))

(defn- label-mouse-event-handler
  [state-atom var node-index _node event]
  (when (= :mouse-clicked (:type event))
    (swap! state-atom
           (fn [state]
             (-> state
                 (assoc :selected-index node-index
                        :selected-var var)
                 (update :version inc)))))
  event)

(defn- create-label-node
  [state-atom var node-index color]
  (assoc (spring-graph-text (str (last var)) {:color color})
         :mouse-event-handler (fn [node event]
                                (label-mouse-event-handler state-atom var node-index node event))
         :can-gain-focus? true))

(defn- label-layer-make-layout
  [node]
  (update node :children
          (fn [children]
            (mapv (fn [child [x y]]
                    (placing/place-child child x y (:width child) (:height child)))
                  children
                  (:placements node)))))

(defn- graph-content
  [state-atom]
  (let [{:keys [settled? positions-array node-count version scale
                canvas-width canvas-height selected-index
                label-nodes selected-label-nodes]} @state-atom
        ^floats positions positions-array
        graph-node {:type :dependency-graph
                    :cache-image? false
                    :width graph-content-width
                    :height graph-content-height
                    :draw-function (fn [graphics width height node-version node-scale]
                                     (draw-graph! state-atom graphics width height node-version node-scale))
                    :image-function-parameter-keys [:width :height :version :scale]
                    :version version
                    :scale scale
                    :can-gain-focus? true
                    :mouse-event-handler (fn [_node event] event)}]
    (if (and settled? positions-array label-nodes)
      (let [[label-scale translate-x translate-y] (fit-transform canvas-width canvas-height
                                                                 positions-array node-count scale)
            translate-x (+ translate-x graph-content-offset-x)
            translate-y (+ translate-y graph-content-offset-y)
            scroll @(:scroll-state-atom @state-atom)
            [viewport-width viewport-height] (current-viewport-size canvas-width canvas-height)
            placements (mapv (fn [node-index]
                               (let [x (+ (double translate-x)
                                          (* (double (aget positions (int (* 2 node-index))))
                                             (double label-scale)))
                                     y (- (double translate-y)
                                          (* (double (aget positions (int (inc (* 2 node-index)))))
                                             (double label-scale)))]
                                 [(+ x 6.0) (- y 10.0)]))
                             (range node-count))
            visible-label-indices (filter (fn [node-index]
                                            (let [[x y] (nth placements node-index)]
                                              (point-in-view? x y (:x scroll) (:y scroll)
                                                              viewport-width viewport-height
                                                              view-cull-margin)))
                                          (range node-count))
            children (mapv (fn [node-index]
                             (if (and (some? selected-index)
                                      selected-label-nodes
                                      (= node-index selected-index))
                               (nth selected-label-nodes node-index)
                               (nth label-nodes node-index)))
                           visible-label-indices)
            visible-placements (mapv (fn [node-index] (nth placements node-index))
                                     visible-label-indices)
            label-layer {:type :label-layer
                         :cache-image? false
                         :width graph-content-width
                         :height graph-content-height
                         :children children
                         :placements visible-placements
                         :make-layout label-layer-make-layout}]
        (assoc (layouts/superimpose graph-node label-layer)
               :cache-image? false))
      graph-node)))

(defn- spring-scene
  [state-atom]
  {:type :spring-view
   :cache-image? false
   :children [[ui/scroll-pane (graph-content state-atom)
               (:scroll-state-atom @state-atom)]]
   :keyboard-event-handler [spring-view-keyboard-event-handler state-atom]
   :can-gain-focus? true
   :mouse-event-handler [spring-view-mouse-event-handler state-atom]})

(defn spring-view [dependency-graph]
  (let [{:keys [vars layout edges]} (clodin-spring-layout/graph-layout dependency-graph
                                                                       {:node-distance graph-node-distance})
        node-count (long (:node-count layout))
        front-segments (mapv (fn [_]
                               (.allocate ^Arena (:arena layout)
                                          (max 1 (* 2 node-count 4))))
                             (range simulation-front-buffer-count))
        [initial-viewport-width initial-viewport-height] (current-viewport-size graph-canvas-width graph-canvas-height)
        state-atom (dependable-atom/atom
                    {:front-segments front-segments
                     :front-index 0
                     :position-array (float-array (int (element-count node-count)))
                     :positions-array nil
                     :version 0
                     :settled? false
                     :vars vars
                     :edges edges
                     :node-count node-count
                     :scale 1.0
                     :meta-down? false
                     :selected-index nil
                     :selected-var nil
                     :scroll-state-atom (dependable-atom/atom
                                         (centered-scroll initial-viewport-width initial-viewport-height))
                     :last-window-width initial-viewport-width
                     :last-window-height initial-viewport-height
                     :canvas-width graph-canvas-width
                     :canvas-height graph-canvas-height
                     :label-nodes nil
                     :selected-label-nodes nil
                     :position-lock (Object.)})]
    (copy-positions! (:positions layout) (nth front-segments 0) node-count)
    (if (pos? node-count)
      (start-simulation! layout state-atom graph-node-distance
                         simulation-total-iterations simulation-chunk-size
                         (max 0.01 (* 0.001 graph-node-distance)))
      (swap! state-atom assoc
             :settled? true
             :positions-array (float-array 0)))
    (with-meta
      (fn [_dependency-graph]
        (let [{:keys [settled? last-window-width last-window-height scroll-state-atom]} @state-atom
              [viewport-width viewport-height] (current-viewport-size graph-canvas-width graph-canvas-height)]
          (when (and last-window-width
                     (or (not= viewport-width last-window-width)
                         (not= viewport-height last-window-height)))
            (swap! scroll-state-atom
                   (fn [scroll]
                     (-> scroll
                         (update :x + (/ (- (double viewport-width) (double last-window-width)) 2.0))
                         (update :y + (/ (- (double viewport-height) (double last-window-height)) 2.0)))))
            (swap! state-atom assoc
                   :last-window-width viewport-width
                   :last-window-height viewport-height))
          (when-not settled?
            (animation/swap-state! animation/set-wake-up animation-wake-up-milliseconds))
          (spring-scene state-atom)))
      {::state-atom state-atom})))

(defn analyze! []
  (def clj-kondo-analysis (clojure-scope/clj-kondo-analysis "src"
                                                            {:clj-kondo-config {:lint-as {'promesa.core/let 'clojure.core/let}}}))
  (def analysis (clojure-scope/analysis clj-kondo-analysis))

  (def core-analysis (clojure-scope/filter-analysis-by-namespace "clojure-scope.core" analysis))

  (def source-by-var (call-tree/source-code-by-var (into {}
                                                         (map (juxt clojure-scope/var-id identity))
                                                         (:var-definitions clj-kondo-analysis)))))

(defn animation-demo []
  (animation/swap-state! animation/set-wake-up 100)
  (spring-graph-text (str (animation/time!))))

(defn tagging-view-demo []
  [tagging-view analysis])

(defn spring-view-demo []
  (analyze!)
  [spring-view (:dependency-graph core-analysis)])

#_(application/def-start tagging-view-demo)
(application/def-start spring-view-demo)
#_(application/def-start animation-demo)

#_(when (deref mappa/event-channel-atom)
    (clojure.core.async/>!! @mappa/event-channel-atom
                            {:type :reset}))
