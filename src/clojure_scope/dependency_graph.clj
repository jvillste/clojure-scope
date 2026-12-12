(ns clojure-scope.dependency-graph
  (:require
   [clojure-scope.async-renderer :as async-renderer]
   [clojure-scope.call-tree :as call-tree]
   [clojure-scope.chip :as chip]
   [clojure-scope.clodin-spring-layout :as clodin-spring-layout]
   [clojure-scope.core :as clojure-scope]
   [clojure-scope.group-layout :as group-layout]
   [clojure-scope.namespace-filter :as namespace-filter]
   [clojure-scope.state :as state]
   [clojure-scope.tag :as tag]
   [clojure-scope.ui :as ui]
   [clojure.set :as set]
   [clojure.string :as string]
   [clojure.test :refer [deftest is testing]]
   [flow-gl.graphics.font :as font]
   [flow-gl.gui.animation :as animation]
   [flow-gl.gui.path :as path]
   [flow-gl.gui.polygon :as polygon]
   [flow-gl.gui.scene-graph :as scene-graph]
   [flow-gl.gui.visuals :as visuals]
   [fungl.application :as application]
   [fungl.color :as color]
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

(def ^:private default-font-size 40)
(def ^:private minimum-font-size 10)
(def ^:private maximum-font-size 120)
(def ^:private font-size-step 2)

(def ^:private font-size-atom (atom default-font-size))
(def ^:private fonts-by-size-atom (atom {}))

(def panel-background-color [0.0 0.0 0.0 0.75])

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
                             :height 10
                             :x 0,
                             :y 50
                             :var ["ns" "a"]}

                            {:width 50
                             :height 20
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

(defn- create-font
  "Returns the font of the graph text in the given size. Falls back to a
  built-in monospaced font when the named font is not installed."
  [size]
  (or (font/create-by-name "Arial-Black" #_"CourierNewPSMT" size)
      (font/built-in-font {:name :monospaced
                           :size size})))

(defn- fonts-for-current-size
  "Returns the graph fonts for the current font size. The fonts are cached so
  that the same font objects are used while the size stays the same."
  []
  (let [size (long @font-size-atom)]
    (or (get @fonts-by-size-atom size)
        (let [fonts {:font (create-font size)
                     :small-font (create-font (max 1 (long (* 0.8 (double size)))))
                     :monospaced-font (font/create-by-name "AndaleMono" #_"CourierNewPSMT" size)}]
          (swap! fonts-by-size-atom assoc size fonts)
          fonts))))

(defn spring-graph-font
  "Returns the font of the graph labels."
  []
  (:font (fonts-for-current-size)))

(defn small-spring-graph-font
  "Returns the smaller font used for namespaces, chips and source code."
  []
  (:small-font (fonts-for-current-size)))

(defn- change-font-size!
  "Changes the font size by the given amount within the allowed range and
  updates the view."
  [state-atom amount]
  (reset! font-size-atom
          (max (long minimum-font-size)
               (min (long maximum-font-size)
                    (+ (long @font-size-atom) (long amount)))))
  (swap! state-atom update :version inc))

(deftest test-change-font-size!
  (let [previous-font-size @font-size-atom
        state-atom (dependable-atom/atom {:version 0})]
    (try
      (reset! font-size-atom default-font-size)
      (change-font-size! state-atom font-size-step)
      (is (= (+ default-font-size font-size-step) @font-size-atom))
      (is (= 1 (:version @state-atom)))
      (change-font-size! state-atom -10000)
      (is (= minimum-font-size @font-size-atom))
      (change-font-size! state-atom 10000)
      (is (= maximum-font-size @font-size-atom))
      (finally
        (reset! font-size-atom previous-font-size)))))

(deftest test-spring-graph-fonts-are-cached
  (let [previous-font-size @font-size-atom]
    (try
      (reset! font-size-atom 41)
      (is (identical? (spring-graph-font) (spring-graph-font)))
      (is (identical? (small-spring-graph-font) (small-spring-graph-font)))
      (finally
        (reset! font-size-atom previous-font-size)))))

(defn spring-graph-text [string & [{:keys [color]}]]
  (visuals/text-area string (or color [1.0 1.0 1.0]) (spring-graph-font)))

(defn- var-namespace
  [var]
  (when (vector? var)
    (first var)))

(defn- var-label
  [var]
  (if (vector? var)
    (str (first var) "/" (second var))
    (if (or (keyword? var) (symbol? var))
      (name var)
      (str var))))

(defn- namespace-colors
  "Returns a distinct HSLuv hue for each namespace in vars."
  [vars]
  (let [namespaces (->> vars
                        (keep var-namespace)
                        distinct
                        sort
                        vec)
        namespace-count (count namespaces)]
    (into {}
          (map-indexed (fn [index namespace]
                         [namespace (color/hsluv-to-rgb
                                     (/ (* 360.0 (double index))
                                        (double namespace-count))
                                     0.7
                                     0.55)]))
          namespaces)))

(deftest test-var-label
  (is (= "example.namespace/name" (var-label ["example.namespace" "name"])))
  (is (= "keyword-name" (var-label :keyword-name))))

(deftest test-namespace-colors
  (let [colors (namespace-colors [["example.a" "x"]
                                  ["example.b" "y"]
                                  ["example.a" "z"]])]
    (is (= #{"example.a" "example.b"}
           (set (keys colors))))
    (is (not= (get colors "example.a")
              (get colors "example.b")))
    (is (every? (fn [color-values]
                  (and (= 3 (count color-values))
                       (every? number? color-values)))
                (vals colors)))))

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
        head-length (min 15.0 distance)
        head-width 7.0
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
      (is (< (:y right) 10))))
  (testing "the arrow head does not extend behind the start of a short arrow"
    (let [[_ left right] (arrow-head-coordinates {:x 0 :y 0} {:x 5 :y 0})]
      (is (zero? (:x left)))
      (is (zero? (:x right))))))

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

(declare restart-simulation! clear-selection! apply-group-layout!
         current-group-layout-signature)

(defn spring-view-keyboard-event-handler [state-atom _node event]
  (cond
    (and (= :key-pressed (:type event))
         (= :escape (:key event))
         (not= :descent (:phase event)))
    (do
      (clear-selection! state-atom)
      :stop-propagation)

    (and (= :key-pressed (:type event))
         (= :space (:key event))
         (not (:is-auto-repeat event))
         (not (:handled? event)))
    (do
      (if (:group-layout? @state-atom)
        (apply-group-layout! state-atom
                             (current-group-layout-signature @state-atom))
        (restart-simulation! state-atom))
      event)

    (and (= :key-pressed (:type event))
         (or (:meta? event) (:control? event))
         (contains? #{:minus} (:key event)))
    (do
      (change-font-size! state-atom font-size-step)
      :stop-propagation)

    (and (= :key-pressed (:type event))
         (or (:meta? event) (:control? event))
         (contains? #{:slash} (:key event)))
    (do
      (change-font-size! state-atom (- font-size-step))
      :stop-propagation)

    (and (= :key-pressed (:type event))
         (= :meta (:key event)))
    (do
      (swap! state-atom assoc :meta-down? true)
      event)

    (and (= :key-released (:type event))
         (= :meta (:key event)))
    (do
      (swap! state-atom assoc :meta-down? false)
      event)

    :else
    event))

(deftest test-meta-key-tracking
  (let [state-atom (dependable-atom/atom {:meta-down? false
                                          :version 0})]
    (spring-view-keyboard-event-handler state-atom
                                        nil
                                        {:type :key-pressed
                                         :key :meta})
    (is (:meta-down? @state-atom))
    (spring-view-keyboard-event-handler state-atom
                                        nil
                                        {:type :key-released
                                         :key :meta})
    (is (not (:meta-down? @state-atom)))))

(deftest test-escape-is-not-handled-during-the-descent
  (let [state-atom (dependable-atom/atom {:selected-index 1
                                          :selected-var ["example" "var"]
                                          :version 0})
        escape-event {:type :key-pressed
                      :key :escape}]
    (testing "lets a focused child handle the escape first"
      (is (= (assoc escape-event :phase :descent)
             (spring-view-keyboard-event-handler state-atom
                                                 nil
                                                 (assoc escape-event
                                                        :phase :descent))))
      (is (= 1 (:selected-index @state-atom))))
    (testing "clears the selection when the event is not consumed"
      (is (= :stop-propagation
             (spring-view-keyboard-event-handler state-atom
                                                 nil
                                                 (assoc escape-event
                                                        :phase :ascent))))
      (is (nil? (:selected-index @state-atom))))))

(deftest test-escape-clears-tag-selection
  (let [state-atom (dependable-atom/atom {:selected-index nil
                                          :selected-var nil
                                          :selected-tag-ids #{1 2}
                                          :selection-depth 0
                                          :version 0})]
    (is (= :stop-propagation
           (spring-view-keyboard-event-handler state-atom
                                               nil
                                               {:type :key-pressed
                                                :key :escape})))
    (is (= #{} (tag/selected-tag-ids @state-atom)))))

(deftest test-command-plus-and-minus-change-the-font-size
  (let [previous-font-size @font-size-atom
        state-atom (dependable-atom/atom {:version 0})]
    (try
      (reset! font-size-atom default-font-size)
      (is (= :stop-propagation
             (spring-view-keyboard-event-handler
              state-atom
              nil
              {:type :key-pressed
               :key :minus
               :meta? true})))
      (is (= (+ default-font-size font-size-step) @font-size-atom))
      (is (= :stop-propagation
             (spring-view-keyboard-event-handler
              state-atom
              nil
              {:type :key-pressed
               :key :slash
               :meta? true})))
      (is (= default-font-size @font-size-atom))
      (finally
        (reset! font-size-atom previous-font-size)))))

(deftest test-space-does-not-restart-the-simulation-when-a-child-handled-it
  (let [state-atom (dependable-atom/atom {:simulation-running? true
                                          :layout {:node-count 0}
                                          :version 0})]
    (testing "does not restart when a focused child handled the space"
      (is (= {:type :key-pressed
              :key :space
              :handled? true}
             (spring-view-keyboard-event-handler state-atom
                                                 nil
                                                 {:type :key-pressed
                                                  :key :space
                                                  :handled? true}))))))

(deftest test-space-generates-the-monolithic-layout-without-a-group-selection
  (let [state-atom (dependable-atom/atom
                    {:vars [["example.a" "x"] ["example.b" "y"]]
                     :edges [[0 1]]
                     :tags []
                     :tag-associations {}
                     :node-distance 10
                     :canvas-width 1000
                     :canvas-height 1000
                     :scale 1.0
                     :position-lock (Object.)
                     :simulation-token (Object.)
                     :group-layout? true
                     :version 0})]
    (spring-view-keyboard-event-handler state-atom
                                        nil
                                        {:type :key-pressed
                                         :key :space})
    (is (= [:monolithic] (:group-layout-signature @state-atom)))
    (is (= 4 (count (:positions-array @state-atom))))))

(declare anchored-zoom zoom-factor current-position-array)

(defn- wheel-zoom-multiplier
  [event]
  (let [precise (:precise-wheel-rotation event)
        amount (if (and precise (not (zero? (double precise))))
                 precise
                 (or (:wheel-rotation event) 0.0))]
    (Math/pow zoom-factor (double (- amount)))))

(deftest test-wheel-zoom-multiplier
  (is (< (wheel-zoom-multiplier {:precise-wheel-rotation 0.5}) 1.0))
  (is (> (wheel-zoom-multiplier {:precise-wheel-rotation 0.5})
         (wheel-zoom-multiplier {:precise-wheel-rotation 1.0})))
  (is (> (wheel-zoom-multiplier {:precise-wheel-rotation -1.0}) 1.0))
  (is (= 1.0 (wheel-zoom-multiplier {:precise-wheel-rotation 0.0})))
  (is (< (wheel-zoom-multiplier {:precise-wheel-rotation 0.0 :wheel-rotation 1}) 1.0))
  (is (< (Math/abs (- (wheel-zoom-multiplier {:wheel-rotation -1})
                      zoom-factor))
         1.0e-9)))

(defn spring-view-mouse-event-handler [state-atom _node event]
  (cond
    (and (= :mouse-clicked (:type event))
         (not= :going-down (:handling-phase event)))
    (do
      (clear-selection! state-atom)
      :stop)

    (and (= :mouse-wheel-rotated
            (:type event))
         (:meta-down? @state-atom)
         (or (= :going-down
                (:handling-phase event))
             (= :on-target
                (:handling-phase event))))
    (let [{:keys [scale node-count canvas-width canvas-height
                  scroll-state-atom] :as state} @state-atom
          positions (current-position-array state)
          scroll @scroll-state-atom
          zoom-multiplier (wheel-zoom-multiplier event)
          [new-scale new-scroll-x new-scroll-y]
          (anchored-zoom scale zoom-multiplier (:x event) (:y event)
                         (:x scroll) (:y scroll)
                         canvas-width canvas-height positions node-count)]
      (swap! scroll-state-atom assoc :x new-scroll-x :y new-scroll-y)
      ;; Bump the version even when the zoom is already clamped, so the view
      ;; is rebuilt instead of leaving a stale frame on screen.
      (swap! state-atom (fn [state]
                          (-> state
                              (assoc :scale new-scale)
                              (update :version inc))))
      :stop)

    :else
    event))

;;; ---------------------------------------------------------------------------
;;; Native spring animation
;;; ---------------------------------------------------------------------------

(def ^:private graph-canvas-width 1000)
(def ^:private graph-canvas-height 1000)
(def ^:private zoom-factor 1.1)
(def ^:private minimum-zoom 0.5)
(def ^:private maximum-zoom 200.0)

(def ^:private label-zoom-threshold
  "The zoom level above which the node labels are shown."
  30.0)

(defn- labelled-node-indices
  "Returns the node indices that show a label. The labels are shown when the
  zoom is over label-zoom-threshold."
  [node-count zoom]
  (if (> (double zoom) (double label-zoom-threshold))
    (set (range node-count))
    #{}))

(deftest test-labelled-node-indices
  (is (= #{0 1 2} (labelled-node-indices 3 (* 2.0 label-zoom-threshold))))
  (is (= #{0 1 2} (labelled-node-indices 3 (+ label-zoom-threshold 0.01))))
  (is (= #{} (labelled-node-indices 3 label-zoom-threshold)))
  (is (= #{} (labelled-node-indices 3 0.5)))
  (is (= #{} (labelled-node-indices 0 (* 2.0 label-zoom-threshold)))))

(defn- current-viewport-size
  [fallback-width fallback-height]
  (if (bound? #'application/window-size-atom)
    (let [{:keys [width height]} @application/window-size-atom]
      [(or width fallback-width) (or height fallback-height)])
    [fallback-width fallback-height]))

(defn- centered-scroll
  [viewport-width viewport-height content-width content-height]
  {:x (/ (- (double viewport-width) (double content-width)) 2.0)
   :y (/ (- (double viewport-height) (double content-height)) 2.0)})

(def ^:private graph-padding 60.0)
(def ^:private graph-node-distance 50)
(def ^:private simulation-total-iterations 10000)
(def ^:private simulation-chunk-size 25)
(def ^:private simulation-target-duration-milliseconds 1)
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

(defn- current-position-array
  "Returns the settled positions, or a snapshot of the current animation
  front buffer. The snapshot keeps the content size and the drawing of one
  frame consistent even when the simulation publishes a newer frame."
  [state]
  (or (:positions-array state)
      (let [node-count (long (:node-count state))
            positions (float-array (int (element-count node-count)))]
        (locking (:position-lock state)
          (copy-positions-to-array! (nth (:front-segments state)
                                         (long (:front-index state)))
                                    positions
                                    node-count))
        positions)))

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

(defn- graph-content-transform
  "Returns a map with the screen scale, translation and content size that
  fit the graph positions into exactly the content area, with padding."
  [canvas-width canvas-height positions node-count zoom]
  (let [[minimum-x minimum-y maximum-x maximum-y] (array-bounds positions node-count)
        span-x (max 1.0 (- maximum-x minimum-x))
        span-y (max 1.0 (- maximum-y minimum-y))
        available-width (max 1.0 (- (double canvas-width) (* 2.0 graph-padding)))
        available-height (max 1.0 (- (double canvas-height) (* 2.0 graph-padding)))
        fit-scale (min (/ available-width span-x)
                       (/ available-height span-y))
        scale (* fit-scale (double zoom))
        translate-x (- graph-padding (* minimum-x scale))
        translate-y (+ graph-padding (* maximum-y scale))]
    {:scale scale
     :translate-x translate-x
     :translate-y translate-y
     :width (max 1.0 (+ (* span-x scale) (* 2.0 graph-padding)))
     :height (max 1.0 (+ (* span-y scale) (* 2.0 graph-padding)))}))

(deftest test-graph-content-transform
  (testing "fits the positions into the content and flips y"
    (let [positions (float-array [0.0 0.0 10.0 10.0])
          {:keys [scale translate-x translate-y width height]}
          (graph-content-transform 1000 1000 positions 2 1.0)]
      (is (pos? scale))
      (is (< (Math/abs (- width 1000.0)) 1.0e-6))
      (is (< (Math/abs (- height 1000.0)) 1.0e-6))
      (is (< (Math/abs (- (+ translate-x (* 0.0 scale)) 60.0)) 1.0e-6))
      (is (< (Math/abs (- (- translate-y (* 10.0 scale)) 60.0)) 1.0e-6))))
  (testing "fits the graph again when zoomed"
    (let [positions (float-array [0.0 0.0 10.0 10.0])
          {:keys [width height]} (graph-content-transform 1000 1000 positions 2 2.0)]
      (is (< (Math/abs (- width 1880.0)) 1.0e-6))
      (is (< (Math/abs (- height 1880.0)) 1.0e-6)))))

(defn- clamp-zoom
  [zoom]
  (max minimum-zoom (min maximum-zoom zoom)))

(defn- anchored-zoom
  [old-zoom zoom-multiplier mouse-x mouse-y scroll-x scroll-y
   canvas-width canvas-height positions node-count]
  (let [new-zoom (clamp-zoom (* old-zoom zoom-multiplier))]
    (if (nil? positions)
      [new-zoom scroll-x scroll-y]
      (let [{old-scale :scale old-translate-x :translate-x old-translate-y :translate-y}
            (graph-content-transform canvas-width canvas-height positions node-count old-zoom)
            content-x (- (double mouse-x) (double scroll-x))
            content-y (- (double mouse-y) (double scroll-y))
            world-x (/ (- content-x old-translate-x) old-scale)
            world-y (/ (- old-translate-y content-y) old-scale)
            {new-scale :scale new-translate-x :translate-x new-translate-y :translate-y}
            (graph-content-transform canvas-width canvas-height positions node-count new-zoom)
            new-content-x (+ new-translate-x (* world-x new-scale))
            new-content-y (- new-translate-y (* world-y new-scale))]
        [new-zoom
         (- (double mouse-x) new-content-x)
         (- (double mouse-y) new-content-y)]))))

(deftest test-anchored-zoom
  (testing "keeps the world point under the mouse in place"
    (let [positions (float-array [0.0 0.0 10.0 10.0])
          node-count 2
          old-zoom 1.0
          mouse-x 700.0
          mouse-y 320.0
          scroll-x -100.0
          scroll-y -50.0
          [new-zoom new-scroll-x new-scroll-y]
          (anchored-zoom old-zoom 2.0 mouse-x mouse-y scroll-x scroll-y
                         1000 1000 positions node-count)
          {old-scale :scale old-translate-x :translate-x old-translate-y :translate-y}
          (graph-content-transform 1000 1000 positions node-count old-zoom)
          content-x (- mouse-x scroll-x)
          content-y (- mouse-y scroll-y)
          world-x (/ (- content-x old-translate-x) old-scale)
          world-y (/ (- old-translate-y content-y) old-scale)
          {new-scale :scale new-translate-x :translate-x new-translate-y :translate-y}
          (graph-content-transform 1000 1000 positions node-count new-zoom)
          new-content-x (+ new-translate-x (* world-x new-scale))
          new-content-y (- new-translate-y (* world-y new-scale))]
      (is (< (Math/abs (- mouse-x (+ new-content-x new-scroll-x))) 1.0e-6))
      (is (< (Math/abs (- mouse-y (+ new-content-y new-scroll-y))) 1.0e-6))
      (is (= 2.0 new-zoom)))))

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

(defn- visible-node-indices
  "Returns the node indices within max-hop-distance of selected-index. With no
  selection, returns every node."
  [node-count edges selected-index max-hop-distance]
  (if (nil? selected-index)
    (set (range node-count))
    (loop [frontier #{selected-index}
           visited #{selected-index}
           distance 0]
      (if (or (>= distance (or max-hop-distance 0))
              (empty? frontier))
        visited
        (let [next-nodes (into #{}
                               (keep (fn [[from-index to-index]]
                                       (cond
                                         (contains? frontier from-index) to-index
                                         (contains? frontier to-index) from-index))
                                     edges))]
          (recur next-nodes
                 (into visited next-nodes)
                 (inc distance)))))))

(deftest test-visible-node-indices
  (let [edges [[0 1] [1 2] [2 3]]]
    (is (= #{0 1 2 3} (visible-node-indices 4 edges nil 0)))
    (is (= #{0 1} (visible-node-indices 4 edges 0 1)))
    (is (= #{0 1 2} (visible-node-indices 4 edges 0 2)))
    (is (= #{0 1 2 3} (visible-node-indices 4 edges 0 3)))
    (is (= #{0 1 2} (visible-node-indices 4 edges 1 1)))
    (is (= #{1} (visible-node-indices 4 edges 1 0)))))

(defn- visible-node-indices-for-filters
  "Returns the node indices that match the selected tags and namespaces. A
  node is visible when it matches any of the selected tags or namespaces. When
  no filter is selected, returns the nodes around the selected node."
  [state]
  (let [selected-tag-ids (tag/selected-tag-ids state)
        selected-namespaces (namespace-filter/selected-namespaces state)
        tag-filtered-indices (when (seq selected-tag-ids)
                               (tag/tag-var-indices-for-tag-ids (:vars state)
                                                                (:tag-associations state)
                                                                (:tags state)
                                                                selected-tag-ids))
        namespace-filtered-indices (when (seq selected-namespaces)
                                     (namespace-filter/var-indices-for-namespaces
                                      (:vars state)
                                      selected-namespaces))]
    (cond
      (and tag-filtered-indices namespace-filtered-indices)
      (set/union tag-filtered-indices namespace-filtered-indices)

      tag-filtered-indices
      tag-filtered-indices

      namespace-filtered-indices
      namespace-filtered-indices

      :else
      (visible-node-indices (:node-count state)
                            (:edges state)
                            (:selected-index state)
                            (:selection-depth state)))))

(deftest test-visible-node-indices-for-filters
  (let [vars [["example.a" "x"] ["example.a" "y"] ["example.b" "z"]]
        base {:node-count 3
              :edges []
              :vars vars
              :tags [{:id 1 :label "one"}]
              :tag-associations {["example.a" "x"] #{1}
                                 ["example.b" "z"] #{1}}
              :selected-index nil
              :selection-depth 0}]
    (testing "without filters every node is visible"
      (is (= #{0 1 2} (visible-node-indices-for-filters base))))
    (testing "a tag filter"
      (is (= #{0 2}
             (visible-node-indices-for-filters
              (assoc base :selected-tag-ids #{1})))))
    (testing "a namespace filter"
      (is (= #{0 1}
             (visible-node-indices-for-filters
              (assoc base :selected-namespaces #{"example.a"})))))
    (testing "the nodes of the selected tags and namespaces are all visible"
      (is (= #{0 1 2}
             (visible-node-indices-for-filters
              (assoc base
                     :selected-tag-ids #{1}
                     :selected-namespaces #{"example.a"})))))
    (testing "a filter overrides the selection context"
      (is (= #{0 1}
             (visible-node-indices-for-filters
              (assoc base
                     :selected-index 1
                     :selection-depth 0
                     :selected-namespaces #{"example.a"})))))))

(deftest test-visible-node-indices-for-filters-shows-all-selected-groups
  (let [vars [["example.a" "x"] ["example.a" "y"] ["example.b" "z"]]
        base {:node-count 3
              :edges []
              :vars vars
              :tags [{:id 1 :label "first"}
                     {:id 2 :label "second"}]
              :tag-associations {["example.a" "x"] #{1}
                                 ["example.b" "z"] #{2}}
              :selected-index nil
              :selection-depth 0}]
    (testing "several selected tags show the nodes of all of them"
      (is (= #{0 2}
             (visible-node-indices-for-filters
              (assoc base :selected-tag-ids #{1 2})))))
    (testing "selected tags and namespaces all stay visible"
      (is (= #{0 1 2}
             (visible-node-indices-for-filters
              (assoc base
                     :selected-tag-ids #{1 2}
                     :selected-namespaces #{"example.a"})))))))

(defn- visible-edges
  [edges visible-node-indices]
  (filterv (fn [[from-index to-index]]
             (and (contains? visible-node-indices from-index)
                  (contains? visible-node-indices to-index)))
           edges))

(deftest test-visible-edges
  (is (= [[0 1]]
         (visible-edges [[0 1] [1 2] [2 3]] #{0 1})))
  (is (= [] (visible-edges [[0 1]] #{0}))))

(defn- reset-source-scroll!
  [state]
  (when-let [scroll-state-atom (:source-scroll-state-atom state)]
    (reset! scroll-state-atom {:x 0 :y 0})))

(defn- select-node!
  [state-atom node-index var]
  (swap! state-atom
         (fn [state]
           (-> (if (= node-index (:selected-index state))
                 (update state :selection-depth (fnil inc 1))
                 (assoc state :selected-index node-index
                        :selected-var var
                        :selected-tag-id nil
                        :selected-tag-ids #{}
                        :selected-namespace nil
                        :selected-namespaces #{}
                        :selection-depth 1))
               (update :version inc))))
  (reset-source-scroll! @state-atom))

(defn- clear-selection!
  [state-atom]
  (swap! state-atom
         (fn [state]
           (if (or (:selected-index state)
                   (:selected-var state)
                   (seq (tag/selected-tag-ids state))
                   (seq (namespace-filter/selected-namespaces state)))
             (-> state
                 (assoc :selected-index nil
                        :selected-var nil
                        :selected-tag-id nil
                        :selected-tag-ids #{}
                        :selected-namespace nil
                        :selected-namespaces #{}
                        :selection-depth 0)
                 (update :version inc))
             state)))
  (reset-source-scroll! @state-atom))

(def ^:private group-layout-button-color [0.5 0.35 0.65])

(defn- current-group-layout-signature
  "Returns the selected groups that determine the layout. The signature changes
  when the selected namespaces or tags change, so that the layout is then
  generated for the selected groups. Without a group selection the signature
  is [:monolithic]."
  [state]
  (let [selected-namespaces (vec (sort (namespace-filter/selected-namespaces state)))
        selected-tag-ids (vec (sort (tag/selected-tag-ids state)))]
    (if (or (seq selected-namespaces)
            (seq selected-tag-ids))
      [:groups selected-namespaces selected-tag-ids]
      [:monolithic])))

(deftest test-current-group-layout-signature
  (is (= [:groups ["example.a"] []]
         (current-group-layout-signature {:selected-namespaces #{"example.a"}})))
  (is (= [:groups ["example.a" "example.b"] []]
         (current-group-layout-signature
          {:selected-namespaces #{"example.b" "example.a"}})))
  (is (= [:groups [] [3]]
         (current-group-layout-signature {:selected-tag-id 3})))
  (is (= [:groups [] [1 2]]
         (current-group-layout-signature {:selected-tag-ids #{2 1}})))
  (is (= [:groups ["example.a"] [1]]
         (current-group-layout-signature {:selected-namespaces #{"example.a"}
                                          :selected-tag-ids #{1}})))
  (is (= [:monolithic] (current-group-layout-signature {})))
  (is (= [:monolithic]
         (current-group-layout-signature
          {:selected-index 0 :selection-depth 0}))))

(defn- groups-for-state
  "Returns the group of every var. Without a group selection every var belongs
  to the same group, which makes the group layout a monolithic layout."
  [state]
  (let [selected-namespaces (namespace-filter/selected-namespaces state)
        selected-tag-ids (tag/selected-tag-ids state)]
    (cond
      (seq selected-namespaces)
      (group-layout/namespace-groups (:vars state))

      (seq selected-tag-ids)
      (group-layout/tag-groups-for-tag-ids (:vars state)
                                           (:tag-associations state)
                                           (:tags state)
                                           selected-tag-ids)

      :else
      (vec (repeat (count (:vars state)) :monolithic)))))

(deftest test-groups-for-state
  (let [vars [["example.a" "x"] ["example.b" "y"]]]
    (testing "the vars are grouped by namespace when namespaces are selected"
      (is (= ["example.a" "example.b"]
             (groups-for-state {:vars vars
                                :selected-namespaces #{"example.a"}}))))
    (testing "the vars are grouped by tag when a tag is selected"
      (is (= [1 :ungrouped]
             (groups-for-state {:vars vars
                                :tag-associations {["example.a" "x"] #{1}}
                                :tags [{:id 1 :label "one"}]
                                :selected-tag-id 1}))))
    (testing "the vars are grouped by the selected tags"
      (is (= [1 2]
             (groups-for-state {:vars vars
                                :tag-associations {["example.a" "x"] #{1}
                                                   ["example.b" "y"] #{2}}
                                :tags [{:id 1 :label "one"}
                                       {:id 2 :label "two"}]
                                :selected-tag-ids #{1 2}}))))
    (testing "all vars belong to the same group when nothing is selected"
      (is (= [:monolithic :monolithic]
             (groups-for-state {:vars vars}))))
    (testing "an empty graph has no groups"
      (is (= [] (groups-for-state {:vars []}))))))

(defn- interleaved-positions
  [positions]
  (float-array (mapcat identity positions)))

(deftest test-interleaved-positions
  (is (= [1.0 2.0 3.0 4.0]
         (vec (interleaved-positions [[1.0 2.0] [3.0 4.0]]))))
  (is (= [] (vec (interleaved-positions [])))))

(defn- positions-centroid
  "Returns the middle point of the positions."
  [positions]
  (if (empty? positions)
    [0.0 0.0]
    (let [node-count (count positions)]
      [(/ (reduce + (map first positions)) node-count)
       (/ (reduce + (map second positions)) node-count)])))

(deftest test-positions-centroid
  (is (= [2.0 3.0] (positions-centroid [[1.0 1.0] [3.0 5.0]])))
  (is (= [0.0 0.0] (positions-centroid []))))

(defn- layout-node-indices
  "Returns the indices of the nodes that belong to the selected groups. Only
  these nodes are laid out. Without a group selection every node belongs to the
  only group."
  [state]
  (if (or (seq (namespace-filter/selected-namespaces state))
          (seq (tag/selected-tag-ids state)))
    (vec (sort (visible-node-indices-for-filters state)))
    (vec (range (count (:vars state))))))

(deftest test-layout-node-indices
  (let [vars [["example.a" "x"] ["example.b" "y"] ["example.a" "z"]]
        base {:vars vars
              :node-count 3
              :edges []
              :tags [{:id 1 :label "one"}
                     {:id 2 :label "two"}]
              :tag-associations {["example.a" "x"] #{1}
                                 ["example.b" "y"] #{2}}}]
    (testing "every node belongs to the layout without a group selection"
      (is (= [0 1 2] (layout-node-indices base))))
    (testing "only the nodes of the selected namespaces are laid out"
      (is (= [0 2]
             (layout-node-indices
              (assoc base :selected-namespaces #{"example.a"})))))
    (testing "only the nodes of the selected tags are laid out"
      (is (= [0]
             (layout-node-indices
              (assoc base :selected-tag-ids #{1})))))
    (testing "the nodes of all the selected tags are laid out"
      (is (= [0 1]
             (layout-node-indices
              (assoc base :selected-tag-ids #{1 2})))))
    (testing "the nodes of the selected tags and namespaces are laid out"
      (is (= [0 1 2]
             (layout-node-indices
              (assoc base
                     :selected-tag-ids #{1 2}
                     :selected-namespaces #{"example.a"})))))))

(defn- local-edges
  "Returns the edges between the given node indices, with the indices mapped to
  the positions in the node indices vector."
  [edges node-indices]
  (let [local-index-by-node-index (zipmap node-indices (range))]
    (vec (keep (fn [[from-index to-index]]
                 (when (and (contains? local-index-by-node-index from-index)
                            (contains? local-index-by-node-index to-index))
                   [(local-index-by-node-index from-index)
                    (local-index-by-node-index to-index)]))
               edges))))

(deftest test-local-edges
  (is (= [[0 1]] (local-edges [[0 2] [2 1] [3 3]] [2 1])))
  (is (= [] (local-edges [[0 1]] []))))

(def ^:private group-layout-cache-atom (atom {}))

(defn- cached-group-layout-positions
  "Returns the layout of the given nodes in their groups. The layout is
  generated only once for each set of groups, so that laying out the same
  groups again gives the same layout."
  [cache-key node-count edges groups node-distance]
  (or (get @group-layout-cache-atom cache-key)
      (let [positions (group-layout/group-layout-positions node-count
                                                           edges
                                                           groups
                                                           node-distance)]
        (swap! group-layout-cache-atom assoc cache-key positions)
        positions)))

(deftest test-cached-group-layout-positions
  (let [cache-key [:cached-group-layout-test]
        node-count 3
        edges [[0 1]]
        groups [:first :first :second]
        node-distance 10
        positions (cached-group-layout-positions cache-key
                                                 node-count
                                                 edges
                                                 groups
                                                 node-distance)]
    (is (= 3 (count positions)))
    (testing "the same groups get the same layout"
      (is (identical? positions
                      (cached-group-layout-positions cache-key
                                                     node-count
                                                     edges
                                                     groups
                                                     node-distance))))
    (testing "other groups get their own layout"
      (is (not (identical? positions
                           (cached-group-layout-positions [:other-cache-key]
                                                          node-count
                                                          edges
                                                          groups
                                                          node-distance)))))))

(defn- apply-group-layout!
  "Lays the groups selected for the layout out and stores the result as the
  settled positions. Only the nodes of the selected groups are laid out.
  Without a group selection every node is in the same group, which produces
  the regular monolithic layout. The layout of a set of groups is generated
  only once and reused after that. Cancels a running simulation."
  [state-atom signature]
  (let [state @state-atom
        node-count (count (:vars state))
        node-indices (layout-node-indices state)
        groups (groups-for-state state)
        node-groups (mapv groups node-indices)
        positions (cached-group-layout-positions
                   [signature
                    (:node-distance state)
                    node-indices
                    node-groups
                    (hash (:edges state))]
                   (count node-indices)
                   (local-edges (:edges state) node-indices)
                   node-groups
                   (:node-distance state))
        [centroid-x centroid-y] (positions-centroid positions)
        positions-by-node-index (zipmap node-indices positions)
        positions-array (float-array
                         (mapcat (fn [node-index]
                                   (let [[x y] (get positions-by-node-index
                                                    node-index
                                                    [centroid-x centroid-y])]
                                     [x y]))
                                 (range node-count)))
        canvas-width (:canvas-width state)
        canvas-height (:canvas-height state)
        {content-width :width content-height :height}
        (graph-content-transform canvas-width canvas-height
                                 (interleaved-positions positions)
                                 (count node-indices)
                                 (:scale state))]
    (when-let [scroll-state-atom (:scroll-state-atom state)]
      (reset! scroll-state-atom
              (centered-scroll canvas-width canvas-height
                               content-width content-height)))
    (swap! state-atom
           (fn [state]
             (-> state
                 (assoc :positions-array positions-array
                        :group-layout-signature signature
                        :group-layout? true
                        :settled? true
                        :simulation-running? false
                        :simulation-token (Object.))
                 (update :version inc))))))

(deftest test-apply-group-layout!
  (let [state-atom (dependable-atom/atom
                    {:vars [["example.a" "x"] ["example.a" "y"] ["example.b" "z"]]
                     :edges [[0 1] [1 2]]
                     :tags []
                     :tag-associations {}
                     :selected-namespaces #{"example.a"}
                     :node-distance 10
                     :canvas-width 1000
                     :canvas-height 1000
                     :scale 1.0
                     :position-lock (Object.)
                     :simulation-token (Object.)
                     :group-layout? true
                     :version 0})]
    (apply-group-layout! state-atom [:groups ["example.a"] []])
    (let [state @state-atom]
      (is (= 6 (count (:positions-array state))))
      (is (true? (:settled? state)))
      (is (false? (:simulation-running? state)))
      (is (= [:groups ["example.a"] []] (:group-layout-signature state))))))

(deftest test-apply-group-layout-lays-out-only-the-selected-groups
  (let [state-atom (dependable-atom/atom
                    {:vars [["example.a" "x"] ["example.a" "y"] ["example.b" "z"]]
                     :edges [[0 1] [1 2]]
                     :tags []
                     :tag-associations {}
                     :selected-namespaces #{"example.a"}
                     :node-distance 10
                     :canvas-width 1000
                     :canvas-height 1000
                     :scale 1.0
                     :position-lock (Object.)
                     :simulation-token (Object.)
                     :group-layout? true
                     :version 0})]
    (apply-group-layout! state-atom [:groups ["example.a"] []])
    (let [positions (:positions-array @state-atom)
          node-position (fn [node-index]
                          [(aget positions (int (* 2 node-index)))
                           (aget positions (int (inc (* 2 node-index))))])
          [first-x first-y] (node-position 0)
          [second-x second-y] (node-position 1)
          [other-x other-y] (node-position 2)]
      (testing "the nodes of the selected namespace are laid out"
        (is (every? (fn [coordinate]
                      (Double/isFinite (double coordinate)))
                    [first-x first-y second-x second-y])))
      (testing "the node of the unselected namespace sits at the middle of the selected nodes"
        (is (< (Math/abs (- (double other-x)
                            (/ (+ (double first-x) (double second-x)) 2.0)))
               1.0e-4))
        (is (< (Math/abs (- (double other-y)
                            (/ (+ (double first-y) (double second-y)) 2.0)))
               1.0e-4))))))

(deftest test-apply-group-layout-generates-the-monolithic-layout-without-a-group-selection
  (let [state-atom (dependable-atom/atom
                    {:vars [["example.a" "x"] ["example.a" "y"] ["example.b" "z"]]
                     :edges [[0 1] [1 2]]
                     :tags []
                     :tag-associations {}
                     :node-distance 10
                     :canvas-width 1000
                     :canvas-height 1000
                     :scale 1.0
                     :position-lock (Object.)
                     :simulation-token (Object.)
                     :group-layout? true
                     :version 0})]
    (apply-group-layout! state-atom
                         (current-group-layout-signature @state-atom))
    (let [state @state-atom]
      (is (= 6 (count (:positions-array state))))
      (is (every? (fn [coordinate]
                    (Double/isFinite (double coordinate)))
                  (:positions-array state)))
      (is (= [:monolithic] (:group-layout-signature state))))))

(defn- set-group-layout!
  [state-atom enabled?]
  (swap! state-atom
         (fn [state]
           (-> state
               (assoc :group-layout? enabled?
                      :group-layout-signature nil)
               (update :version inc)))))

(deftest test-set-group-layout
  (let [state-atom (dependable-atom/atom {:group-layout? false
                                          :group-layout-signature [:tag 1]
                                          :version 0})]
    (set-group-layout! state-atom true)
    (is (true? (:group-layout? @state-atom)))
    (is (nil? (:group-layout-signature @state-atom)))))

(defn- toggle-group-layout!
  [state-atom]
  (let [enabled? (not (:group-layout? @state-atom))]
    (set-group-layout! state-atom enabled?)
    (when-not enabled?
      (restart-simulation! state-atom))))

(defn- group-layout-button
  [state-atom font]
  (chip/node :group-layout
             group-layout-button-color
             (:group-layout? @state-atom)
             (chip/text "group layout" chip/text-color font)
             (fn [_node event]
               (if (= :mouse-clicked (:type event))
                 (do
                   (toggle-group-layout! state-atom)
                   :stop)
                 event))))

(deftest test-group-layout-button-toggles-the-group-layout
  (let [state-atom (dependable-atom/atom {:group-layout? false
                                          :group-layout-signature nil
                                          :simulation-running? true
                                          :version 0})
        button (group-layout-button state-atom (visuals/default-font))]
    (is (= :stop ((:mouse-event-handler button) button {:type :mouse-clicked})))
    (is (true? (:group-layout? @state-atom)))
    ((:mouse-event-handler button) button {:type :mouse-clicked})
    (is (false? (:group-layout? @state-atom)))))

(defn- node-index-at-event
  [state visible-node-indices event]
  (when (and (number? (:local-x event))
             (number? (:local-y event)))
    (let [positions (current-position-array state)
          {:keys [scale translate-x translate-y]}
          (graph-content-transform (:canvas-width state) (:canvas-height state)
                                   positions (:node-count state) (:scale state))
          hit-radius 10.0]
      (some (fn [node-index]
              (let [x (+ (double translate-x)
                         (* (double (aget positions (int (* 2 node-index)))) scale))
                    y (- (double translate-y)
                         (* (double (aget positions (int (inc (* 2 node-index))))) scale))]
                (when (<= (Math/hypot (- (double (:local-x event)) x)
                                      (- (double (:local-y event)) y))
                          hit-radius)
                  node-index)))
            visible-node-indices))))

(defn- graph-mouse-event-handler
  [state-atom visible-node-indices _node event]
  (when (and (= :mouse-clicked (:type event))
             (not= :going-down (:handling-phase event)))
    (let [state @state-atom
          node-index (node-index-at-event state visible-node-indices event)]
      (if (some? node-index)
        (select-node! state-atom node-index (nth (:vars state) node-index))
        (clear-selection! state-atom))))
  (if (and (= :mouse-clicked (:type event))
           (not= :going-down (:handling-phase event)))
    :stop
    event))

(defn- draw-graph!
  [state-atom ^floats positions visible-node-indices visible-edges
   graphics width height _version zoom]
  (let [{:keys [node-count selected-index canvas-width canvas-height]} @state-atom]
    (when (pos? (long node-count))
      (let [{:keys [scale translate-x translate-y]}
            (graph-content-transform canvas-width canvas-height
                                     positions node-count zoom)
            line-path (Path2D$Double.)
            head-path (Path2D$Double.)
            node-shape (Ellipse2D$Double.)
            screen-x (fn [x] (+ (double translate-x) (* (double x) (double scale))))
            screen-y (fn [y] (- (double translate-y) (* (double y) (double scale))))]

        (doseq [[from-index to-index] visible-edges]
          (draw-arrow! line-path head-path
                       (screen-x (aget positions (int (* 2 from-index))))
                       (screen-y (aget positions (int (inc (* 2 from-index)))))
                       (screen-x (aget positions (int (* 2 to-index))))
                       (screen-y (aget positions (int (inc (* 2 to-index)))))))
        (let [old-clip (.getClip graphics)]
          (try
            (.clipRect graphics 0 0 (int width) (int height))
            (.setRenderingHint graphics RenderingHints/KEY_ANTIALIASING RenderingHints/VALUE_ANTIALIAS_ON)
            (.setColor graphics edge-color)
            (.setStroke graphics (BasicStroke. 1.5))
            (.draw graphics line-path)
            (.fill graphics head-path)
            (let [node-diameter 10.0
                  node-radius (/ node-diameter 2)]
              (.setColor graphics node-color)
              (doseq [node-index visible-node-indices]
                (let [x (screen-x (aget positions (int (* 2 node-index))))
                      y (screen-y (aget positions (int (inc (* 2 node-index)))))]
                  (.setFrame node-shape (- x node-radius) (- y node-radius) node-diameter node-diameter)
                  (.fill graphics node-shape)))
              (when (and selected-index
                         (contains? visible-node-indices selected-index)
                         (< (long selected-index) (long node-count)))
                (let [x (screen-x (aget positions (int (* 2 selected-index))))
                      y (screen-y (aget positions (int (inc (* 2 selected-index)))))]
                  (.setColor graphics selected-node-color)
                  (.setFrame node-shape (- x 8.0) (- y 8.0) 16.0 16.0)
                  (.fill graphics node-shape))))
            (finally
              (.setClip graphics old-clip))))))))

(declare create-label-node)

(defn- start-simulation!
  [layout state-atom node-distance total-iterations chunk-size settle-threshold]
  (let [^MemorySegment positions (:positions layout)
        node-count (long (:node-count layout))
        token (:simulation-token @state-atom)
        simulation-start-nanoseconds (System/nanoTime)]
    (doto (Thread.
           (fn []
             (try
               (loop [iteration 0
                      small-delta-count 0]
                 (cond
                   (not (identical? token (:simulation-token @state-atom)))
                   nil

                   (or (>= iteration (long total-iterations))
                       (>= small-delta-count settled-chunk-count))
                   (let [positions-array (float-array (int (element-count node-count)))]
                     (copy-positions-to-array! positions positions-array node-count)
                     (swap! state-atom
                            (fn [state]
                              (if (identical? token (:simulation-token state))
                                (-> state
                                    (assoc :settled? true
                                           :positions-array positions-array
                                           :simulation-running? false)
                                    (update :version inc))
                                state))))

                   :else
                   (let [steps (long (min chunk-size (- total-iterations iteration)))]
                     (clodin-spring-layout/run-simulation-chunk! layout node-distance
                                                                 iteration total-iterations
                                                                 steps)
                     (when (identical? token (:simulation-token @state-atom))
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
                           (let [elapsed-nanoseconds (- (System/nanoTime) simulation-start-nanoseconds)
                                 target-nanoseconds (* 1000000 simulation-target-duration-milliseconds)
                                 desired-nanoseconds (* target-nanoseconds
                                                        (/ (double iteration-after)
                                                           (double total-iterations)))
                                 sleep-milliseconds (long (/ (max 0 (- desired-nanoseconds elapsed-nanoseconds))
                                                             1000000))]
                             (when (pos? sleep-milliseconds)
                               (Thread/sleep sleep-milliseconds)))
                           (recur iteration-after
                                  (if (< delta settle-threshold)
                                    (inc small-delta-count)
                                    0))))))))
               (catch Throwable throwable
                 (println "spring layout simulation failed:" throwable)
                 (swap! state-atom
                        (fn [state]
                          (if (identical? token (:simulation-token state))
                            (assoc state
                                   :settled? true
                                   :simulation-error throwable
                                   :simulation-running? false)
                            state)))))))
      (.setDaemon true)
      (.start))))

(defn- restart-simulation!
  [state-atom]
  (let [{:keys [simulation-running? layout node-distance
                front-segments position-lock]} @state-atom]
    (when (and (not simulation-running?)
               layout
               (pos? (long (:node-count layout))))
      (let [node-count (long (:node-count layout))
            initial-positions (clodin-spring-layout/random-initial-positions node-count
                                                                             node-distance)
            target-segment (nth front-segments 0)]
        (clodin-spring-layout/write-positions! layout initial-positions)
        (locking position-lock
          (copy-positions! (:positions layout) target-segment node-count))
        (swap! state-atom
               (fn [state]
                 (-> state
                     (assoc :front-index 0
                            :positions-array nil
                            :settled? false
                            :simulation-running? true
                            :simulation-error nil
                            :simulation-token (Object.))
                     (update :version inc))))
        (start-simulation! layout state-atom node-distance
                           simulation-total-iterations simulation-chunk-size
                           (max 0.01 (* 0.001 node-distance)))))))

(defn- var-index
  "Returns the index of the var in the state or nil when the var is not in the
  graph."
  [state var]
  (first (keep-indexed (fn [index state-var]
                         (when (= var state-var)
                           index))
                       (:vars state))))

(deftest test-var-index
  (is (= 1 (var-index {:vars [:a :b :c]} :b)))
  (is (nil? (var-index {:vars [:a :b :c]} :d)))
  (is (nil? (var-index {} :a))))

(defn- label-mouse-event-handler
  [state-atom var _node event]
  ;; The click is handled only when the label is the target of the click, so
  ;; that a panel drawn on top of the graph gets the click instead.
  (let [clicked? (and (= :mouse-clicked (:type event))
                      (not= :going-down (:handling-phase event)))]
    (when clicked?
      (when-let [node-index (var-index @state-atom var)]
        (select-node! state-atom node-index var)))
    (if clicked?
      :stop
      event)))

(deftest test-label-selection-depth
  (let [state-atom (dependable-atom/atom {:selected-index nil
                                          :selected-var nil
                                          :selection-depth 0
                                          :vars [:a :b]
                                          :version 0})]
    (is (= :stop
           (label-mouse-event-handler state-atom :a nil
                                      {:type :mouse-clicked})))
    (is (= {:selected-index 0 :selection-depth 1}
           (select-keys @state-atom [:selected-index :selection-depth])))
    (label-mouse-event-handler state-atom :a nil {:type :mouse-clicked})
    (is (= 2 (:selection-depth @state-atom)))
    (label-mouse-event-handler state-atom :b nil {:type :mouse-clicked})
    (is (= {:selected-index 1 :selection-depth 1}
           (select-keys @state-atom [:selected-index :selection-depth])))
    (clear-selection! state-atom)
    (is (nil? (:selected-index @state-atom)))
    (is (= 0 (:selection-depth @state-atom)))))

(defn- text [text color font]
  (visuals/static-text text
                       color
                       font
                       Double/POSITIVE_INFINITY
                       Double/POSITIVE_INFINITY))

(defn- tags-of-var
  [tags tag-ids]
  (filterv (fn [tag-definition]
             (contains? tag-ids (:id tag-definition)))
           tags))

(deftest test-tags-of-var
  (let [tags [{:id 0 :label "first"}
              {:id 1 :label "second"}
              {:id 2 :label "third"}]]
    (is (= [{:id 1 :label "second"}]
           (tags-of-var tags #{1})))
    (is (= [] (tags-of-var tags #{})))))

(defn- label-content
  "Builds the scene graph of a var label: the var name, the namespace and the
  tags of the var."
  [state-atom var color var-tags tag-colors]
  (let [mouse-event-handler (fn [node event]
                              (label-mouse-event-handler state-atom var node event))
        label-text (fn [string font]
                     (assoc (text string color font)
                            :mouse-event-handler mouse-event-handler
                            :can-gain-focus? true))]
    (assoc (layouts/with-margins 10 0 0 10
             (layouts/vertically-2 {}
                                   (label-text (str (second var)) (spring-graph-font))
                                   (label-text (str (first var)) (small-spring-graph-font))
                                   (when (seq var-tags)
                                     (apply layouts/flow
                                            (map (fn [tag-definition]
                                                   [tag/create-graph-chip
                                                    state-atom
                                                    tag-definition
                                                    (get tag-colors (:id tag-definition) [0.5 0.5 0.5])
                                                    (small-spring-graph-font)])
                                                 var-tags)))))
           :local-id var)))

(deftest test-label-text-does-not-wrap
  (let [state-atom (dependable-atom/atom {:selected-index nil
                                          :selected-var nil
                                          :selection-depth 0
                                          :version 0})
        label-node (label-content state-atom
                                  ["example.namespace" (apply str (repeat 300 "x"))]
                                  [1.0 1.0 1.0]
                                  []
                                  {})
        text-nodes (filter #(= :flow-gl.gui.visuals/text-area (:type %))
                           (tree-seq coll? seq label-node))]
    (is (= 2 (count text-nodes)))
    (is (every? #(= 1 (count (:rows %))) text-nodes))
    (is (= ["example.namespace" (apply str (repeat 300 "x"))]
           (:local-id label-node)))))

(defn- create-label-node
  ([state-atom var color]
   (create-label-node state-atom var color [] {} #{}))
  ([state-atom var color tags tag-colors tag-ids]
   [async-renderer/async-renderer
    (label-content state-atom
                   var
                   color
                   (tags-of-var tags tag-ids)
                   tag-colors)]))

(deftest test-label-node-renders-through-the-async-renderer-component
  (let [state-atom (dependable-atom/atom {:selected-index nil
                                          :selected-var nil
                                          :selection-depth 0
                                          :version 0})
        label-node (create-label-node state-atom [:example :label] [1.0 1.0 1.0])]
    (is (= async-renderer/async-renderer (first label-node)))
    (is (= [:example :label]
           (:local-id (second label-node))))))

(deftest test-background-click-only-clears-when-not-going-down
  (let [state-atom (dependable-atom/atom {:selected-index 0
                                          :selected-var [:example :label]
                                          :selection-depth 1
                                          :version 1})]
    (spring-view-mouse-event-handler state-atom nil
                                     {:type :mouse-clicked
                                      :handling-phase :going-down})
    (is (= 0 (:selected-index @state-atom)))
    (spring-view-mouse-event-handler state-atom nil
                                     {:type :mouse-clicked
                                      :handling-phase :on-target})
    (is (nil? (:selected-index @state-atom)))))

(deftest test-label-event-handler-is-on-text-leaf
  (let [state-atom (dependable-atom/atom {:selected-index nil
                                          :selected-var nil
                                          :selection-depth 0
                                          :vars [[:example :label]]
                                          :version 0})
        label-node (label-content state-atom [:example :label] [1.0 1.0 1.0] [] {})
        text-node (first (filter #(= :flow-gl.gui.visuals/text-area (:type %))
                                 (tree-seq coll? seq label-node)))]
    (is (fn? (:mouse-event-handler text-node)))
    (is (= :stop ((:mouse-event-handler text-node) text-node {:type :mouse-clicked})))
    (is (= 0 (:selected-index @state-atom)))
    (is (= [:example :label] (:local-id label-node)))))

(defn- visible-content-rect
  "Returns the part of the content that is inside the viewport. The content is
  translated by the scroll offsets, so the visible part of the content starts
  at the negated scroll offsets."
  [scroll canvas-width canvas-height]
  {:x (- (or (:x scroll) 0))
   :y (- (or (:y scroll) 0))
   :width canvas-width
   :height canvas-height})

(deftest test-visible-content-rect
  (is (= {:x -100 :y -50 :width 1000 :height 500}
         (visible-content-rect {:x 100 :y 50} 1000 500)))
  (is (= {:x 0 :y 0 :width 1000 :height 500}
         (visible-content-rect {} 1000 500))))

(defn- label-culling-rect
  "Returns the area where a label can still be visible in the viewport. A label
  is placed at its top left corner and extends to the right and down, so the
  area is expanded to the left and up by one viewport."
  [visible-rect]
  {:x (- (:x visible-rect) (:width visible-rect))
   :y (- (:y visible-rect) (:height visible-rect))
   :width (* 3 (:width visible-rect))
   :height (* 3 (:height visible-rect))})

(deftest test-label-culling-rect
  (is (= {:x -1000 :y -500 :width 3000 :height 1500}
         (label-culling-rect {:x 0 :y 0 :width 1000 :height 500}))))

(defn- placement-in-rect?
  [placement rectangle]
  (let [[x y] placement]
    (and (<= (:x rectangle) x (+ (:x rectangle) (:width rectangle)))
         (<= (:y rectangle) y (+ (:y rectangle) (:height rectangle))))))

(deftest test-placement-in-rect?
  (let [rectangle {:x 0 :y 0 :width 10 :height 10}]
    (is (placement-in-rect? [0 0] rectangle))
    (is (placement-in-rect? [10 10] rectangle))
    (is (not (placement-in-rect? [11 5] rectangle)))
    (is (not (placement-in-rect? [-1 5] rectangle)))))

(defn- visible-label-entries
  "Returns the [node-index placement] pairs of the labels that can be visible in
  the culling rectangle. Labels outside it are not compiled at all, which keeps
  panning cheap even when the graph has many labels."
  [label-node-indices placements culling-rect]
  (filterv (fn [[_ placement]]
             (placement-in-rect? placement culling-rect))
           (map vector label-node-indices placements)))

(deftest test-visible-label-entries
  (is (= [[0 [10 10]] [2 [20 20]]]
         (visible-label-entries [0 1 2]
                                [[10 10] [500 500] [20 20]]
                                {:x 0 :y 0 :width 100 :height 100}))))

(defn- label-placement
  "Returns the top left corner of a label. A centered label is placed so that
  its middle point is at the given placement."
  [child placement]
  (if (:centered? child)
    (let [[x y] placement]
      [(- x (quot (long (:width child)) 2))
       (- y (quot (long (:height child)) 2))])
    placement))

(deftest test-label-placement
  (is (= [5 10] (label-placement {:width 10 :height 10} [5 10])))
  (is (= [0 5]
         (label-placement {:width 10 :height 10 :centered? true} [5 10])))
  (is (= [45 30]
         (label-placement {:width 20 :height 10 :centered? true} [55 35]))))

(defn- label-layer-make-layout
  "Places the labels and drops the ones that are outside the visible area, so
  that labels that are not on the screen are not rendered."
  [{:keys [visible-rect] :as node}]
  (let [placements (mapv label-placement
                         (:children node)
                         (:placements node))
        placed-children (placing/place-children (:children node)
                                                placements)]
    (assoc node :children
           (if visible-rect
             (filterv (fn [child]
                        (scene-graph/rectangle-intersection visible-rect child))
                      placed-children)
             placed-children))))

(deftest test-label-layer-make-layout-culls-labels-outside-the-visible-area
  (let [label-layer {:type :label-layer
                     :visible-rect {:x 0 :y 0 :width 100 :height 100}
                     :children [{:type :label :width 20 :height 10}
                                {:type :label :width 20 :height 10}
                                {:type :label :width 20 :height 10}]
                     :placements [[10 10]
                                  [500 500]
                                  [90 90]]}]
    (testing "keeps only the labels that are visible"
      (is (= [[10 10] [90 90]]
             (mapv (juxt :x :y)
                   (:children (label-layer-make-layout label-layer))))))
    (testing "keeps all the labels when the visible area is not known"
      (is (= [[10 10] [500 500] [90 90]]
             (mapv (juxt :x :y)
                   (:children (label-layer-make-layout (dissoc label-layer :visible-rect)))))))))

(defn- graph-point-to-content
  "Returns the content coordinates of a position in graph coordinates."
  [translate-x translate-y scale [x y]]
  [(+ (double translate-x) (* (double x) (double scale)))
   (- (double translate-y) (* (double y) (double scale)))])

(deftest test-graph-point-to-content
  (is (= [60.0 60.0] (graph-point-to-content 60.0 60.0 1.0 [0.0 0.0])))
  (is (= [80.0 40.0] (graph-point-to-content 60.0 60.0 2.0 [10.0 10.0]))))

(defn- group-label-text
  "Returns the label of a group, or nil when the group has no label."
  [state group-key]
  (cond
    (string? group-key)
    group-key

    (number? group-key)
    (or (some (fn [tag]
                (when (= (:id tag) group-key)
                  (:label tag)))
              (:tags state))
        (str group-key))

    (= :ungrouped group-key)
    "ungrouped"

    :else
    nil))

(deftest test-group-label-text
  (let [state {:tags [{:id 1 :label "layout"}]}]
    (is (= "example.a" (group-label-text state "example.a")))
    (is (= "layout" (group-label-text state 1)))
    (is (= "7" (group-label-text state 7)))
    (is (= "ungrouped" (group-label-text state :ungrouped)))
    (is (nil? (group-label-text state :monolithic)))))

(defn- group-label-color
  "Returns the color of the label of a group."
  [state tag-colors-by-id group-key]
  (cond
    (string? group-key)
    (get (:namespace-colors state) group-key [1.0 1.0 1.0])

    (number? group-key)
    (get tag-colors-by-id group-key [1.0 1.0 1.0])

    :else
    [1.0 1.0 1.0]))

(deftest test-group-label-color
  (is (= [0.1 0.2 0.3]
         (group-label-color {:namespace-colors {"example.a" [0.1 0.2 0.3]}}
                            {}
                            "example.a")))
  (is (= [0.4 0.5 0.6]
         (group-label-color {}
                            {1 [0.4 0.5 0.6]}
                            1)))
  (is (= [1.0 1.0 1.0] (group-label-color {} {} :ungrouped))))

(def ^:private group-label-nodes-atom (atom {}))

(defn- group-label-node
  "Returns the text node of a group label. The node is cached by its content so
  that the same node object is used while the label stays the same, which lets
  the view compiler reuse the measured text."
  [label-text color]
  (let [key [label-text color (long @font-size-atom)]]
    (or (get @group-label-nodes-atom key)
        (let [node (spring-graph-text label-text {:color color})]
          (swap! group-label-nodes-atom assoc key node)
          node))))

(deftest test-group-label-node-is-cached
  (let [previous-font-size @font-size-atom]
    (try
      (reset! font-size-atom 42)
      (is (identical? (group-label-node "example.a" [1.0 1.0 1.0])
                      (group-label-node "example.a" [1.0 1.0 1.0])))
      (finally
        (reset! font-size-atom previous-font-size)))))

(defn- group-center-entries
  "Returns [group-key [x y]] pairs of the middle point of the positions of the
  nodes of every group. The positions are in graph coordinates. Groups without
  nodes are not returned."
  [groups node-indices ^floats positions]
  (->> (group-by (fn [node-index]
                   (nth groups node-index))
                 node-indices)
       (sort-by (comp str key))
       (mapv (fn [[group-key node-indices]]
               [group-key (positions-centroid
                           (mapv (fn [node-index]
                                   [(aget positions (int (* 2 node-index)))
                                    (aget positions (int (inc (* 2 node-index))))])
                                 node-indices))]))))

(deftest test-group-center-entries
  (let [positions (float-array [0.0 0.0 10.0 0.0 0.0 10.0 10.0 10.0])]
    (is (= [[:first [5.0 0.0]] [:second [5.0 10.0]]]
           (group-center-entries [:first :first :second :second]
                                 [0 1 2 3]
                                 positions)))
    (testing "only the groups of the given nodes are returned"
      (is (= [[:first [0.0 0.0]]]
             (group-center-entries [:first :first :second :second]
                                   [0]
                                   positions))))))

(defn- group-label-entries
  "Returns [group-key placement label-text] triples for the labels of the
  groups of the given nodes. The placements are the middle points of the groups
  in content coordinates. Groups without a label are left out."
  [state groups node-indices positions translate-x translate-y scale]
  (->> (group-center-entries groups node-indices positions)
       (keep (fn [[group-key center]]
               (when-let [label-text (group-label-text state group-key)]
                 [group-key
                  (mapv #(Math/round (double %))
                        (graph-point-to-content translate-x translate-y scale center))
                  label-text])))
       vec))

(deftest test-group-label-entries
  (let [state {:tags [{:id 1 :label "layout"}]}
        positions (float-array [0.0 0.0 10.0 0.0 0.0 10.0 10.0 10.0])]
    (is (= [[1 [65 60] "layout"]]
           (group-label-entries state
                                [1 1 :monolithic :monolithic]
                                [0 1 2 3]
                                positions
                                60.0 60.0 1.0)))
    (testing "groups without a label are left out"
      (is (= []
             (group-label-entries state
                                  [:monolithic :monolithic :monolithic :monolithic]
                                  [0 1 2 3]
                                  positions
                                  60.0 60.0 1.0))))))

(defn- graph-view-node
  [state-atom ^floats positions visible-node-indices visible-edges
   width height version scale]
  {:type :dependency-graph
   :width width
   :height height
   :draw-function (fn [graphics node-width node-height node-version node-scale]
                    (draw-graph! state-atom positions visible-node-indices visible-edges
                                 graphics node-width node-height node-version node-scale))
   :image-function-parameter-keys [:width :height :version :scale]
   :version version
   :scale scale
   :can-gain-focus? true
   :mouse-event-handler (fn [node event]
                          (graph-mouse-event-handler state-atom visible-node-indices node event))})

(defn- graph-content
  [state-atom]
  (let [{:keys [settled? positions-array node-count version scale
                canvas-width canvas-height selected-index group-layout?
                vars edges tags tag-associations] :as state} @state-atom
        visible-nodes (visible-node-indices-for-filters state)
        shown-edges (visible-edges edges visible-nodes)
        ^floats positions (current-position-array state)
        {content-width :width
         content-height :height
         label-scale :scale
         translate-x :translate-x
         translate-y :translate-y}
        (graph-content-transform canvas-width canvas-height
                                 positions node-count scale)]
    (if (and settled? positions-array)
      (let [label-node-indices (->> (labelled-node-indices node-count scale)
                                    (filter visible-nodes)
                                    sort)
            tag-colors-by-id (tag/tag-colors tags)
            all-placements (mapv (fn [node-index]
                                   (let [[x y] (graph-point-to-content
                                                translate-x
                                                translate-y
                                                label-scale
                                                [(aget positions (int (* 2 node-index)))
                                                 (aget positions (int (inc (* 2 node-index))))])]
                                     [(Math/round (+ x 6.0))
                                      (Math/round (- y 10.0))]))
                                 label-node-indices)
            visible-rect (visible-content-rect @(:scroll-state-atom state)
                                               canvas-width
                                               canvas-height)
            label-entries (visible-label-entries label-node-indices
                                                 all-placements
                                                 (label-culling-rect visible-rect))
            ;; The node labels are hidden when the graph is zoomed out. The
            ;; group labels are shown instead, at the middle point of every
            ;; group. The monolithic layout has no group to label.
            group-entries (when (and group-layout?
                                     (empty? label-node-indices)
                                     (not= [:monolithic]
                                           (current-group-layout-signature state)))
                            (group-label-entries state
                                                 (groups-for-state state)
                                                 (sort visible-nodes)
                                                 positions
                                                 translate-x
                                                 translate-y
                                                 label-scale))
            placements (into (mapv second label-entries)
                             (map second group-entries))
            node-label-children (mapv (fn [[node-index _]]
                                        ;; The local id keeps the id and the
                                        ;; compilation path of the label stable
                                        ;; when other labels appear or
                                        ;; disappear, so that the rendered
                                        ;; label image can be reused.
                                        {:local-id (nth vars node-index)
                                         :node [create-label-node
                                                state-atom
                                                (nth vars node-index)
                                                (if (= node-index selected-index)
                                                  [1.0 0.82 0.3]
                                                  (get (:namespace-colors state)
                                                       (var-namespace (nth vars node-index))
                                                       [1.0 1.0 1.0]))
                                                tags
                                                tag-colors-by-id
                                                (get tag-associations (nth vars node-index) #{})]})
                                      label-entries)
            group-label-children (mapv (fn [[group-key _ label-text]]
                                         {:local-id [:group-label group-key]
                                          :centered? true
                                          :node (group-label-node
                                                 label-text
                                                 (group-label-color state
                                                                    tag-colors-by-id
                                                                    group-key))})
                                       group-entries)
            children (into node-label-children group-label-children)
            label-layer {:type :label-layer
                         :width content-width
                         :height content-height
                         :children children
                         :placements placements
                         :visible-rect visible-rect
                         :available-area-for-children (fn [label-layer _available-width _available-height]
                                                        (repeat (count (:children label-layer))
                                                                {:available-width 10000
                                                                 :available-height 10000}))
                         :make-layout label-layer-make-layout}
            graph-node (graph-view-node state-atom positions visible-nodes shown-edges
                                        content-width content-height version scale)]
        (layouts/superimpose graph-node label-layer))
      (graph-view-node state-atom positions visible-nodes shown-edges
                       content-width content-height version scale))))

(defn- source-code-for-var
  [var]
  (when (and var (bound? #'source-by-var))
    (get (var-get #'source-by-var) var)))

(defn- fill-available-area
  [child]
  {:children [child]
   :get-size (fn [_node available-width available-height]
               {:width available-width
                :height available-height})
   :make-layout (fn [node]
                  (update node :children
                          (fn [[child]]
                            [(placing/place-child child
                                                  0
                                                  0
                                                  (:width node)
                                                  (:height node))])))})

(defn- source-content-node
  [node]
  (some-> node :children first :children first))

(defn- clamp-source-scroll
  [scroll viewport-width viewport-height content-width content-height]
  (let [clamp (fn [value lower-bound]
                (max (double lower-bound)
                     (min 0.0 (double value))))
        lower-x (if (<= (double content-width) (double viewport-width))
                  0.0
                  (- (double viewport-width) (double content-width)))
        lower-y (if (<= (double content-height) (double viewport-height))
                  0.0
                  (- (double viewport-height) (double content-height)))]
    {:x (clamp (:x scroll) lower-x)
     :y (clamp (:y scroll) lower-y)}))

(deftest test-clamp-source-scroll
  (is (= {:x 0.0 :y 0.0}
         (clamp-source-scroll {:x 10 :y -20} 500 500 300 300)))
  (is (= {:x 0.0 :y 0.0}
         (clamp-source-scroll {:x 10 :y -20} 500 500 600 300)))
  (is (= {:x -100.0 :y -50.0}
         (clamp-source-scroll {:x -1000 :y -1000} 500 500 600 550)))
  (is (= {:x 0.0 :y 0.0}
         (clamp-source-scroll {:x -20 :y -20} 500 500 400 400))))

(defn- source-scroll-view
  [scroll-state-atom content]
  (assoc (visuals/clip (layouts/transpose (:x @scroll-state-atom)
                                          (:y @scroll-state-atom)
                                          content))
         :mouse-event-handler
         (fn [node event]
           (if (and (= :mouse-wheel-rotated (:type event))
                    (or (= :going-down (:handling-phase event))
                        (= :on-target (:handling-phase event))))
             (do
               (let [content (source-content-node node)
                     viewport-width (double (or (:width node) 0))
                     viewport-height (double (or (:height node) 0))
                     content-width (double (or (:width content) viewport-width))
                     content-height (double (or (:height content) viewport-height))
                     amount (* 10 (or (:precise-wheel-rotation event) 0))
                     scroll (if (:horizontal? event)
                              (update @scroll-state-atom :x - amount)
                              (update @scroll-state-atom :y - amount))]
                 (reset! scroll-state-atom
                         (clamp-source-scroll scroll
                                              viewport-width
                                              viewport-height
                                              content-width
                                              content-height)))
               :stop)
             event))))

(defn- source-text
  [row]
  (visuals/static-text row
                       [1.0 1.0 1.0]
                       (:monospaced-font (fonts-for-current-size))
                       Double/POSITIVE_INFINITY
                       Double/POSITIVE_INFINITY))

(deftest test-source-text-does-not-wrap
  (let [long-row (apply str (repeat 300 "x"))
        text-node (source-text long-row)]
    (is (= 1 (count (:rows text-node))))
    (is (not (contains? text-node :adapt-to-space)))))

(declare right-aligned panel-box)

(def ^:private panel-toggle-button-color [0.4 0.4 0.4])

(defn- panel-toggle-button
  [state-atom hidden? toggle! open-local-id close-local-id font]
  (chip/node (if hidden? open-local-id close-local-id)
             panel-toggle-button-color
             false
             (chip/text (if hidden? "open" "close") chip/text-color font)
             (fn [_node event]
               (if (= :mouse-clicked (:type event))
                 (do
                   (toggle! state-atom)
                   :stop)
                 event))))

(defn- tag-list-hidden?
  [state]
  (boolean (:tag-list-hidden? state)))

(defn- set-tag-list-hidden!
  [state-atom hidden?]
  (swap! state-atom
         (fn [state]
           (-> state
               (assoc :tag-list-hidden? hidden?)
               (update :version inc)))))

(defn- toggle-tag-list!
  [state-atom]
  (set-tag-list-hidden! state-atom
                        (not (tag-list-hidden? @state-atom))))

(defn- tag-list-toggle-button
  [state-atom font]
  (panel-toggle-button state-atom
                       (tag-list-hidden? @state-atom)
                       toggle-tag-list!
                       :open-tag-list
                       :close-tag-list
                       font))

(defn- tag-list-view
  [state-atom font]
  (layouts/superimpose (when (not (tag-list-hidden? @state-atom))
                         (tag/tag-list state-atom font))
                       (right-aligned (tag-list-toggle-button state-atom font))))

(deftest test-toggle-tag-list
  (let [state-atom (dependable-atom/atom {:version 0})]
    (toggle-tag-list! state-atom)
    (is (true? (tag-list-hidden? @state-atom)))
    (is (= 1 (:version @state-atom)))
    (toggle-tag-list! state-atom)
    (is (false? (tag-list-hidden? @state-atom)))
    (is (= 2 (:version @state-atom)))))

(deftest test-tag-list-toggle-button-toggles-the-list
  (let [state-atom (dependable-atom/atom {:version 0})
        button (tag-list-toggle-button state-atom (visuals/default-font))
        click-event {:type :mouse-clicked
                     :handling-phase :on-target}]
    (is (= :stop ((:mouse-event-handler button) button click-event)))
    (is (true? (tag-list-hidden? @state-atom)))
    ((:mouse-event-handler button) button click-event)
    (is (false? (tag-list-hidden? @state-atom)))))

(deftest test-tag-list-view-hides-the-tags-when-closed
  (let [view-for (fn [hidden?]
                   (tag-list-view
                    (dependable-atom/atom
                     {:tags [{:id 0 :label "first"}]
                      :tag-associations {}
                      :selected-var ["example.a" "x"]
                      :editing-tag-id nil
                      :tag-list-hidden? hidden?})
                    (visuals/default-font)))
        local-ids (fn [view]
                    (set (keep :local-id
                               (filter map? (tree-seq coll? seq view)))))]
    (testing "the open list has a close button and the tag list"
      (let [view (view-for false)
            local-ids (local-ids view)]
        (is (= 2 (count (:children view))))
        (is (contains? local-ids :close-tag-list))
        (is (not (contains? local-ids :open-tag-list)))))
    (testing "the hidden list has only the open button"
      (let [view (view-for true)
            local-ids (local-ids view)]
        (is (= 1 (count (:children view))))
        (is (contains? local-ids :open-tag-list))
        (is (not (contains? local-ids :close-tag-list)))))))

(defn- source-panel-hidden?
  [state]
  (boolean (:source-panel-hidden? state)))

(defn- set-source-panel-hidden!
  [state-atom hidden?]
  (swap! state-atom
         (fn [state]
           (-> state
               (assoc :source-panel-hidden? hidden?)
               (update :version inc)))))

(defn- toggle-source-panel!
  [state-atom]
  (set-source-panel-hidden! state-atom
                            (not (source-panel-hidden? @state-atom))))

(defn- source-panel-toggle-button
  [state-atom font]
  (panel-toggle-button state-atom
                       (source-panel-hidden? @state-atom)
                       toggle-source-panel!
                       :open-source-panel
                       :close-source-panel
                       font))

(deftest test-toggle-source-panel
  (let [state-atom (dependable-atom/atom {:version 0})]
    (toggle-source-panel! state-atom)
    (is (true? (source-panel-hidden? @state-atom)))
    (is (= 1 (:version @state-atom)))
    (toggle-source-panel! state-atom)
    (is (false? (source-panel-hidden? @state-atom)))
    (is (= 2 (:version @state-atom)))))

(deftest test-source-panel-toggle-button-toggles-the-source-panel
  (let [state-atom (dependable-atom/atom {:version 0})
        button (source-panel-toggle-button state-atom (visuals/default-font))
        click-event {:type :mouse-clicked
                     :handling-phase :on-target}]
    (is (= :stop ((:mouse-event-handler button) button click-event)))
    (is (true? (source-panel-hidden? @state-atom)))
    ((:mouse-event-handler button) button click-event)
    (is (false? (source-panel-hidden? @state-atom)))))

(defn- source-code-view
  [state-atom font]
  (let [{:keys [selected-var]} @state-atom
        source (source-code-for-var selected-var)]
    (layouts/superimpose (fill-available-area
                          (source-scroll-view (:source-scroll-state-atom @state-atom)
                                              [layouts/vertically-2 {}
                                               (if source
                                                 (for [row (string/split source #"\n")]
                                                   (source-text row))
                                                 (when selected-var
                                                   (source-text (str "No source available for "
                                                                     (var-label selected-var)))))]))
                         (right-aligned
                          (source-panel-toggle-button state-atom font)))))

(defn- source-view
  [state-atom]
  (let [font (small-spring-graph-font)]
    (panel-box
     (layouts/fill :down
                   (tag-list-view state-atom font)
                   (source-code-view state-atom font)))))

(deftest test-source-view-hides-the-source-code-when-the-source-panel-is-closed
  (let [view-for (fn [tag-list-hidden? source-panel-hidden?]
                   (source-view
                    (dependable-atom/atom
                     {:selected-var ["example.a" "x"]
                      :tags []
                      :tag-associations {}
                      :source-scroll-state-atom (dependable-atom/atom {:x 0 :y 0})
                      :tag-list-hidden? tag-list-hidden?
                      :source-panel-hidden? source-panel-hidden?})))
        local-ids (fn [view]
                    (set (keep :local-id
                               (filter map? (tree-seq coll? seq view)))))]
    (testing "an open source panel has close buttons"
      (let [local-ids (local-ids (view-for false false))]
        (is (contains? local-ids :close-source-panel))
        (is (contains? local-ids :close-tag-list))
        (is (not (contains? local-ids :open-source-panel)))))
    (testing "a closed source panel has only the open button"
      (let [local-ids (local-ids (view-for false true))]
        (is (contains? local-ids :open-source-panel))
        (is (not (contains? local-ids :close-source-panel)))
        (is (contains? local-ids :close-tag-list))
        (is (not (contains? local-ids :open-tag-list)))))))

(deftest test-source-view-has-no-prompt-without-selection
  (let [state-atom (dependable-atom/atom
                    {:selected-var nil
                     :tags []
                     :tag-associations {}
                     :source-scroll-state-atom (dependable-atom/atom {:x 0 :y 0})})
        source-node (source-view state-atom)
        text-nodes (filter #(= :flow-gl.gui.visuals/text-area (:type %))
                           (tree-seq coll? seq source-node))]
    (is (not-any? (fn [text-node]
                    (and (:string text-node)
                         (string/includes? (:string text-node)
                                           "No source available")))
                  text-nodes))))

(defn- bottom-panel
  "Places the child at the given y with the given height so that the graph can
  use the whole window under it. Mouse clicks and wheel events that are not on
  the widgets of the panel are stopped so that they do not reach the graph
  under the panel."
  ([panel-height child]
   (bottom-panel panel-height panel-height child))
  ([y panel-height child]
   {:type ::bottom-panel
    :z 1
    :y y
    :children [child]
    :get-size (fn [_node available-width _available-height]
                {:width available-width
                 :height panel-height})
    :available-area-for-children (fn [_node available-width _available-height]
                                   [{:available-width available-width
                                     :available-height panel-height}])
    :make-layout (fn [node]
                   (update node :children
                           (fn [[child]]
                             [(placing/place-child child
                                                   0
                                                   0
                                                   (:width node)
                                                   (:height node))])))
    :mouse-event-handler (fn [_node event]
                           (if (and (contains? #{:mouse-clicked :mouse-wheel-rotated}
                                               (:type event))
                                    (not= :going-down (:handling-phase event)))
                             :stop
                             event))}))

(deftest test-bottom-panel-places-the-child-in-the-bottom-half
  (with-bindings (view-compiler/state-bindings)
    (let [panel (bottom-panel 500 {:type :panel :width 100 :height 50})]
      (is (= 500 (:y panel)))
      (is (= {:width 1000 :height 500}
             ((:get-size panel) panel 1000 1000)))
      (is (= [{:available-width 1000 :available-height 500}]
             ((:available-area-for-children panel) panel 1000 1000)))
      (let [laid-out ((:make-layout panel) (assoc panel :width 1000 :height 500))]
        (is (= [[0 0]]
               (mapv (juxt :x :y) (:children laid-out))))))))

(def ^:private minimum-tag-filter-panel-height 90)

(defn- filter-panel-hidden?
  [state]
  (boolean (:filter-panel-hidden? state)))

(defn- set-filter-panel-hidden!
  [state-atom hidden?]
  (swap! state-atom
         (fn [state]
           (-> state
               (assoc :filter-panel-hidden? hidden?)
               (update :version inc)))))

(defn- toggle-filter-panel!
  [state-atom]
  (set-filter-panel-hidden! state-atom
                            (not (filter-panel-hidden? @state-atom))))

(deftest test-toggle-filter-panel
  (let [state-atom (dependable-atom/atom {:version 0})]
    (toggle-filter-panel! state-atom)
    (is (true? (filter-panel-hidden? @state-atom)))
    (is (= 1 (:version @state-atom)))
    (toggle-filter-panel! state-atom)
    (is (false? (filter-panel-hidden? @state-atom)))
    (is (= 2 (:version @state-atom)))))

(defn- filter-panel-toggle-button
  [state-atom font]
  (panel-toggle-button state-atom
                       (filter-panel-hidden? @state-atom)
                       toggle-filter-panel!
                       :open-filter-panel
                       :close-filter-panel
                       font))

(deftest test-filter-panel-toggle-button-toggles-the-panel
  (let [state-atom (dependable-atom/atom {:version 0})
        button (filter-panel-toggle-button state-atom (visuals/default-font))
        click-event {:type :mouse-clicked
                     :handling-phase :on-target}]
    (is (= :stop ((:mouse-event-handler button) button click-event)))
    (is (true? (filter-panel-hidden? @state-atom)))
    ((:mouse-event-handler button) button click-event)
    (is (false? (filter-panel-hidden? @state-atom)))))

(defn- bottom-aligned
  [child]
  {:children [child]
   :get-size (fn [_node available-width available-height]
               {:width available-width
                :height available-height})
   :make-layout (fn [node]
                  (update node :children
                          (fn [[child]]
                            [(placing/place-child child
                                                  0
                                                  (- (:height node)
                                                     (or (:height child) 0))
                                                  (:width child)
                                                  (:height child))])))})

(defn- right-aligned
  [child]
  {:children [child]
   :get-size (fn [node available-width _available-height]
               {:width available-width
                :height (:height (first (:children node)))})
   :make-layout (fn [node]
                  (update node :children
                          (fn [[child]]
                            [(placing/place-child child
                                                  (- (:width node) (:width child))
                                                  0
                                                  (:width child)
                                                  (:height child))])))})

(defn- bottom-right-aligned
  [child]
  {:children [child]
   :get-size (fn [_node available-width available-height]
               {:width available-width
                :height available-height})
   :make-layout (fn [node]
                  (update node :children
                          (fn [[child]]
                            [(placing/place-child child
                                                  (- (:width node) (:width child))
                                                  (- (:height node) (:height child))
                                                  (:width child)
                                                  (:height child))])))})

(defn- panel-box
  [content]
  (layouts/box 10
               (visuals/rectangle-2 :fill-color panel-background-color
                                    :corner-arc-radius 20)
               content
               {:fill-width? true
                :fill-height? true}))

(defn- filter-panel
  [state-atom]
  (let [state @state-atom
        canvas-height (:canvas-height state)
        font (small-spring-graph-font)]
    (if (filter-panel-hidden? state)
      (bottom-right-aligned
       (panel-box
        (filter-panel-toggle-button state-atom font)))
      (let [panel-height (max minimum-tag-filter-panel-height
                              (quot canvas-height 2))]
        (bottom-panel (- canvas-height panel-height)
                      panel-height
                      (bottom-aligned
                       (panel-box
                        (layouts/vertically-2 {}
                                              (layouts/superimpose
                                               (layouts/flow (group-layout-button state-atom font))
                                               (right-aligned
                                                (filter-panel-toggle-button state-atom font)))
                                              (tag/tag-filter-list state-atom font)
                                              (namespace-filter/namespace-filter-list
                                               state-atom
                                               (:namespace-colors state)
                                               font)))))))))

(deftest test-filter-panel-hides-the-lists-when-closed
  (let [panel-for (fn [hidden?]
                    (filter-panel
                     (dependable-atom/atom
                      {:canvas-height 500
                       :canvas-width 1000
                       :tags [{:id 0 :label "first"}]
                       :tag-associations {}
                       :selected-tag-ids #{}
                       :vars [["example.a" "x"]]
                       :namespace-colors {}
                       :filter-panel-hidden? hidden?})))
        local-ids (fn [panel]
                    (set (keep :local-id
                               (filter map? (tree-seq coll? seq panel)))))]
    (testing "the open panel has a close button and no open button"
      (let [local-ids (local-ids (panel-for false))]
        (is (contains? local-ids :close-filter-panel))
        (is (not (contains? local-ids :open-filter-panel)))
        (is (contains? local-ids :group-layout))))
    (testing "the hidden panel has only the open button"
      (let [local-ids (local-ids (panel-for true))]
        (is (contains? local-ids :open-filter-panel))
        (is (not (contains? local-ids :close-filter-panel)))
        (is (not (contains? local-ids :group-layout)))))))

(defn- source-panel
  [state-atom]
  (let [state @state-atom
        canvas-height (:canvas-height state)
        font (small-spring-graph-font)]
    (if (and (tag-list-hidden? state)
             (source-panel-hidden? state))
      (bottom-right-aligned
       (panel-box
        (layouts/vertically-2 {}
                              (tag-list-toggle-button state-atom font)
                              (source-panel-toggle-button state-atom font))))
      (bottom-aligned
       (layouts/with-maximum-size nil (/ (:canvas-height state) 2)
         (source-view state-atom))))))

(deftest test-source-panel-takes-at-most-half-of-the-screen
  (let [panel-for (fn [state]
                    (source-panel
                     (dependable-atom/atom
                      (merge {:canvas-height 500
                              :canvas-width 1000
                              :selected-var ["example.a" "x"]
                              :tags []
                              :tag-associations {}
                              :source-scroll-state-atom (dependable-atom/atom {:x 0 :y 0})}
                             state))))]
    (testing "an open source panel is at most half of the screen"
      (let [panel (panel-for {:tag-list-hidden? false
                              :source-panel-hidden? false})
            limited-panel (first (:children panel))]
        (is (= 250 (:height-limit limited-panel)))))
    (testing "a tag list without the source panel is at most half of the screen"
      (let [panel (panel-for {:tag-list-hidden? false
                              :source-panel-hidden? true})
            limited-panel (first (:children panel))]
        (is (= 250 (:height-limit limited-panel)))))
    (testing "when both are closed only the open buttons remain"
      (let [panel (panel-for {:tag-list-hidden? true
                              :source-panel-hidden? true})
            local-ids (set (keep :local-id
                                 (filter map? (tree-seq coll? seq panel))))]
        (is (nil? (:type panel)))
        (is (contains? local-ids :open-tag-list))
        (is (contains? local-ids :open-source-panel))
        (is (not (contains? local-ids :close-tag-list)))
        (is (not (contains? local-ids :close-source-panel)))))))

(defn- spring-scene
  [state-atom]
  (let [state @state-atom
        graph-scene {:type :spring-view
                     :children [[ui/scroll-pane (graph-content state-atom)
                                 (:scroll-state-atom state)]]
                     :keyboard-event-handler [spring-view-keyboard-event-handler state-atom]
                     :can-gain-focus? true
                     :mouse-event-handler [spring-view-mouse-event-handler state-atom]}]
    ;; The graph always uses the whole window and the source panel is drawn on
    ;; top of its lower half. The graph stays the first child so that the
    ;; compilation paths of the graph stay the same when the source view
    ;; appears or disappears. Otherwise every node in the graph would be
    ;; compiled again and the rendered label images could not be reused.
    (layouts/superimpose graph-scene
                         (cond
                           (:selected-var state)
                           (source-panel state-atom)

                           (or (seq (:tags state))
                               (seq (:vars state)))
                           [filter-panel state-atom]))))

(deftest test-spring-scene-keeps-the-graph-as-the-first-child
  (let [state-atom (dependable-atom/atom
                    {:settled? false
                     :positions-array (float-array 0)
                     :node-count 0
                     :scale 1.0
                     :canvas-width 1000
                     :canvas-height 500
                     :selected-index nil
                     :selection-depth 0
                     :vars []
                     :edges []
                     :selected-var nil
                     :selected-tag-id nil
                     :selected-tag-ids #{}
                     :tags []
                     :tag-associations {}
                     :namespace-colors {}
                     :selected-namespace nil
                     :selected-namespaces #{}
                     :source-scroll-state-atom (dependable-atom/atom {:x 0 :y 0})
                     :scroll-state-atom (dependable-atom/atom {:x 0 :y 0})
                     :version 0})]
    (testing "without a selected var or tags the graph is the only child"
      (let [scene (spring-scene state-atom)]
        (is (= 1 (count (:children scene))))
        (is (= :spring-view (:type (first (:children scene)))))))
    (testing "without a selected var the tags are shown at the bottom"
      (swap! state-atom assoc :tags [{:id 0 :label "first"}])
      (let [scene (spring-scene state-atom)]
        (is (= 2 (count (:children scene))))
        (is (= :spring-view (:type (first (:children scene)))))
        (is (= filter-panel (first (second (:children scene)))))))
    (testing "without a selected var the namespaces are shown at the bottom"
      (swap! state-atom assoc
             :tags []
             :vars [["example.a" "x"]]
             :namespace-colors {"example.a" [1.0 0.0 0.0]})
      (let [scene (spring-scene state-atom)]
        (is (= 2 (count (:children scene))))
        (is (= :spring-view (:type (first (:children scene)))))
        (is (= filter-panel (first (second (:children scene)))))))
    (testing "with a selected var the graph is still the first child"
      (swap! state-atom assoc :tags [] :selected-var ["example" "a"])
      (let [scene (spring-scene state-atom)
            panel-node (second (:children scene))]
        (is (= 2 (count (:children scene))))
        (is (= :spring-view (:type (first (:children scene)))))
        (is (map? panel-node))
        (is (= 250 (:height-limit (first (:children panel-node)))))))))

(defn spring-view [dependency-graph]
  (state/load-state!)
  (let [{:keys [vars layout edges]} (clodin-spring-layout/graph-layout dependency-graph
                                                                       {:node-distance graph-node-distance})
        node-count (long (:node-count layout))
        front-segments (mapv (fn [_]
                               (.allocate ^Arena (:arena layout)
                                          (max 1 (* 2 node-count 4))))
                             (range simulation-front-buffer-count))
        [initial-viewport-width initial-viewport-height] (current-viewport-size graph-canvas-width graph-canvas-height)
        initial-canvas-height initial-viewport-height
        position-array (float-array (int (element-count node-count)))
        _ (copy-positions-to-array! (:positions layout) position-array node-count)
        initial-content (graph-content-transform initial-viewport-width initial-canvas-height
                                                 position-array node-count 1.0)
        state-atom (dependable-atom/atom
                    (merge {:front-segments front-segments
                            :front-index 0
                            :position-array position-array
                            :positions-array nil
                            :version 0
                            :settled? false
                            :vars vars
                            :namespace-colors (namespace-colors vars)
                            :edges edges
                            :node-count node-count
                            :scale 1.0
                            :meta-down? false
                            :selected-index nil
                            :selected-var nil
                            :selection-depth 0
                            :group-layout? false
                            :group-layout-signature nil
                            :simulation-token (Object.)
                            :selected-namespace nil
                            :selected-namespaces #{}
                            :filter-panel-hidden? false
                            :tag-list-hidden? false
                            :source-panel-hidden? false
                            :tag-list-scroll-state-atom (dependable-atom/atom {:x 0 :y 0})
                            :scroll-state-atom (dependable-atom/atom
                                                (centered-scroll initial-viewport-width initial-canvas-height
                                                                 (:width initial-content) (:height initial-content)))
                            :source-scroll-state-atom (dependable-atom/atom {:x 0 :y 0})
                            :last-window-width initial-viewport-width
                            :last-window-height initial-viewport-height
                            :canvas-width initial-viewport-width
                            :canvas-height initial-canvas-height
                            :simulation-running? false
                            :simulation-error nil
                            :layout layout
                            :node-distance graph-node-distance
                            :position-lock (Object.)}
                           (tag/initial-state)))]
    (copy-positions! (:positions layout) (nth front-segments 0) node-count)
    (if (pos? node-count)
      (do
        (swap! state-atom assoc :simulation-running? true)
        (start-simulation! layout state-atom graph-node-distance
                           simulation-total-iterations simulation-chunk-size
                           (max 0.01 (* 0.001 graph-node-distance))))
      (swap! state-atom assoc
             :settled? true
             :positions-array (float-array 0)
             :simulation-running? false))
    (with-meta
      (fn [_dependency-graph]
        (let [state @state-atom
              {:keys [settled? last-window-width last-window-height scroll-state-atom
                      canvas-width canvas-height]} state
              [viewport-width viewport-height] (current-viewport-size graph-canvas-width graph-canvas-height)
              new-canvas-width viewport-width
              new-canvas-height viewport-height]
          (when (and last-window-width
                     (or (not= viewport-width last-window-width)
                         (not= viewport-height last-window-height)))
            (swap! state-atom assoc
                   :last-window-width viewport-width
                   :last-window-height viewport-height))
          (when (or (not= new-canvas-width canvas-width)
                    (not= new-canvas-height canvas-height))
            ;; Keep the view centered when the area where the graph is drawn
            ;; changes size, for example when the source panel is opened.
            (swap! scroll-state-atom
                   (fn [scroll]
                     (-> scroll
                         (update :x + (/ (- (double new-canvas-width) (double canvas-width)) 2.0))
                         (update :y + (/ (- (double new-canvas-height) (double canvas-height)) 2.0)))))
            (swap! state-atom assoc
                   :canvas-width new-canvas-width
                   :canvas-height new-canvas-height))
          (when-not settled?
            (animation/time!)
            (animation/swap-state! animation/set-wake-up animation-wake-up-milliseconds))
          (when (:group-layout? @state-atom)
            (let [state @state-atom
                  signature (current-group-layout-signature state)]
              ;; Generate the layout from scratch whenever the selection that
              ;; determines the grouping changes. Without a group selection
              ;; the signature is [:monolithic] and this generates the
              ;; regular monolithic layout.
              (when (not= signature (:group-layout-signature state))
                (apply-group-layout! state-atom signature))))
          (spring-scene state-atom)))
      {::state-atom state-atom})))

(defn analyze! [source-directory]
  (def clj-kondo-analysis (clojure-scope/clj-kondo-analysis source-directory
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
  ;; (reset! state/file-name "temp/mappa-state.edn")
  ;; (analyze! "/Users/jukka/src/mappa/src")

  (reset! state/file-name "temp/clojure-scope-state.edn")
  (analyze! "src")
  [spring-view (:dependency-graph analysis #_core-analysis)])

#_(application/def-start tagging-view-demo)
(application/def-start spring-view-demo)
#_(application/def-start animation-demo)

#_(when (deref mappa/event-channel-atom)
    (clojure.core.async/>!! @mappa/event-channel-atom
                            {:type :reset}))
