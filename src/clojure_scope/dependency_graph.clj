(ns clojure-scope.dependency-graph
  (:require
   [clojure-scope.async-renderer :as async-renderer]
   [clojure-scope.call-tree :as call-tree]
   [clojure-scope.chip :as chip]
   [clojure-scope.chip-selection :as chip-selection]
   [clojure-scope.clipboard :as clipboard]
   [clojure-scope.clodin-spring-layout :as clodin-spring-layout]
   [clojure-scope.core :as clojure-scope]
   [clojure-scope.group-layout :as group-layout]
   [clojure-scope.namespace-filter :as namespace-filter]
   [clojure-scope.neighbours :as neighbours]
   [clojure-scope.state :as state]
   [clojure-scope.tag :as tag]
   [clojure-scope.ui :as ui]
   [clojure-scope.var-filter :as var-filter]
   [clojure-scope.var-metadata :as var-metadata]
   [clojure.set :as set]
   [clojure.string :as string]
   [clojure.test :refer [deftest is testing]]
   [flow-gl.graphics.font :as font]
   [flow-gl.gui.animation :as animation]
   [flow-gl.gui.keyboard :as keyboard]
   [flow-gl.gui.path :as path]
   [flow-gl.gui.polygon :as polygon]
   [flow-gl.gui.scene-graph :as scene-graph]
   [flow-gl.gui.visuals :as visuals]
   [fungl.application :as application]
   [fungl.color :as color]
   [fungl.component.text-area :as text-area]
   [fungl.dependable-atom :as dependable-atom]
   [fungl.layout :as layout]
   [fungl.layout.placing :as placing]
   [fungl.layouts :as layouts]
   [fungl.view-compiler :as view-compiler]
   [medley.core :as medley])
  (:import
   (java.awt BasicStroke Color Graphics2D RenderingHints)
   (java.awt.geom Ellipse2D$Double Path2D$Double Rectangle2D$Double)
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
                     :monospaced-font (font/create-by-name "AndaleMono" #_"CourierNewPSMT" (* 0.8 size))}]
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

(declare clear-var-selection! apply-group-layout!
         current-group-layout-signature drag-event-handler
         cart-tab-content toggle-filter-panel! tabbed-panel
         toggle-visualization-option! visualization-flag
         spring-view-keyboard-event-handler
         filter-panel-height
         set-filter-panel-height! set-filter-panel-height-dragging!
         panel-height-at-event event-y-coordinate
         group-bounding-boxes source-code-for-var focus-graph!)

(def ^:private keyboard-shortcuts
  "The keyboard shortcuts of the graph view. The handlers and the button labels
  both read the key from this map, so changing a key here changes both."
  {:clear-selection :escape
   :relayout :space
   :toggle-panel :f
   :toggle-var-labels :d
   :increase-font-size :minus
   :decrease-font-size :slash
   :meta-modifier :meta})

(defn- shortcut-key
  [action]
  (get keyboard-shortcuts action))

(defn- shortcut-pressed?
  [event action]
  (and (= :key-pressed (:type event))
       (= (shortcut-key action) (:key event))))

(defn- shortcut-label
  "Returns the button label with the shortcut key appended in parentheses."
  [label action]
  (str label " (" (name (shortcut-key action)) ")"))

(deftest test-shortcut-label-follows-keyboard-shortcuts
  (is (= "close (f)" (shortcut-label "close" :toggle-panel)))
  (is (= "open (f)" (shortcut-label "open" :toggle-panel)))
  (is (= "var labels (d)" (shortcut-label "var labels" :toggle-var-labels)))
  (with-redefs [keyboard-shortcuts (assoc keyboard-shortcuts :toggle-panel :p)]
    (is (= "close (p)" (shortcut-label "close" :toggle-panel)))
    (let [state-atom (dependable-atom/atom {:filter-panel-hidden? false
                                            :version 0})]
      (is (= :stop-propagation
             (spring-view-keyboard-event-handler
              state-atom
              nil
              {:type :key-pressed
               :key :p
               :phase :ascent})))
      (is (true? (:filter-panel-hidden? @state-atom))))))

(defn spring-view-keyboard-event-handler [state-atom _node event]
  (cond
    (and (shortcut-pressed? event :clear-selection)
         (not= :descent (:phase event)))
    (do
      (clear-var-selection! state-atom)
      :stop-propagation)

    (and (shortcut-pressed? event :relayout)
         (not (:is-auto-repeat event))
         (not (:handled? event)))
    (do
      (apply-group-layout! state-atom
                           (current-group-layout-signature @state-atom)
                           false
                           true)
      event)

    (and (shortcut-pressed? event :toggle-panel)
         (not= :descent (:phase event))
         (not (:is-auto-repeat event))
         (not (:handled? event))
         (not (:meta? event))
         (not (:control? event))
         (not (:alt? event)))
    (do
      (toggle-filter-panel! state-atom)
      :stop-propagation)

    (and (shortcut-pressed? event :toggle-var-labels)
         (not= :descent (:phase event))
         (not (:is-auto-repeat event))
         (not (:handled? event))
         (not (:meta? event))
         (not (:control? event))
         (not (:alt? event)))
    (do
      (toggle-visualization-option! state-atom :show-var-labels?)
      :stop-propagation)

    (and (or (:meta? event) (:control? event))
         (shortcut-pressed? event :increase-font-size))
    (do
      (change-font-size! state-atom font-size-step)
      :stop-propagation)

    (and (or (:meta? event) (:control? event))
         (shortcut-pressed? event :decrease-font-size))
    (do
      (change-font-size! state-atom (- font-size-step))
      :stop-propagation)

    (shortcut-pressed? event :meta-modifier)
    (do
      (swap! state-atom assoc :meta-down? true)
      event)

    (and (= :key-released (:type event))
         (= (shortcut-key :meta-modifier) (:key event)))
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

(deftest test-escape-does-not-clear-the-chip-selections
  (let [state-atom (dependable-atom/atom
                    (-> {:selected-index 1
                         :selected-var ["example.a" "x"]
                         :version 0}
                        (chip-selection/with-selected-tag-ids :group-layout #{1 2})
                        (chip-selection/with-selected-namespaces :filters #{"example.a"})))]
    (is (= :stop-propagation
           (spring-view-keyboard-event-handler state-atom
                                               nil
                                               {:type :key-pressed
                                                :key :escape})))
    (is (nil? (:selected-var @state-atom)))
    (is (= #{1 2} (chip-selection/tag-ids @state-atom :group-layout)))
    (is (= #{"example.a"} (chip-selection/namespaces @state-atom :filters)))))

(deftest test-f-key-toggles-the-panel
  (let [state-atom (dependable-atom/atom {:filter-panel-hidden? false
                                          :version 0})
        f-key {:type :key-pressed
               :key :f
               :phase :ascent}]
    (is (= :stop-propagation
           (spring-view-keyboard-event-handler state-atom nil f-key)))
    (is (true? (:filter-panel-hidden? @state-atom)))
    (is (= :stop-propagation
           (spring-view-keyboard-event-handler state-atom nil f-key)))
    (is (false? (:filter-panel-hidden? @state-atom)))))

(deftest test-f-key-does-not-toggle-the-panel-during-the-descent
  (let [state-atom (dependable-atom/atom {:filter-panel-hidden? false
                                          :version 0})]
    (is (= {:type :key-pressed
            :key :f
            :phase :descent}
           (spring-view-keyboard-event-handler state-atom
                                               nil
                                               {:type :key-pressed
                                                :key :f
                                                :phase :descent})))
    (is (false? (:filter-panel-hidden? @state-atom)))))

(deftest test-f-key-with-a-command-key-does-not-toggle-the-panel
  (let [state-atom (dependable-atom/atom {:filter-panel-hidden? false
                                          :version 0})]
    (is (= {:type :key-pressed
            :key :f
            :meta? true}
           (spring-view-keyboard-event-handler state-atom
                                               nil
                                               {:type :key-pressed
                                                :key :f
                                                :meta? true})))
    (is (false? (:filter-panel-hidden? @state-atom)))))

(deftest test-d-key-toggles-the-var-labels
  (let [state-atom (dependable-atom/atom {:version 0})
        d-key {:type :key-pressed
               :key :d
               :phase :ascent}]
    (is (false? (visualization-flag @state-atom :show-var-labels?)))
    (is (= :stop-propagation
           (spring-view-keyboard-event-handler state-atom nil d-key)))
    (is (true? (visualization-flag @state-atom :show-var-labels?)))
    (is (= :stop-propagation
           (spring-view-keyboard-event-handler state-atom nil d-key)))
    (is (false? (visualization-flag @state-atom :show-var-labels?)))))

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
                     :version 0})]
    (spring-view-keyboard-event-handler state-atom
                                        nil
                                        {:type :key-pressed
                                         :key :space})
    (is (= [:monolithic] (:group-layout-signature @state-atom)))
    (is (= 4 (count (:positions-array @state-atom))))))

(deftest test-space-regenerates-and-replaces-the-cached-layout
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
                     :version 0})
        generated-layouts (atom [[[0.0 0.0] [10.0 0.0]]
                                 [[0.0 0.0] [0.0 10.0]]])
        generation-count (atom 0)]
    (with-redefs [group-layout/group-layout-positions
                  (fn [& _]
                    (let [generation @generation-count]
                      (swap! generation-count inc)
                      (nth @generated-layouts generation)))]
      (spring-view-keyboard-event-handler state-atom nil
                                          {:type :key-pressed
                                           :key :space})
      (is (= 1 @generation-count))
      (let [first-positions (vec (:positions-array @state-atom))]
        (spring-view-keyboard-event-handler state-atom nil
                                            {:type :key-pressed
                                             :key :space})
        (is (= 2 @generation-count))
        (is (not= first-positions (vec (:positions-array @state-atom))))
        (testing "the new layout is kept in the cache"
          (with-redefs [group-layout/group-layout-positions
                        (fn [& _]
                          (throw (ex-info "should use the regenerated cached layout" {})))]
            (apply-group-layout! state-atom
                                 (current-group-layout-signature @state-atom))
            (is (= (vec (:positions-array @state-atom))
                   (vec (:positions-array @state-atom))))))))))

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
  (is (< (Math/abs (- (double (wheel-zoom-multiplier {:wheel-rotation -1}))
                      (double zoom-factor)))
         1.0e-9)))

(defn spring-view-mouse-event-handler [state-atom _node event]
  (if (contains? #{:mouse-pressed :mouse-moved :mouse-released}
                 (:type event))
    (drag-event-handler state-atom event)
    (cond
      (and (= :mouse-clicked (:type event))
           (not= :going-down (:handling-phase event)))
      (do
        (focus-graph!)
        (clear-var-selection! state-atom)
        :stop)

      (and (= :mouse-wheel-rotated
              (:type event))
           (:meta-down? @state-atom)
           (or (= :going-down
                  (:handling-phase event))
               (= :on-target
                  (:handling-phase event))))
      (let [{:keys [node-count canvas-width canvas-height
                    scroll-state-atom] :as state} @state-atom
            positions (current-position-array state)
            scroll @scroll-state-atom
            scale (or (:scale scroll) 1.0)
            zoom-multiplier (wheel-zoom-multiplier event)
            [new-scale new-scroll-x new-scroll-y]
            (anchored-zoom scale zoom-multiplier (:x event) (:y event)
                           (:x scroll) (:y scroll)
                           canvas-width canvas-height positions node-count)]
        ;; The scale lives in the scroll-state-atom, so zooming re-renders the
        ;; graph image and the label layer through their derivations and layout
        ;; instead of recompiling the views that only deref the state-atom.
        (swap! scroll-state-atom assoc :x new-scroll-x :y new-scroll-y
               :scale new-scale)
        :stop)

      :else
      event)))

;;; ---------------------------------------------------------------------------
;;; Native spring animation
;;; ---------------------------------------------------------------------------

(def ^:private graph-canvas-width 1000)
(def ^:private graph-canvas-height 1000)
(def ^:private zoom-factor 1.1)
(def ^:private minimum-zoom 0.5)
(def ^:private maximum-zoom 200.0)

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
(def ^:private selected-label-color [1.0 0.82 0.3])
(def ^:private selected-label-box-fill-color [1.0 1.0 1.0 0.2])
(def ^:private cart-label-box-fill-color [1.0 1.0 1.0 0.0])
(def ^:private selected-label-box-border-color [1.0 1.0 1.0 1.0])
(def ^:private selected-label-box-line-width 2)
(def ^:private selected-label-box-margin 5)
(def ^:private selected-label-box-corner-arc-radius 20)
(def ^:private selected-var-tab-ids
  "The tabs that show the selected var."
  #{:tags :neighbours})
(def ^:private cart-node-color (Color. 255 255 255))

(defn- state-scale
  "Returns the zoom scale. It lives in the scroll-state-atom; fall back to the
  state for callers (tests) that keep it there."
  [state]
  (or (some-> (:scroll-state-atom state) deref :scale)
      (:scale state)
      1.0))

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

(defn- copy-array-to-positions!
  [^floats source ^MemorySegment target node-count]
  (MemorySegment/copy source 0 target ValueLayout/JAVA_FLOAT 0
                      (int (element-count node-count))))

(defn- current-position-array
  "Returns the settled positions, or a snapshot of the current animation
  front buffer. The snapshot keeps the content size and the drawing of one
  frame consistent even when the simulation publishes a newer frame."
  ^floats [state]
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

(defn- graph-color
  "Returns an AWT color from an [red green blue] or [red green blue alpha]
  color vector with channel values in the range 0.0 to 1.0."
  [color-values]
  (let [[red green blue alpha] color-values]
    (Color. (float red)
            (float green)
            (float blue)
            (float (or alpha 1.0)))))

(deftest test-graph-color
  (is (= (Color. (float 0.25) (float 0.5) (float 0.75))
         (graph-color [0.25 0.5 0.75])))
  (is (= (Color. (float 0.25) (float 0.5) (float 0.75) (float 0.5))
         (graph-color [0.25 0.5 0.75 0.5]))))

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

(defn- cart-node-indices
  "Returns the node indices of the vars in the cart."
  [state]
  (into #{}
        (keep (fn [var]
                (var-index state var)))
        (:cart state)))

(deftest test-cart-node-indices
  (is (= #{1} (cart-node-indices {:vars [:a :b :c]
                                  :cart [:b]})))
  (is (= #{0 2} (cart-node-indices {:vars [:a :b :c]
                                    :cart [:a :c :missing]})))
  (is (= #{} (cart-node-indices {:vars [:a :b :c]}))))

(defn- var-label-color
  "Returns the color of the label of the var."
  [state var]
  (get (:namespace-colors state)
       (var-namespace var)
       [1.0 1.0 1.0]))

(defn- node-label-color
  "Returns the color of the label of the node."
  [state node-index]
  (var-label-color state (nth (:vars state) node-index)))

(deftest test-node-label-color
  (let [state {:vars [["example.a" "x"] ["example.b" "y"]]
               :cart [["example.b" "y"]]
               :selected-index 0
               :namespace-colors {"example.a" [0.1 0.2 0.3]
                                  "example.b" [0.4 0.5 0.6]}}]
    (testing "the selected var uses its namespace color"
      (is (= [0.1 0.2 0.3] (node-label-color state 0))))
    (testing "the vars in the cart use their namespace color"
      (is (= [0.4 0.5 0.6] (node-label-color state 1))))
    (testing "the other vars use the namespace color"
      (is (= [0.4 0.5 0.6]
             (node-label-color (dissoc state :cart) 1))))))

(defn- group-layout-node-indices
  "Returns the indices of the nodes that belong to the groups selected on the
  group layout tab. Without a selection every node belongs to the only group."
  [state]
  (let [selected-namespaces (chip-selection/namespaces state :group-layout)
        selected-tag-ids (chip-selection/tag-ids state :group-layout)
        selected-defining-forms (chip-selection/defining-forms state :group-layout)
        selected-visibilities (chip-selection/visibilities state :group-layout)
        selected-index-sets (remove nil?
                                    [(when (seq selected-tag-ids)
                                       (tag/tag-var-indices-for-tag-ids
                                        (:vars state)
                                        (:tag-associations state)
                                        (:tags state)
                                        selected-tag-ids))
                                     (when (seq selected-namespaces)
                                       (namespace-filter/var-indices-for-namespaces
                                        (:vars state)
                                        selected-namespaces))
                                     (when (seq selected-defining-forms)
                                       (var-filter/var-indices-for-defining-forms
                                        (:vars state)
                                        (:var-metadata state)
                                        selected-defining-forms))
                                     (when (seq selected-visibilities)
                                       (var-filter/var-indices-for-visibilities
                                        (:vars state)
                                        (:var-metadata state)
                                        selected-visibilities))])]
    (if (seq selected-index-sets)
      (vec (sort (apply set/union selected-index-sets)))
      (vec (range (count (:vars state)))))))

(deftest test-group-layout-node-indices
  (let [base {:vars [["example.a" "x"] ["example.b" "y"] ["example.a" "z"]]
              :tags [{:id 1 :label "first"}
                     {:id 2 :label "second"}]
              :tag-associations {["example.a" "x"] #{1}
                                 ["example.b" "y"] #{2}}}]
    (testing "every node belongs to the layout without a selection"
      (is (= [0 1 2] (group-layout-node-indices base))))
    (testing "the nodes of the selected tags are laid out"
      (is (= [0]
             (group-layout-node-indices
              (chip-selection/with-selected-tag-ids base :group-layout #{1}))))
      (is (= [0 1]
             (group-layout-node-indices
              (chip-selection/with-selected-tag-ids base :group-layout #{1 2})))))
    (testing "the nodes of the selected namespaces are laid out"
      (is (= [0 2]
             (group-layout-node-indices
              (chip-selection/with-selected-namespaces base :group-layout #{"example.a"})))))
    (testing "the selected tags and namespaces are all laid out"
      (is (= [0 1 2]
             (group-layout-node-indices
              (-> base
                  (chip-selection/with-selected-tag-ids :group-layout #{2})
                  (chip-selection/with-selected-namespaces :group-layout #{"example.a"}))))))
    (testing "the nodes with the selected defining forms and visibilities are laid out"
      (let [base (assoc base
                        :var-metadata {["example.a" "x"] {:defining-form "defn"
                                                          :visibility "public"}
                                       ["example.b" "y"] {:defining-form "def"
                                                          :visibility "private"}
                                       ["example.a" "z"] {:defining-form "defmacro"
                                                          :visibility "public"}})]
        (is (= [0 2]
               (group-layout-node-indices
                (chip-selection/with-selected-defining-forms
                  base :group-layout #{"defn" "defmacro"}))))
        (is (= [0 2]
               (group-layout-node-indices
                (chip-selection/with-selected-visibilities
                  base :group-layout #{"public"}))))
        (is (= [0 1 2]
               (group-layout-node-indices
                (-> base
                    (chip-selection/with-selected-defining-forms
                      :group-layout #{"def"})
                    (chip-selection/with-selected-visibilities
                      :group-layout #{"public"})))))))))

(defn- filtered-var-indices
  "Returns the indices of the vars that pass the filter tab selection. A var
  must have all the selected tags and belong to one of the selected namespaces.
  A var that has a disabled tag or namespace is hidden."
  [state]
  (let [selected-tag-ids (chip-selection/tag-ids state :filters)
        selected-namespaces (chip-selection/namespaces state :filters)
        selected-defining-forms (chip-selection/defining-forms state :filters)
        selected-visibilities (chip-selection/visibilities state :filters)
        disabled-tag-ids (chip-selection/disabled-tag-ids state :filters)
        disabled-namespaces (chip-selection/disabled-namespaces state :filters)
        disabled-defining-forms (chip-selection/disabled-defining-forms state :filters)
        disabled-visibilities (chip-selection/disabled-visibilities state :filters)
        selected-index-sets (remove nil?
                                    [(when (seq selected-tag-ids)
                                       (tag/tag-var-indices-for-all-tag-ids
                                        (:vars state)
                                        (:tag-associations state)
                                        (:tags state)
                                        selected-tag-ids))
                                     (when (seq selected-namespaces)
                                       (namespace-filter/var-indices-for-namespaces
                                        (:vars state)
                                        selected-namespaces))
                                     (when (seq selected-defining-forms)
                                       (var-filter/var-indices-for-defining-forms
                                        (:vars state)
                                        (:var-metadata state)
                                        selected-defining-forms))
                                     (when (seq selected-visibilities)
                                       (var-filter/var-indices-for-visibilities
                                        (:vars state)
                                        (:var-metadata state)
                                        selected-visibilities))])
        selected-indices (if (seq selected-index-sets)
                           (apply set/intersection selected-index-sets)
                           (set (range (count (:vars state)))))
        disabled-indices (cond-> #{}
                           (seq disabled-tag-ids)
                           (into (tag/tag-var-indices-for-tag-ids (:vars state)
                                                                  (:tag-associations state)
                                                                  (:tags state)
                                                                  disabled-tag-ids))
                           (seq disabled-namespaces)
                           (into (namespace-filter/var-indices-for-namespaces
                                  (:vars state)
                                  disabled-namespaces))
                           (seq disabled-defining-forms)
                           (into (var-filter/var-indices-for-defining-forms
                                  (:vars state)
                                  (:var-metadata state)
                                  disabled-defining-forms))
                           (seq disabled-visibilities)
                           (into (var-filter/var-indices-for-visibilities
                                  (:vars state)
                                  (:var-metadata state)
                                  disabled-visibilities)))]
    (set/difference selected-indices disabled-indices)))

(deftest test-filtered-var-indices
  (let [base {:vars [["example.a" "x"] ["example.a" "y"] ["example.b" "z"]]
              :tags [{:id 1 :label "first"}
                     {:id 2 :label "second"}]
              :tag-associations {["example.a" "x"] #{1 2}
                                 ["example.a" "y"] #{1}
                                 ["example.b" "z"] #{2}}}]
    (testing "every var passes without a filter"
      (is (= #{0 1 2} (filtered-var-indices base))))
    (testing "a var must have all the selected tags"
      (is (= #{0}
             (filtered-var-indices
              (chip-selection/with-selected-tag-ids base :filters #{1 2}))))))
  (let [base {:vars [["example.a" "x"] ["example.a" "y"] ["example.b" "z"]]
              :tags [{:id 1 :label "first"}
                     {:id 2 :label "second"}]
              :tag-associations {["example.a" "x"] #{1}
                                 ["example.a" "y"] #{1}
                                 ["example.b" "z"] #{2}}}]
    (testing "a var must belong to one of the selected namespaces"
      (is (= #{0 1}
             (filtered-var-indices
              (chip-selection/with-selected-namespaces base :filters #{"example.a"})))))
    (testing "the selected tags and namespaces combine"
      (is (= #{0 1}
             (filtered-var-indices
              (-> base
                  (chip-selection/with-selected-tag-ids :filters #{1})
                  (chip-selection/with-selected-namespaces :filters #{"example.a"})))))
      (is (= #{}
             (filtered-var-indices
              (-> base
                  (chip-selection/with-selected-tag-ids :filters #{2})
                  (chip-selection/with-selected-namespaces :filters #{"example.a"}))))))
    (testing "a disabled tag hides the vars that have it"
      (is (= #{2}
             (filtered-var-indices
              (chip-selection/with-disabled-tag-ids base :filters #{1})))))
    (testing "a disabled namespace hides the vars in it"
      (is (= #{2}
             (filtered-var-indices
              (chip-selection/with-disabled-namespaces base :filters #{"example.a"}))))))
  (let [base {:vars [["example.a" "x"] ["example.a" "y"] ["example.b" "z"]]
              :var-metadata {["example.a" "x"] {:defining-form "defn"
                                                :visibility "public"}
                             ["example.a" "y"] {:defining-form "def"
                                                :visibility "private"}
                             ["example.b" "z"] {:defining-form "defn"
                                                :visibility "private"}}}]
    (testing "only the vars with the selected defining forms are visible"
      (is (= #{0 2}
             (filtered-var-indices
              (chip-selection/with-selected-defining-forms
                base :filters #{"defn"})))))
    (testing "only the vars with the selected visibilities are visible"
      (is (= #{1 2}
             (filtered-var-indices
              (chip-selection/with-selected-visibilities
                base :filters #{"private"})))))
    (testing "the filters combine"
      (is (= #{2}
             (filtered-var-indices
              (-> base
                  (chip-selection/with-selected-defining-forms :filters #{"defn"})
                  (chip-selection/with-selected-visibilities :filters #{"private"}))))))
    (testing "a disabled defining form hides its vars"
      (is (= #{1}
             (filtered-var-indices
              (chip-selection/with-disabled-defining-forms base :filters #{"defn"})))))
    (testing "a disabled visibility hides its vars"
      (is (= #{0}
             (filtered-var-indices
              (chip-selection/with-disabled-visibilities base :filters #{"private"})))))))

(deftest test-tests-are-hidden-by-default-on-the-filter-tab
  (let [base {:vars [["example.a" "x"] ["example.a" "test-x"]]
              :var-metadata {["example.a" "x"] {:defining-form "defn"
                                                :visibility "public"}
                             ["example.a" "test-x"] {:defining-form "deftest"
                                                     :visibility "public"}}}]
    (testing "deftest vars are hidden without a filter selection"
      (is (= #{0} (filtered-var-indices base))))
    (testing "tests can be shown by selecting deftest"
      (is (= #{1}
             (filtered-var-indices
              (chip-selection/with-selected-defining-forms
                base :filters #{"deftest"})))))
    (testing "tests can be shown by removing the default disabled form"
      (is (= #{0 1}
             (filtered-var-indices
              (chip-selection/with-disabled-defining-forms
                base :filters #{})))))))

(defn- visible-node-indices
  "Returns the indices of the nodes that are visible. A node is visible when it
  belongs to a group selected on the group layout tab and passes the filter tab
  selection. When show only cart is on and the cart is not empty, only the vars
  in the cart are visible. An empty cart does not hide all the vars."
  [state]
  (let [visible-indices (set/intersection (set (group-layout-node-indices state))
                                          (filtered-var-indices state))]
    (if (and (:show-only-cart? state)
             (seq (:cart state)))
      (set/intersection visible-indices (cart-node-indices state))
      visible-indices)))

(deftest test-visible-node-indices
  (let [base {:vars [["example.a" "x"] ["example.a" "y"] ["example.b" "z"]]
              :tags [{:id 1 :label "first"}
                     {:id 2 :label "second"}]
              :tag-associations {["example.a" "x"] #{1}
                                 ["example.a" "y"] #{1}
                                 ["example.b" "z"] #{2}}}]
    (testing "without selections every node is visible"
      (is (= #{0 1 2} (visible-node-indices base))))
    (testing "only the nodes of the selected groups are visible"
      (is (= #{0 1}
             (visible-node-indices
              (chip-selection/with-selected-namespaces base :group-layout #{"example.a"})))))
    (testing "the filters hide nodes of the visible groups"
      (is (= #{0 1}
             (visible-node-indices
              (-> base
                  (chip-selection/with-selected-namespaces :group-layout #{"example.a"})
                  (chip-selection/with-selected-tag-ids :filters #{1}))))))
    (testing "a filter does not make nodes of unselected groups visible"
      (is (= #{}
             (visible-node-indices
              (-> base
                  (chip-selection/with-selected-namespaces :group-layout #{"example.b"})
                  (chip-selection/with-selected-tag-ids :filters #{1}))))))
    (testing "only the vars in the cart are visible when show only cart is on"
      (is (= #{0 1}
             (visible-node-indices
              (assoc base
                     :show-only-cart? true
                     :cart [["example.a" "x"] ["example.a" "y"]]))))
      (testing "an empty cart does not hide the vars"
        (is (= #{0 1 2}
               (visible-node-indices
                (assoc base
                       :show-only-cart? true
                       :cart []))))))))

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

(defn- cart-var-sort-key
  [var]
  (if (vector? var)
    [(str (first var)) (str (second var))]
    [(pr-str var)]))

(defn- sorted-cart-vars
  [cart]
  (sort-by cart-var-sort-key cart))

(defn- cart-list-content
  "Returns the cart contents in the order they are shown in the cart."
  [state]
  (vec (sorted-cart-vars (:cart state))))

(defn- source-code-content-key
  "Returns the identity of the code that the source view displays."
  [state]
  (let [selected-var (:selected-var state)]
    [selected-var (source-code-for-var selected-var)]))

(defn- reset-scroll!
  [scroll-state-atom]
  (when scroll-state-atom
    (reset! scroll-state-atom {:x 0 :y 0})))

(defn- reset-scrolls-for-content-changes!
  [previous-state new-state]
  (when (not= (cart-list-content previous-state)
              (cart-list-content new-state))
    (reset-scroll! (:cart-scroll-state-atom new-state)))
  (when (not= (source-code-content-key previous-state)
              (source-code-content-key new-state))
    (reset-scroll! (:source-scroll-state-atom new-state))))

(defn- swap-state-and-reset-scrolls!
  [state-atom function]
  (let [previous-state @state-atom
        new-state (swap! state-atom function)]
    (reset-scrolls-for-content-changes! previous-state new-state)
    new-state))

(defn- with-cart
  "Returns the state with the given cart and active var. The open tab is kept
  open. The show only cart filter is turned off when the cart becomes empty."
  [state cart active-var]
  (-> state
      (assoc :cart (vec cart)
             :selected-var active-var
             :selected-index (when active-var
                               (var-index state active-var)))
      (cond-> (empty? cart)
        (assoc :show-only-cart? false))
      (update :version inc)))

(defn- select-var!
  "Selects the var. If the var is already in the cart, only the active var
  changes and the cart is kept. Otherwise the cart becomes the var. The
  currently open tab is kept open."
  [state-atom var]
  (swap-state-and-reset-scrolls!
   state-atom
   (fn [state]
     (if (some #{var} (:cart state))
       (-> state
           (assoc :selected-var var
                  :selected-index (var-index state var))
           (update :version inc))
       (with-cart state [var] var)))))

(deftest test-select-var
  (let [state-atom (dependable-atom/atom {:vars [:a :b]
                                          :active-tab :filters
                                          :version 0})]
    (select-var! state-atom :b)
    (is (= {:cart [:b]
            :selected-var :b
            :selected-index 1
            :active-tab :filters}
           (select-keys @state-atom [:cart
                                     :selected-var
                                     :selected-index
                                     :active-tab]))))
  (testing "selecting a var already in the cart keeps the cart"
    (let [state-atom (dependable-atom/atom {:vars [:a :b :c]
                                            :cart [:c :a]
                                            :selected-var :c
                                            :selected-index 2
                                            :active-tab :group-layout
                                            :version 0})]
      (select-var! state-atom :a)
      (is (= {:cart [:c :a]
              :selected-var :a
              :selected-index 0
              :active-tab :group-layout}
             (select-keys @state-atom [:cart
                                       :selected-var
                                       :selected-index
                                       :active-tab]))))))

(defn- toggle-cart-var!
  "Adds the var to the cart or removes it when it is in the cart. The added
  var becomes the active var. When the active var is removed, the last var of
  the cart becomes active."
  [state-atom var]
  (swap-state-and-reset-scrolls!
   state-atom
   (fn [state]
     (let [cart (:cart state [])
           in-cart? (boolean (some #{var} cart))
           cart (if in-cart?
                  (vec (remove #{var} cart))
                  (conj cart var))
           active-var (cond
                        (not in-cart?) var
                        (= var (:selected-var state)) (last cart)
                        :else (:selected-var state))]
       (with-cart state cart active-var)))))

(deftest test-toggle-cart-var
  (let [state-atom (dependable-atom/atom {:vars [:a :b :c]
                                          :version 0})]
    (select-var! state-atom :a)
    (toggle-cart-var! state-atom :b)
    (is (= {:cart [:a :b] :selected-var :b :selected-index 1}
           (select-keys @state-atom [:cart :selected-var :selected-index])))
    (testing "removing the active var activates the last var of the cart"
      (toggle-cart-var! state-atom :b)
      (is (= {:cart [:a] :selected-var :a :selected-index 0}
             (select-keys @state-atom [:cart :selected-var :selected-index]))))
    (testing "removing the last var empties the cart"
      (toggle-cart-var! state-atom :a)
      (is (= {:cart [] :selected-var nil :selected-index nil}
             (select-keys @state-atom [:cart :selected-var :selected-index]))))))

(defn- set-cart-vars!
  "Replaces the cart with the given vars. The last var becomes the active var."
  [state-atom vars]
  (let [cart (vec (distinct vars))]
    (swap-state-and-reset-scrolls!
     state-atom
     (fn [state]
       (with-cart state cart (last cart))))))

(deftest test-set-cart-vars
  (let [state-atom (dependable-atom/atom {:vars [:a :b :c]
                                          :show-only-cart? true
                                          :version 0})]
    (set-cart-vars! state-atom [:c :a :c])
    (is (= {:cart [:c :a] :selected-var :a :selected-index 0}
           (select-keys @state-atom [:cart :selected-var :selected-index])))
    (is (true? (:show-only-cart? @state-atom)))
    (testing "clearing the cart turns off the show only cart filter"
      (set-cart-vars! state-atom [])
      (is (= {:cart [] :selected-var nil :selected-index nil}
             (select-keys @state-atom [:cart :selected-var :selected-index])))
      (is (false? (:show-only-cart? @state-atom))))))

(defn- add-cart-vars!
  "Adds the vars that are not in the cart yet. The given var becomes the active
  var."
  [state-atom vars active-var]
  (swap-state-and-reset-scrolls!
   state-atom
   (fn [state]
     (let [cart (:cart state [])
           new-cart (into cart (remove (set cart) (distinct vars)))]
       (with-cart state new-cart active-var)))))

(deftest test-add-cart-vars
  (let [state-atom (dependable-atom/atom {:vars [:a :b :c]
                                          :cart [:a]
                                          :selected-var :a
                                          :version 0})]
    (add-cart-vars! state-atom [:b :c :b] :b)
    (is (= [:a :b :c] (:cart @state-atom)))
    (is (= :b (:selected-var @state-atom)))
    (is (= 1 (:selected-index @state-atom)))))

(defn- var-edge-pairs
  "Returns the edges as pairs of vars instead of pairs of node indices."
  [edges vars]
  (mapv (fn [[from-index to-index]]
          [(nth vars from-index)
           (nth vars to-index)])
        edges))

(deftest test-var-edge-pairs
  (is (= [[:a :b] [:b :c]]
         (var-edge-pairs [[0 1] [1 2]] [:a :b :c]))))

(defn- dependencies-by-var-for-edges
  "Returns the immediate dependencies of every var in the edges."
  [edges vars]
  (reduce (fn [dependencies [dependent dependency]]
            (update dependencies dependent (fnil conj []) dependency))
          {}
          (var-edge-pairs edges vars)))

(deftest test-dependencies-by-var-for-edges
  (is (= {:a [:b] :b [:c]}
         (dependencies-by-var-for-edges [[0 1] [1 2]] [:a :b :c]))))

(defn- dependents-by-var-for-edges
  "Returns the immediate dependents of every var in the edges."
  [edges vars]
  (reduce (fn [dependents [dependent dependency]]
            (update dependents dependency (fnil conj []) dependent))
          {}
          (var-edge-pairs edges vars)))

(deftest test-dependents-by-var-for-edges
  (is (= {:b [:a] :c [:b]}
         (dependents-by-var-for-edges [[0 1] [1 2]] [:a :b :c]))))

(defn- dependency-neighbours
  "Returns the dependencies of every node index."
  [node-count edges]
  (reduce (fn [neighbours [from-index to-index]]
            (update neighbours from-index (fnil conj []) to-index))
          (vec (repeat node-count []))
          edges))

(deftest test-dependency-neighbours
  (is (= [[1 2] [2] [] [0]]
         (dependency-neighbours 4 [[0 1] [0 2] [1 2] [3 0]]))))

(defn- dependent-neighbours
  "Returns the dependents of every node index."
  [node-count edges]
  (reduce (fn [neighbours [from-index to-index]]
            (update neighbours to-index (fnil conj []) from-index))
          (vec (repeat node-count []))
          edges))

(deftest test-dependent-neighbours
  (is (= [[3] [0] [0 1] []]
         (dependent-neighbours 4 [[0 1] [0 2] [1 2] [3 0]]))))

(defn- undirected-neighbours
  "Returns the neighbours of every node index in both directions."
  [node-count edges]
  (reduce (fn [neighbours [from-index to-index]]
            (-> neighbours
                (update from-index (fnil conj []) to-index)
                (update to-index (fnil conj []) from-index)))
          (vec (repeat node-count []))
          edges))

(deftest test-undirected-neighbours
  (is (= [[1 2 3] [0 2] [0 1] [0]]
         (undirected-neighbours 4 [[0 1] [0 2] [1 2] [3 0]]))))

(defn- nearest-hop-vars
  "Returns the vars that are the smallest number of hops away from the starting
  node so that not all of them are in the cart yet. Hop levels whose vars are
  all in the cart are skipped. Returns an empty vector when no new vars are
  reachable."
  [neighbours vars cart-var-set start-index]
  (loop [frontier #{start-index}
         visited #{start-index}]
    (let [next-nodes (into #{}
                           (mapcat (fn [node-index]
                                     (remove visited (nth neighbours node-index))))
                           frontier)]
      (cond
        (empty? next-nodes)
        []

        (every? #(contains? cart-var-set (nth vars %)) next-nodes)
        (recur next-nodes (into visited next-nodes))

        :else
        (mapv #(nth vars %) (sort next-nodes))))))

(deftest test-nearest-hop-vars
  (let [neighbours (dependency-neighbours 4 [[0 1] [1 2] [1 3]])
        vars [:a :b :c :d]]
    (testing "takes the first hop whose vars are not all in the cart"
      (is (= [:b] (nearest-hop-vars neighbours vars #{} 0)))
      (is (= [:c :d] (nearest-hop-vars neighbours vars #{:b} 0)))
      (is (= [:c :d] (nearest-hop-vars neighbours vars #{:b :c} 0))))
    (testing "returns nothing when all reachable vars are in the cart"
      (is (= [] (nearest-hop-vars neighbours vars #{:b :c :d} 0))))
    (testing "returns nothing when there are no neighbours"
      (is (= [] (nearest-hop-vars neighbours vars #{} 2))))))

(defn- add-neighbour-hop-vars!
  "Adds the var and the vars at the nearest hop distance in the given
  direction. The other vars of the hop are added only if some of them are not
  in the cart yet."
  [state-atom var direction]
  (let [state @state-atom
        node-count (count (:vars state))
        neighbours (case direction
                     :dependencies (dependency-neighbours node-count (:edges state))
                     :both (undirected-neighbours node-count (:edges state)))
        start-index (var-index state var)
        hop-vars (if (some? start-index)
                   (nearest-hop-vars neighbours
                                     (:vars state)
                                     (set (:cart state))
                                     start-index)
                   [])]
    (add-cart-vars! state-atom (into [var] hop-vars) var)))

(deftest test-add-neighbour-hop-vars
  (let [state-atom (dependable-atom/atom
                    {:vars [:a :b :c :d]
                     :edges [[0 1] [1 2] [1 3]]
                     :cart [:a]
                     :selected-var :a
                     :selected-index 0
                     :version 0})]
    (testing "adds the dependencies of the var"
      (add-neighbour-hop-vars! state-atom :a :dependencies)
      (is (= [:a :b] (:cart @state-atom))))
    (testing "skips the hop level that is already in the cart"
      (add-neighbour-hop-vars! state-atom :a :dependencies)
      (is (= [:a :b :c :d] (:cart @state-atom)))
      (is (= :a (:selected-var @state-atom))))
    (testing "adds dependencies and dependents with the both direction"
      (reset! state-atom {:vars [:a :b :c :d]
                          :edges [[0 1] [1 2] [1 3]]
                          :cart [:d]
                          :version 0})
      (add-neighbour-hop-vars! state-atom :a :both)
      (is (= [:d :a :b] (:cart @state-atom)))
      (add-neighbour-hop-vars! state-atom :a :both)
      (is (= [:d :a :b :c] (:cart @state-atom))))))

(defn- toggle-cart-vars!
  "Adds the vars that are not in the cart and removes the ones that are. The
  last added var becomes the active var."
  [state-atom vars]
  (swap-state-and-reset-scrolls!
   state-atom
   (fn [state]
     (let [boxed (vec (distinct vars))
           boxed-set (set boxed)
           cart (:cart state [])
           remaining (vec (remove boxed-set cart))
           added (vec (remove (set cart) boxed))
           cart (into remaining added)
           active-var (cond
                        (seq added) (last added)
                        (some #{(:selected-var state)} cart) (:selected-var state)
                        :else (last cart))]
       (with-cart state cart active-var)))))

(deftest test-toggle-cart-vars
  (let [state-atom (dependable-atom/atom {:vars [:a :b :c :d]
                                          :version 0})]
    (select-var! state-atom :a)
    (toggle-cart-vars! state-atom [:b :c])
    (is (= {:cart [:a :b :c] :selected-var :c}
           (select-keys @state-atom [:cart :selected-var])))
    (testing "toggling removes the vars that are in the cart"
      (toggle-cart-vars! state-atom [:b :d])
      (is (= {:cart [:a :c :d] :selected-var :d}
             (select-keys @state-atom [:cart :selected-var]))))))

(defn- activate-cart-var!
  "Makes the var the active var of the cart."
  [state-atom var]
  (when (some #{var} (:cart @state-atom))
    (swap-state-and-reset-scrolls!
     state-atom
     (fn [state]
       (-> state
           (assoc :selected-var var
                  :selected-index (var-index state var))
           (update :version inc))))))

(deftest test-activate-cart-var
  (let [state-atom (dependable-atom/atom {:vars [:a :b :c]
                                          :cart [:a :b]
                                          :selected-var :b
                                          :selected-index 1
                                          :version 0})]
    (activate-cart-var! state-atom :a)
    (is (= {:selected-var :a :selected-index 0}
           (select-keys @state-atom [:selected-var :selected-index])))
    (testing "a var that is not in the cart can not be activated"
      (activate-cart-var! state-atom :c)
      (is (= :a (:selected-var @state-atom))))))

(deftest test-scroll-resets-when-displayed-content-changes
  (let [var-x ["example.a" "x"]
        var-y ["example.a" "y"]
        state-atom-for
        (fn []
          (dependable-atom/atom
           {:vars [var-x var-y]
            :cart [var-x var-y]
            :selected-var var-x
            :selected-index 0
            :cart-scroll-state-atom (dependable-atom/atom {:x 10 :y -20})
            :source-scroll-state-atom (dependable-atom/atom {:x 15 :y -30})
            :version 0}))
        scrolls (fn [state-atom]
                  {:cart @(:cart-scroll-state-atom @state-atom)
                   :source @(:source-scroll-state-atom @state-atom)})]
    (testing "changing the active var resets the source code scroll"
      (let [state-atom (state-atom-for)]
        (activate-cart-var! state-atom var-y)
        (is (= {:cart {:x 10 :y -20}
                :source {:x 0 :y 0}}
               (scrolls state-atom)))))
    (testing "changing the cart resets the cart list scroll"
      (let [state-atom (state-atom-for)]
        (toggle-cart-var! state-atom var-y)
        (is (= {:cart {:x 0 :y 0}
                :source {:x 15 :y -30}}
               (scrolls state-atom)))))
    (testing "selecting the same single var keeps both scroll positions"
      (let [state-atom (dependable-atom/atom
                        {:vars [var-x]
                         :cart [var-x]
                         :selected-var var-x
                         :selected-index 0
                         :cart-scroll-state-atom (dependable-atom/atom {:x 10 :y -20})
                         :source-scroll-state-atom (dependable-atom/atom {:x 15 :y -30})
                         :version 0})]
        (select-var! state-atom var-x)
        (is (= {:cart {:x 10 :y -20}
                :source {:x 15 :y -30}}
               (scrolls state-atom)))))))

(defn- clear-var-selection!
  "Clears the cart and the selected var. The chip selections are not affected."
  [state-atom]
  (swap-state-and-reset-scrolls!
   state-atom
   (fn [state]
     (if (or (:selected-index state)
             (:selected-var state)
             (seq (:cart state)))
       (-> state
           (assoc :cart []
                  :selected-index nil
                  :selected-var nil
                  :drag-start nil
                  :drag-current nil
                  :dragging? false
                  :active-tab (if (contains? selected-var-tab-ids
                                             (:active-tab state))
                                :group-layout
                                (:active-tab state)))
           (update :version inc))
       state))))

(deftest test-clear-var-selection
  (let [state-atom (dependable-atom/atom {:vars [:a :b]
                                          :cart [:a :b]
                                          :selected-var :b
                                          :selected-index 1
                                          :active-tab :tags
                                          :version 0})]
    (clear-var-selection! state-atom)
    (is (= {:cart [] :selected-var nil :selected-index nil :active-tab :group-layout}
           (select-keys @state-atom [:cart
                                     :selected-var
                                     :selected-index
                                     :active-tab])))))

(defn- current-group-layout-signature
  "Returns the groups selected on the group layout tab. The signature changes
  when the selected namespaces or tags change, so that the layout is then
  generated for the selected groups. Without a group selection the signature
  is [:monolithic]."
  [state]
  (let [selected-namespaces (vec (sort (chip-selection/namespaces state :group-layout)))
        selected-tag-ids (vec (sort (chip-selection/tag-ids state :group-layout)))
        selected-defining-forms (vec (sort (chip-selection/defining-forms state :group-layout)))
        selected-visibilities (vec (sort (chip-selection/visibilities state :group-layout)))]
    (if (or (seq selected-namespaces)
            (seq selected-tag-ids)
            (seq selected-defining-forms)
            (seq selected-visibilities))
      [:groups selected-namespaces selected-tag-ids
       selected-defining-forms selected-visibilities]
      [:monolithic])))

(deftest test-current-group-layout-signature
  (is (= [:groups ["example.a"] [] [] []]
         (current-group-layout-signature
          (chip-selection/with-selected-namespaces {} :group-layout #{"example.a"}))))
  (is (= [:groups ["example.a" "example.b"] [] [] []]
         (current-group-layout-signature
          (chip-selection/with-selected-namespaces
            {} :group-layout #{"example.b" "example.a"}))))
  (is (= [:groups [] [3] [] []]
         (current-group-layout-signature
          (chip-selection/with-selected-tag-ids {} :group-layout #{3}))))
  (is (= [:groups [] [1 2] [] []]
         (current-group-layout-signature
          (chip-selection/with-selected-tag-ids {} :group-layout #{2 1}))))
  (is (= [:groups ["example.a"] [1] [] []]
         (current-group-layout-signature
          (-> {}
              (chip-selection/with-selected-namespaces :group-layout #{"example.a"})
              (chip-selection/with-selected-tag-ids :group-layout #{1})))))
  (is (= [:groups [] [] ["defmacro" "defn"] ["private" "public"]]
         (current-group-layout-signature
          (-> {}
              (chip-selection/with-selected-defining-forms
                :group-layout #{"defn" "defmacro"})
              (chip-selection/with-selected-visibilities
                :group-layout #{"public" "private"})))))
  (is (= [:monolithic] (current-group-layout-signature {})))
  (testing "the filter tab does not affect the groups"
    (is (= [:monolithic]
           (current-group-layout-signature
            (chip-selection/with-selected-tag-ids {} :filters #{1}))))))

(defn- groups-for-state
  "Returns the group of every var. Without a group selection every var belongs
  to the same group, which makes the group layout a monolithic layout."
  [state]
  (let [selected-namespaces (chip-selection/namespaces state :group-layout)
        selected-tag-ids (chip-selection/tag-ids state :group-layout)
        selected-defining-forms (chip-selection/defining-forms state :group-layout)
        selected-visibilities (chip-selection/visibilities state :group-layout)]
    (cond
      (seq selected-namespaces)
      (group-layout/namespace-groups (:vars state))

      (seq selected-tag-ids)
      (group-layout/tag-groups-for-tag-ids (:vars state)
                                           (:tag-associations state)
                                           (:tags state)
                                           selected-tag-ids)

      (seq selected-defining-forms)
      (var-filter/defining-form-groups (:vars state) (:var-metadata state))

      (seq selected-visibilities)
      (var-filter/visibility-groups (:vars state) (:var-metadata state))

      :else
      (vec (repeat (count (:vars state)) :monolithic)))))

(deftest test-groups-for-state
  (let [vars [["example.a" "x"] ["example.b" "y"]]
        base {:vars vars
              :tags [{:id 1 :label "one"}
                     {:id 2 :label "two"}]
              :tag-associations {["example.a" "x"] #{1}
                                 ["example.b" "y"] #{2}}}]
    (testing "the vars are grouped by namespace when namespaces are selected"
      (is (= ["example.a" "example.b"]
             (groups-for-state
              (chip-selection/with-selected-namespaces base :group-layout #{"example.a"})))))
    (testing "the vars are grouped by the selected tags"
      (is (= [1 2]
             (groups-for-state
              (chip-selection/with-selected-tag-ids base :group-layout #{1 2})))))
    (testing "the vars are grouped by the selected defining forms"
      (is (= ["defn" "def"]
             (groups-for-state
              (-> base
                  (assoc :var-metadata {["example.a" "x"] {:defining-form "defn"}
                                        ["example.b" "y"] {:defining-form "def"}})
                  (chip-selection/with-selected-defining-forms
                    :group-layout #{"def" "defn"}))))))
    (testing "the vars are grouped by the selected visibilities"
      (is (= ["public" "private"]
             (groups-for-state
              (-> base
                  (assoc :var-metadata {["example.a" "x"] {:visibility "public"}
                                        ["example.b" "y"] {:visibility "private"}})
                  (chip-selection/with-selected-visibilities
                    :group-layout #{"public" "private"}))))))
    (testing "all vars belong to the same group when nothing is selected"
      (is (= [:monolithic :monolithic]
             (groups-for-state base))))
    (testing "an empty graph has no groups"
      (is (= [] (groups-for-state {:vars []}))))
    (testing "the filter tab does not affect the groups"
      (is (= [:monolithic :monolithic]
             (groups-for-state
              (chip-selection/with-selected-tag-ids base :filters #{1})))))))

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
  groups again gives the same layout. When regenerate? is true, a new spring
  layout is generated from a random starting position and the cached layout is
  replaced with it."
  ([cache-key node-count edges groups node-distance]
   (cached-group-layout-positions cache-key node-count edges groups node-distance false))
  ([cache-key node-count edges groups node-distance regenerate?]
   (let [cached-positions (when-not regenerate?
                            (get @group-layout-cache-atom cache-key))]
     (or cached-positions
         (let [positions (group-layout/group-layout-positions node-count
                                                              edges
                                                              groups
                                                              node-distance)]
           (swap! group-layout-cache-atom assoc cache-key positions)
           positions)))))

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
                                                          node-distance)))))
    (testing "regenerating replaces the cached layout"
      (let [generated-positions [[1.0 2.0] [3.0 4.0] [5.0 6.0]]]
        (with-redefs [group-layout/group-layout-positions
                      (fn [& _] generated-positions)]
          (is (identical? generated-positions
                          (cached-group-layout-positions cache-key
                                                         node-count
                                                         edges
                                                         groups
                                                         node-distance
                                                         true)))
          (is (identical? generated-positions
                          (cached-group-layout-positions cache-key
                                                         node-count
                                                         edges
                                                         groups
                                                         node-distance))))))))

(def ^:private layout-transition-stiffness 0.18)
(def ^:private layout-transition-damping 0.72)
(def ^:private layout-transition-settle-distance 0.05)
(def ^:private layout-transition-settle-speed 0.05)
(def ^:private layout-transition-maximum-iterations 1000)

(defn- advance-layout-transition!
  "Moves the current positions one step towards the target positions with zero
  initial temperature, which means zero initial velocity. Returns the largest
  remaining distance and the largest speed before the step."
  [^floats current ^floats velocities ^floats target]
  (let [element-count (alength current)]
    (loop [element-index 0
           maximum-distance 0.0
           maximum-speed 0.0]
      (if (< element-index element-count)
        (let [distance (- (double (aget target element-index))
                          (double (aget current element-index)))
              speed (+ (* layout-transition-damping
                          (double (aget velocities element-index)))
                       (* layout-transition-stiffness distance))]
          (aset current element-index
                (float (+ (double (aget current element-index)) speed)))
          (aset velocities element-index (float speed))
          (recur (inc element-index)
                 (max maximum-distance (Math/abs distance))
                 (max maximum-speed (Math/abs speed))))
        [maximum-distance maximum-speed]))))

(deftest test-advance-layout-transition
  (let [current (float-array [0.0 0.0])
        velocities (float-array [0.0 0.0])
        target (float-array [10.0 -5.0])
        [maximum-distance maximum-speed]
        (advance-layout-transition! current velocities target)]
    (is (= 10.0 maximum-distance))
    (is (pos? maximum-speed))
    (testing "the first step starts from zero velocity"
      (is (< (aget current 0) 10.0))
      (is (> (aget current 1) -5.0)))
    (testing "the positions move towards the target"
      (is (pos? (aget current 0)))
      (is (neg? (aget current 1))))))

(defn- finish-layout-transition!
  [state-atom token ^floats current]
  (let [positions-array (aclone current)]
    (swap! state-atom
           (fn [state]
             (if (identical? token (:simulation-token state))
               (-> state
                   (assoc :settled? true
                          :positions-array positions-array
                          :simulation-running? false)
                   (update :version inc))
               state)))))

(defn- publish-layout-transition-frame!
  [state-atom token ^floats current node-count]
  (let [state @state-atom
        previous-index (long (:front-index state))
        target-index (long (mod (inc previous-index)
                                (count (:front-segments state))))
        target-segment (nth (:front-segments state) target-index)]
    (locking (:position-lock state)
      (copy-array-to-positions! current target-segment node-count))
    (swap! state-atom
           (fn [state]
             (if (identical? token (:simulation-token state))
               (-> state
                   (assoc :front-index target-index)
                   (update :version inc))
               state)))))

(defn- start-layout-transition!
  "Starts a layout simulation in a background thread that moves the positions
  from the currently displayed layout to the target layout. The simulation has
  zero temperature: it starts with zero velocity and no random movement. The
  UI thread keeps handling events and redraws the published front buffers."
  [state-atom ^floats target-positions]
  (let [state @state-atom
        node-count (long (:node-count state))
        element-count (int (element-count node-count))
        current (float-array element-count)
        velocities (float-array element-count)
        source (current-position-array state)
        token (Object.)]
    (System/arraycopy source 0 current 0
                      (int (Math/min (double (alength source))
                                     (double element-count))))
    (swap! state-atom assoc
           :simulation-token token
           :settled? false
           :simulation-running? true
           :positions-array nil)
    (doto (Thread.
           (fn []
             (try
               (loop [iteration 0]
                 (when (identical? token (:simulation-token @state-atom))
                   (let [[maximum-distance maximum-speed]
                         (advance-layout-transition! current velocities target-positions)]
                     (publish-layout-transition-frame! state-atom token current node-count)
                     (if (or (and (< maximum-distance layout-transition-settle-distance)
                                  (< maximum-speed layout-transition-settle-speed))
                             (>= iteration layout-transition-maximum-iterations))
                       (finish-layout-transition! state-atom token current)
                       (do
                         (Thread/sleep (long animation-wake-up-milliseconds))
                         (recur (inc iteration)))))))
               (catch Throwable throwable
                 (println "layout transition failed:" throwable)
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

(deftest test-start-layout-transition-moves-to-the-target
  (let [arena (Arena/ofShared)
        state-atom (dependable-atom/atom
                    {:node-count 2
                     :front-segments [(.allocate arena 16)]
                     :front-index 0
                     :positions-array (float-array [0.0 0.0 10.0 0.0])
                     :settled? true
                     :simulation-running? false
                     :simulation-token (Object.)
                     :position-lock (Object.)
                     :version 0})
        target (float-array [0.0 0.0 10.1 0.0])]
    (try
      (start-layout-transition! state-atom target)
      (loop [attempt 0]
        (when (and (< attempt 300)
                   (not (:settled? @state-atom)))
          (Thread/sleep 10)
          (recur (inc attempt))))
      (let [state @state-atom]
        (is (true? (:settled? state)))
        (is (false? (:simulation-running? state)))
        (is (= 4 (count (:positions-array state))))
        (is (< (Math/abs (- (double (aget ^floats (:positions-array state) 2))
                            10.1))
               0.1)))
      (finally
        (.close arena)))))

(defn- group-layout-target
  "Returns the positions and the size of the content for the selected groups
  with the current group spacing. When regenerate? is true, the layout is
  generated again from a random starting position and replaces the cached
  layout."
  ([state signature]
   (group-layout-target state signature false))
  ([state signature regenerate?]
   (let [node-count (count (:vars state))
         node-indices (group-layout-node-indices state)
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
                    (:node-distance state)
                    regenerate?)
         positions (group-layout/scale-group-distances positions
                                                       node-groups
                                                       (or (:group-spacing state) 1.0))
         [centroid-x centroid-y] (positions-centroid positions)
         positions-by-node-index (zipmap node-indices positions)
         positions-array (float-array
                          (mapcat (fn [node-index]
                                    (let [[x y] (get positions-by-node-index
                                                     node-index
                                                     [centroid-x centroid-y])]
                                      [x y]))
                                  (range node-count)))
         {content-width :width content-height :height}
         (graph-content-transform (:canvas-width state)
                                  (:canvas-height state)
                                  (interleaved-positions positions)
                                  (count node-indices)
                                  (state-scale state))]
     {:positions-array positions-array
      :content-width content-width
      :content-height content-height})))

(deftest test-group-layout-target-scales-the-group-spacing
  (let [state {:vars [["example.a" "x"] ["example.a" "y"] ["example.b" "z"] ["example.b" "w"]]
               :edges [[0 1] [1 2] [2 3]]
               :tags []
               :tag-associations {}
               :node-distance 10
               :canvas-width 1000
               :canvas-height 1000
               :scale 1.0
               :group-spacing 1.0
               :chip-selections {:group-layout {:namespaces #{"example.a" "example.b"}}}}
        signature [:groups ["example.a" "example.b"] [] [] []]
        target (group-layout-target state signature)]
    (is (= 8 (count (:positions-array target))))
    (is (pos? (:content-width target)))
    (is (pos? (:content-height target)))))

(defn- apply-group-layout!
  "Lays the groups selected for the layout out. Only the nodes of the selected
  groups are laid out. Without a group selection every node is in the same
  group, which produces the regular monolithic layout. The layout of a set of
  groups is generated only once and reused after that. When animate? is true,
  the layout is reached with a background simulation that starts from the
  currently displayed layout. When regenerate? is true, the spring layout is
  generated again from a random starting position and replaces the cached
  layout."
  ([state-atom signature]
   (apply-group-layout! state-atom signature false false))
  ([state-atom signature animate?]
   (apply-group-layout! state-atom signature animate? false))
  ([state-atom signature animate? regenerate?]
   (let [state @state-atom
         {:keys [positions-array content-width content-height]}
         (group-layout-target state signature regenerate?)
         group-spacing (or (:group-spacing state) 1.0)]
     (when (and (not animate?)
                (or (not= signature (:group-layout-signature state))
                    (not= group-spacing (:applied-group-spacing state))))
       (when-let [scroll-state-atom (:scroll-state-atom state)]
         ;; Preserve the zoom scale when the scroll is recentered for the new
         ;; layout.
         (reset! scroll-state-atom
                 (assoc (centered-scroll (:canvas-width state)
                                         (:canvas-height state)
                                         content-width content-height)
                        :scale (state-scale state)))))
     (if animate?
       (start-layout-transition! state-atom positions-array)
       (swap! state-atom
              (fn [state]
                (-> state
                    (assoc :positions-array positions-array
                           :settled? true
                           :simulation-running? false
                           :simulation-token (Object.))
                    (update :version inc)))))
     (swap! state-atom
            (fn [state]
              (-> state
                  (assoc :group-layout-signature signature
                         :applied-group-spacing group-spacing)
                  (update :version inc)))))))

(deftest test-apply-group-layout!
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
                     :chip-selections {:group-layout {:namespaces #{"example.a"}}}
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
                     :node-distance 10
                     :canvas-width 1000
                     :canvas-height 1000
                     :scale 1.0
                     :position-lock (Object.)
                     :simulation-token (Object.)
                     :chip-selections {:group-layout {:namespaces #{"example.a"}}}
                     :version 0})]
    (apply-group-layout! state-atom [:groups ["example.a"] []])
    (let [^floats positions (:positions-array @state-atom)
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
                     :version 0})]
    (apply-group-layout! state-atom
                         (current-group-layout-signature @state-atom))
    (let [state @state-atom]
      (is (= 6 (count (:positions-array state))))
      (is (every? (fn [coordinate]
                    (Double/isFinite (double coordinate)))
                  (:positions-array state)))
      (is (= [:monolithic] (:group-layout-signature state))))))

(defn- node-index-at-event
  [state visible-node-indices event]
  (when (and (number? (:local-x event))
             (number? (:local-y event)))
    (let [positions (current-position-array state)
          scroll @(:scroll-state-atom state)
          local-x (- (double (:local-x event)) (double (or (:x scroll) 0)))
          local-y (- (double (:local-y event)) (double (or (:y scroll) 0)))
          {:keys [scale translate-x translate-y]}
          (graph-content-transform (:canvas-width state) (:canvas-height state)
                                   positions (:node-count state) (state-scale state))
          hit-radius 10.0]
      (some (fn [node-index]
              (let [x (+ (double translate-x)
                         (* (double (aget positions (int (* 2 node-index)))) scale))
                    y (- (double translate-y)
                         (* (double (aget positions (int (inc (* 2 node-index))))) scale))]
                (when (<= (Math/hypot (- local-x x)
                                      (- local-y y))
                          hit-radius)
                  node-index)))
            visible-node-indices))))

(defn- drag-rectangle
  "Returns the rectangle spanned by two points."
  [[start-x start-y] [end-x end-y]]
  {:x (min start-x end-x)
   :y (min start-y end-y)
   :width (Math/abs (- (double end-x) (double start-x)))
   :height (Math/abs (- (double end-y) (double start-y)))})

(deftest test-drag-rectangle
  (is (= {:x 10 :y 20 :width 30.0 :height 40.0}
         (drag-rectangle [40 60] [10 20]))))

(defn- node-indices-in-rectangle
  "Returns the indices of the visible nodes that are inside the rectangle."
  [state visible-node-indices rectangle]
  (let [positions (current-position-array state)
        {:keys [scale translate-x translate-y]}
        (graph-content-transform (:canvas-width state) (:canvas-height state)
                                 positions (:node-count state) (state-scale state))]
    (filterv (fn [node-index]
               (let [x (+ (double translate-x)
                          (* (double (aget positions (int (* 2 node-index)))) scale))
                     y (- (double translate-y)
                          (* (double (aget positions (int (inc (* 2 node-index))))) scale))]
                 (and (<= (:x rectangle) x (+ (:x rectangle) (:width rectangle)))
                      (<= (:y rectangle) y (+ (:y rectangle) (:height rectangle))))))
             visible-node-indices)))

(deftest test-node-indices-in-rectangle
  (let [state {:canvas-width 1000
               :canvas-height 1000
               :node-count 2
               :scale 1.0
               :positions-array (float-array [0.0 0.0 10.0 0.0])}
        positions (current-position-array state)
        {:keys [translate-x translate-y scale]}
        (graph-content-transform 1000 1000 positions 2 1.0)
        content-position (fn [x y]
                           [(+ (double translate-x) (* (double x) scale))
                            (- (double translate-y) (* (double y) scale))])
        [first-x first-y] (content-position 0.0 0.0)
        [second-x second-y] (content-position 10.0 0.0)]
    (is (= [0 1]
           (node-indices-in-rectangle
            state
            [0 1]
            (drag-rectangle [(dec first-x) (inc second-y)]
                            [(inc second-x) (dec first-y)]))))
    (testing "a rectangle around only one node selects only it"
      (is (= [0]
             (node-indices-in-rectangle
              state
              [0 1]
              (drag-rectangle [(dec first-x) (inc first-y)]
                              [(inc first-x) (dec first-y)])))))))

(defn- panel-under-mouse?
  "Returns true when the mouse is over a node that is drawn on top of the
  graph, such as the tabbed panel."
  [event]
  (boolean (some (fn [node]
                   (pos? (long (or (:global-z node) 0))))
                 (:nodes-under-mouse event))))

(deftest test-panel-under-mouse
  (is (not (panel-under-mouse? {:nodes-under-mouse [{:global-z 0}]})))
  (is (panel-under-mouse? {:nodes-under-mouse [{:global-z 0}
                                               {:global-z 1}]}))
  (is (not (panel-under-mouse? {}))))

(defn- graph-content-point
  "Returns the position of the mouse event in the graph content coordinates.
  The graph content is scrolled by the scroll state."
  [state event]
  (let [scroll @(:scroll-state-atom state)]
    [(- (double (:local-x event)) (double (or (:x scroll) 0)))
     (- (double (:local-y event)) (double (or (:y scroll) 0)))]))

(defn- drag-event-handler
  "Handles the mouse events of the box selection on the graph. The events are
  handled on the whole spring view so that the box can be dragged also outside
  the graph content node."
  [state-atom event]
  (let [state @state-atom
        local-point? (and (number? (:local-x event))
                          (number? (:local-y event)))]
    (cond
      (and (:filter-panel-height-dragging? state)
           (= :mouse-moved (:type event))
           (number? (event-y-coordinate event)))
      (do
        (set-filter-panel-height! state-atom
                                  (panel-height-at-event state event))
        :stop)

      (and (:filter-panel-height-dragging? state)
           (= :mouse-released (:type event)))
      (do
        (set-filter-panel-height-dragging! state-atom false)
        :stop)

      (and (= :mouse-pressed (:type event))
           local-point?
           (not= :coming-up (:handling-phase event))
           (not (panel-under-mouse? event)))
      (let [point (graph-content-point state event)]
        (swap! state-atom assoc
               :drag-start point
               :drag-current point
               :dragging? false)
        event)

      (and (= :mouse-moved (:type event))
           local-point?
           (:drag-start state))
      (let [point (graph-content-point state event)
            start (:drag-start state)
            dragging? (or (:dragging? state)
                          (> (Math/hypot (- (double (first start))
                                            (double (first point)))
                                         (- (double (second start))
                                            (double (second point))))
                             5.0))]
        (swap! state-atom assoc
               :drag-current point
               :dragging? dragging?)
        (when dragging?
          (swap! state-atom update :version inc))
        (if dragging? :stop event))

      (and (= :mouse-released (:type event))
           local-point?)
      (let [{:keys [drag-start dragging?]} state
            point (graph-content-point state event)]
        (swap! state-atom assoc
               :drag-start nil
               :drag-current nil
               :dragging? false)
        (if (and dragging? drag-start)
          (let [rectangle (drag-rectangle drag-start point)
                vars (mapv (fn [node-index]
                             (nth (:vars state) node-index))
                           (node-indices-in-rectangle state
                                                      (visible-node-indices state)
                                                      rectangle))]
            (if (chip/command-click? event)
              (toggle-cart-vars! state-atom vars)
              (set-cart-vars! state-atom vars))
            :stop)
          (do
            (swap! state-atom update :version inc)
            event)))

      :else
      event)))

(deftest test-drag-event-handler-does-not-start-a-drag-over-a-panel
  (let [state-atom (dependable-atom/atom {:scroll-state-atom (dependable-atom/atom {:x 0 :y 0})
                                          :version 0})
        event {:type :mouse-pressed
               :local-x 100
               :local-y 100
               :handling-phase :on-target
               :nodes-under-mouse [{:global-z 0} {:global-z 1}]}]
    (is (= event (drag-event-handler state-atom event)))
    (is (nil? (:drag-start @state-atom)))))

(deftest test-drag-event-handler-follows-the-drag-outside-the-graph-content
  (let [state-atom (dependable-atom/atom
                    {:vars [["example.a" "x"] ["example.b" "y"]]
                     :positions-array (float-array [0.0 0.0 10.0 0.0])
                     :node-count 2
                     :canvas-width 1000
                     :canvas-height 700
                     :scale 1.0
                     :cart []
                     :selected-var nil
                     :scroll-state-atom (dependable-atom/atom {:x 100 :y 50})
                     :version 0})
        press {:type :mouse-pressed
               :local-x 110
               :local-y 60
               :handling-phase :going-down
               :nodes-under-mouse [{:global-z 0}]}
        move {:type :mouse-moved
              :local-x 1100
              :local-y 600
              :handling-phase :going-down
              :nodes-under-mouse [{:global-z 0}]}
        release {:type :mouse-released
                 :local-x 1100
                 :local-y 600
                 :handling-phase :going-down
                 :nodes-under-mouse [{:global-z 0}]}]
    (drag-event-handler state-atom press)
    (is (= [10.0 10.0] (:drag-start @state-atom)))
    (is (= :stop (drag-event-handler state-atom move)))
    (is (true? (:dragging? @state-atom)))
    (is (= :stop (drag-event-handler state-atom release)))
    (is (= [["example.a" "x"] ["example.b" "y"]]
           (:cart @state-atom)))))

(defn- graph-mouse-event-handler
  [state-atom visible-node-indices _node event]
  (if (and (= :mouse-clicked (:type event))
           (not= :going-down (:handling-phase event)))
    (let [state @state-atom
          node-index (node-index-at-event state visible-node-indices event)]
      (focus-graph!)
      (cond
        (nil? node-index)
        (clear-var-selection! state-atom)

        (and (:shift event) (chip/command-click? event))
        (add-neighbour-hop-vars! state-atom
                                 (nth (:vars state) node-index)
                                 :both)

        (:shift event)
        (add-neighbour-hop-vars! state-atom
                                 (nth (:vars state) node-index)
                                 :dependencies)

        (chip/command-click? event)
        (toggle-cart-var! state-atom (nth (:vars state) node-index))

        :else
        (select-var! state-atom (nth (:vars state) node-index)))
      :stop)
    event))

(declare visible-content-rect)

(defn- draw-graph!
  [state-atom ^floats positions visible-node-indices visible-edges
   ^Graphics2D graphics width height _version zoom]
  (let [{:keys [node-count selected-index canvas-width canvas-height
                dragging? drag-start drag-current] :as state} @state-atom]
    (when (pos? (long node-count))
      (let [{:keys [scale translate-x translate-y]}
            (graph-content-transform canvas-width canvas-height
                                     positions node-count zoom)
            line-path (Path2D$Double.)
            head-path (Path2D$Double.)
            node-shape (Ellipse2D$Double.)
            screen-x (fn [x] (+ (double translate-x) (* (double x) (double scale))))
            screen-y (fn [y] (- (double translate-y) (* (double y) (double scale))))
            ;; Cull the drawing to the visible part of the content so that
            ;; marlin is not handed paths and shapes that are off screen. The
            ;; draw coordinates are content coordinates; the visible content
            ;; rect comes from the scroll-state-atom.
            visible-rect (visible-content-rect @(:scroll-state-atom state)
                                               canvas-width canvas-height)
            left (double (:x visible-rect))
            top (double (:y visible-rect))
            right (+ left (double (:width visible-rect)))
            bottom (+ top (double (:height visible-rect)))
            on-screen? (fn [x y]
                         (and (<= left x right)
                              (<= top y bottom)))
            edge-off-screen? (fn [x1 y1 x2 y2]
                               (or (and (< x1 left) (< x2 left))
                                   (and (> x1 right) (> x2 right))
                                   (and (< y1 top) (< y2 top))
                                   (and (> y1 bottom) (> y2 bottom))))]

        (doseq [[from-index to-index] visible-edges]
          (let [x1 (screen-x (aget positions (int (* 2 from-index))))
                y1 (screen-y (aget positions (int (inc (* 2 from-index)))))
                x2 (screen-x (aget positions (int (* 2 to-index))))
                y2 (screen-y (aget positions (int (inc (* 2 to-index)))))]
            (when-not (edge-off-screen? x1 y1 x2 y2)
              (draw-arrow! line-path head-path x1 y1 x2 y2))))
        (let [old-clip (.getClip graphics)]
          (try
            (.clipRect graphics 0 0 (int width) (int height))
            (.setRenderingHint graphics RenderingHints/KEY_ANTIALIASING RenderingHints/VALUE_ANTIALIAS_ON)
            (.setStroke graphics (BasicStroke. 2.0))
            (doseq [[_group-key {:keys [x y width height]} group-color]
                    (group-bounding-boxes state
                                          (groups-for-state state)
                                          visible-node-indices
                                          positions
                                          translate-x
                                          translate-y
                                          scale)]
              (.setColor graphics (graph-color group-color))
              (.draw graphics
                     (Rectangle2D$Double. (double x)
                                          (double y)
                                          (double width)
                                          (double height))))
            (.setColor graphics edge-color)
            (.setStroke graphics (BasicStroke. 1.5))
            (.draw graphics line-path)
            (.fill graphics head-path)
            (let [node-diameter 10.0
                  node-radius (/ node-diameter 2)
                  cart-node-diameter 16.0
                  selected-node-diameter 26.0]
              (.setColor graphics node-color)
              (doseq [node-index visible-node-indices]
                (let [x (screen-x (aget positions (int (* 2 node-index))))
                      y (screen-y (aget positions (int (inc (* 2 node-index)))))]
                  (when (on-screen? x y)
                    (.setFrame node-shape (- x node-radius) (- y node-radius) node-diameter node-diameter)
                    (.fill graphics node-shape))))
              (when (and selected-index
                         (contains? visible-node-indices selected-index)
                         (< (long selected-index) (long node-count)))
                (let [x (screen-x (aget positions (int (* 2 selected-index))))
                      y (screen-y (aget positions (int (inc (* 2 selected-index)))))
                      radius (/ selected-node-diameter 2.0)]
                  (when (on-screen? x y)
                    (.setColor graphics selected-node-color)
                    (.setFrame node-shape (- x radius) (- y radius)
                               selected-node-diameter selected-node-diameter)
                    (.fill graphics node-shape))))
              (.setColor graphics cart-node-color)
              (doseq [node-index (cart-node-indices state)]
                (when (and (contains? visible-node-indices node-index)
                           (< (long node-index) (long node-count)))
                  (let [x (screen-x (aget positions (int (* 2 node-index))))
                        y (screen-y (aget positions (int (inc (* 2 node-index)))))
                        radius (/ cart-node-diameter 2.0)]
                    (when (on-screen? x y)
                      (.setFrame node-shape (- x radius) (- y radius)
                                 cart-node-diameter cart-node-diameter)
                      (.fill graphics node-shape)))))
              (when (and dragging? drag-start drag-current)
                (let [[start-x start-y] drag-start
                      [current-x current-y] drag-current]
                  (.setColor graphics (Color. 120 170 255 60))
                  (.fillRect graphics
                             (long (Math/min (double start-x) (double current-x)))
                             (long (Math/min (double start-y) (double current-y)))
                             (long (Math/abs (- (double current-x) (double start-x))))
                             (long (Math/abs (- (double current-y) (double start-y))))))))
            (finally
              (.setClip graphics old-clip))))))))

(declare create-label-node visible-content-rect)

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

(defn- handle-var-click!
  "Handles a click on a var together with the shift and command modifier
  keys. The var and the vars at its nearest hop are added to the cart. Returns
  true when the click was handled and false when the caller should handle the
  plain click."
  [state-atom var event]
  (cond
    (and (:shift event) (chip/command-click? event))
    (do
      (add-neighbour-hop-vars! state-atom var :both)
      true)

    (:shift event)
    (do
      (add-neighbour-hop-vars! state-atom var :dependencies)
      true)

    (chip/command-click? event)
    (do
      (toggle-cart-var! state-atom var)
      true)

    :else
    false))

(defn- label-mouse-event-handler
  [state-atom var _node event]
  ;; The click is handled only when the label is the target of the click, so
  ;; that a panel drawn on top of the graph gets the click instead.
  (let [clicked? (and (= :mouse-clicked (:type event))
                      (not= :going-down (:handling-phase event)))]
    (when clicked?
      (when (some? (var-index @state-atom var))
        (when-not (handle-var-click! state-atom var event)
          (select-var! state-atom var)))
      (focus-graph!))
    (if clicked?
      :stop
      event)))

(deftest test-label-click-selects-the-var
  (let [state-atom (dependable-atom/atom {:selected-index nil
                                          :selected-var nil
                                          :active-tab :group-layout
                                          :vars [:a :b]
                                          :version 0})]
    (is (= :stop
           (label-mouse-event-handler state-atom :a nil
                                      {:type :mouse-clicked})))
    (is (= {:cart [:a]
            :selected-index 0
            :selected-var :a
            :active-tab :group-layout}
           (select-keys @state-atom [:cart :selected-index :selected-var :active-tab])))
    (testing "selecting a var does not change the open tab"
      (swap! state-atom assoc :active-tab :cart)
      (label-mouse-event-handler state-atom :a nil {:type :mouse-clicked})
      (is (= :cart (:active-tab @state-atom))))
    (label-mouse-event-handler state-atom :b nil {:type :mouse-clicked})
    (is (= {:cart [:b]
            :selected-index 1
            :selected-var :b}
           (select-keys @state-atom [:cart :selected-index :selected-var])))
    (testing "a command click adds the var to the cart"
      (label-mouse-event-handler state-atom :a nil
                                 {:type :mouse-clicked
                                  :meta true})
      (is (= [:b :a] (:cart @state-atom)))
      (is (= :a (:selected-var @state-atom))))
    (clear-var-selection! state-atom)
    (is (nil? (:selected-index @state-atom)))
    (is (nil? (:selected-var @state-atom)))
    (is (= [] (:cart @state-atom)))
    (testing "clearing the selection keeps a tab that is still available open"
      (is (= :cart (:active-tab @state-atom))))))

(deftest test-shift-click-label-adds-the-nearest-hop-vars-to-the-cart
  (let [state-atom (dependable-atom/atom {:vars [:a :b :c :d]
                                          :edges [[0 1] [1 2] [1 3]]
                                          :cart [:d]
                                          :selected-var :d
                                          :selected-index 3
                                          :active-tab :cart
                                          :version 0})
        shift-click {:type :mouse-clicked
                     :shift true}]
    (testing "adds the dependencies of the clicked var"
      (label-mouse-event-handler state-atom :a nil shift-click)
      (is (= [:d :a :b] (:cart @state-atom)))
      (is (= :a (:selected-var @state-atom))))
    (testing "a second shift click adds the next hop and keeps the open tab"
      (label-mouse-event-handler state-atom :a nil shift-click)
      (is (= [:d :a :b :c] (:cart @state-atom)))
      (is (= :cart (:active-tab @state-atom))))))

(deftest test-shift-command-click-label-adds-dependencies-and-dependents
  (let [state-atom (dependable-atom/atom {:vars [:a :b :c :d]
                                          :edges [[3 0] [0 1] [1 2]]
                                          :cart []
                                          :version 0})]
    (label-mouse-event-handler state-atom :a nil
                               {:type :mouse-clicked
                                :shift true
                                :meta true})
    (is (= [:a :b :d] (:cart @state-atom)))))

(deftest test-shift-click-node-adds-the-dependencies-to-the-cart
  (let [state-atom (dependable-atom/atom {:vars [:a :b :c]
                                          :edges [[0 1] [1 2]]
                                          :positions-array (float-array [0.0 0.0 10.0 0.0 20.0 0.0])
                                          :node-count 3
                                          :canvas-width 1000
                                          :canvas-height 700
                                          :scale 1.0
                                          :scroll-state-atom (dependable-atom/atom {:x 0 :y 0})
                                          :cart []
                                          :selected-var nil
                                          :version 0})]
    (graph-mouse-event-handler state-atom
                               #{0 1 2}
                               nil
                               {:type :mouse-clicked
                                :handling-phase :on-target
                                :shift true
                                :local-x 60
                                :local-y 60})
    (is (= [:a :b] (:cart @state-atom)))))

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

(def ^:private visualization-flag-defaults
  {:show-var-labels? false})

(defn- visualization-flag
  "Returns the value of a visualization toggle. The toggles are on by default,
  except the var labels, which are hidden by default."
  [state key]
  (not (false? (get state key (get visualization-flag-defaults key true)))))

(deftest test-visualization-flag
  (is (false? (visualization-flag {} :show-var-labels?)))
  (is (true? (visualization-flag {:show-var-labels? true} :show-var-labels?)))
  (is (false? (visualization-flag {:show-var-labels? false} :show-var-labels?)))
  (is (true? (visualization-flag {} :show-var-namespaces?))))

(defn- toggle-visualization-option!
  [state-atom key]
  (swap! state-atom
         (fn [state]
           (-> state
               (assoc key (not (visualization-flag state key)))
               (update :version inc)))))

(deftest test-toggle-visualization-option
  (let [state-atom (dependable-atom/atom {:version 0})]
    (is (false? (visualization-flag @state-atom :show-var-labels?)))
    (toggle-visualization-option! state-atom :show-var-labels?)
    (is (true? (visualization-flag @state-atom :show-var-labels?)))
    (is (= 1 (:version @state-atom)))
    (toggle-visualization-option! state-atom :show-var-labels?)
    (is (false? (visualization-flag @state-atom :show-var-labels?)))))

(defn- var-counts-string
  "Returns the line count, the immediate dependency count and the immediate
  dependent count of the var separated with slashes."
  [state var]
  (str (or (get-in state [:var-metadata var :line-count]) 0)
       "/"
       (count (get (:dependencies-by-var state) var []))
       "/"
       (count (get (:dependents-by-var state) var []))))

(deftest test-var-counts-string
  (is (= "10/1/3"
         (var-counts-string {:var-metadata {["example.a" "x"] {:line-count 10}}
                             :dependencies-by-var {["example.a" "x"] [["example.a" "y"]]}
                             :dependents-by-var {["example.a" "x"] [["example.a" "z"]
                                                                    ["example.a" "w"]
                                                                    ["example.a" "v"]]}}
                            ["example.a" "x"])))
  (is (= "0/0/0" (var-counts-string {} ["example.a" "x"]))))

(defn- var-name-line
  "Returns the first line of a var label: the var name, the defining form and
  the counts of the var."
  [state var]
  (let [metadata (get (:var-metadata state) var)
        defining-form (:defining-form metadata)]
    (str (second var)
         (when defining-form
           (str " " defining-form))
         (when (and metadata
                    (visualization-flag state :show-var-counts?))
           (str " " (var-counts-string state var))))))

(deftest test-var-name-line
  (let [var ["example.a" "x"]]
    (is (= "x defn 1/1/2"
           (var-name-line {:var-metadata {var {:defining-form "defn"
                                               :line-count 1}}
                           :dependencies-by-var {var [["example.a" "y"]]}
                           :dependents-by-var {var [["example.a" "z"]
                                                    ["example.a" "w"]]}}
                          var)))
    (is (= "x" (var-name-line {} var)))
    (is (= "x defn"
           (var-name-line {:var-metadata {var {:defining-form "defn"
                                               :line-count 4}}
                           :show-var-counts? false}
                          var)))))

(defn- var-namespace-line
  "Returns the second line of a var label: the visibility and the namespace."
  [state var]
  (when (visualization-flag state :show-var-namespaces?)
    (let [visibility (get-in state [:var-metadata var :visibility])]
      (str (when visibility
             (str visibility " "))
           (first var)))))

(deftest test-var-namespace-line
  (let [var ["example.a" "x"]]
    (is (= "private example.a"
           (var-namespace-line {:var-metadata {var {:visibility "private"}}}
                               var)))
    (is (= "example.a" (var-namespace-line {} var)))
    (is (nil? (var-namespace-line {:show-var-namespaces? false} var)))))

(defn- label-values
  "Returns the state-derived values that a label needs. They are passed to
  the label node so that creating the node does not depend on the whole
  state atom."
  ([state var var-tags tag-colors tag-var-counts]
   (label-values state var var-tags tag-colors tag-var-counts false false))
  ([state var var-tags tag-colors tag-var-counts selected?]
   (label-values state var var-tags tag-colors tag-var-counts selected? false))
  ([state var var-tags tag-colors tag-var-counts selected? cart?]
   {:name-line (var-name-line state var)
    :namespace-line (var-namespace-line state var)
    :tags var-tags
    :tag-colors tag-colors
    :tag-var-counts tag-var-counts
    :show-tags? (visualization-flag state :show-var-tags?)
    :selected? selected?
    :cart? cart?}))

(deftest test-label-values
  (let [var ["example.a" "x"]
        values (label-values {:var-metadata {var {:defining-form "defn"}}
                              :show-var-counts? false
                              :show-var-namespaces? true
                              :show-var-tags? false}
                             var
                             [{:id 1 :label "tag"}]
                             {1 [0.1 0.2 0.3]}
                             {1 2})]
    (is (= "x defn" (:name-line values)))
    (is (= "example.a" (:namespace-line values)))
    (is (= [{:id 1 :label "tag"}] (:tags values)))
    (is (= {1 [0.1 0.2 0.3]} (:tag-colors values)))
    (is (= {1 2} (:tag-var-counts values)))
    (is (false? (:show-tags? values)))
    (is (false? (:selected? values)))
    (is (false? (:cart? values)))))

(defn- content-flow-rows
  "Returns the rows of the children wrapped to the maximum width. Every row is
  a map with the children of the row, the width of the row and the height of the
  row."
  [children maximum-width]
  (loop [rows []
         row []
         row-width 0.0
         row-height 0.0
         remaining-children (seq children)]
    (if-let [child (first remaining-children)]
      (let [child-width (double (or (:width child) 0))
            child-height (double (or (:height child) 0))]
        (if (and (seq row)
                 (> (+ row-width child-width) (double maximum-width)))
          (recur (conj rows {:children row
                             :width row-width
                             :height row-height})
                 [child]
                 child-width
                 child-height
                 (rest remaining-children))
          (recur rows
                 (conj row child)
                 (+ row-width child-width)
                 (max row-height child-height)
                 (rest remaining-children))))
      (if (seq row)
        (conj rows {:children row
                    :width row-width
                    :height row-height})
        rows))))

(deftest test-content-flow-rows
  (let [children [{:width 20 :height 10}
                  {:width 30 :height 12}
                  {:width 15 :height 9}]]
    (is (= [{:children (subvec children 0 2) :width 50.0 :height 12.0}
            {:children (subvec children 2 3) :width 15.0 :height 9.0}]
           (content-flow-rows children 50)))
    (is (= [{:children children :width 65.0 :height 12.0}]
           (content-flow-rows children 100)))))

(defn- content-flow
  "Returns a flow layout whose width is the width of its widest row instead of
  the available width. This lets a label's bounding box fit its contents."
  [& children]
  (let [children (vec (remove nil? children))]
    {:type ::content-flow
     :children children
     :get-size (fn [node available-width _available-height]
                 (let [rows (content-flow-rows (:children node) available-width)]
                   {:width (reduce max 0.0 (map :width rows))
                    :height (reduce + 0.0 (map :height rows))}))
     :make-layout
     (fn [node]
       (let [rows (content-flow-rows (:children node) (:width node))
             row-positions (map vector
                                (reductions + 0.0 (map :height rows))
                                rows)]
         (assoc node
                :children
                (vec
                 (mapcat
                  (fn [[y row]]
                    (loop [x 0.0
                           remaining-children (:children row)
                           placed-children []]
                      (if-let [child (first remaining-children)]
                        (recur (+ x (double (:width child)))
                               (rest remaining-children)
                               (conj placed-children
                                     (placing/place-child child
                                                          x
                                                          y
                                                          (:width child)
                                                          (:height row))))
                        placed-children)))
                  row-positions)))))}))

(deftest test-content-flow-fits-contents
  (with-bindings (application/create-event-handling-state)
    (let [child (fn [width]
                  {:get-size (fn [_node _available-width _available-height]
                               {:width width :height 10})})
          flow-node (content-flow (child 20) (child 30))
          measured (layout/measure flow-node 10000 10000)]
      (is (= 50.0 (:width measured)))
      (is (= 10.0 (:height measured))))))

(defn- label-content
  "Builds the scene graph of a var label from the values computed for it."
  ([state-atom var color label-values]
   (label-content state-atom var color label-values
                  label-mouse-event-handler))
  ([state-atom var color
    {:keys [name-line namespace-line tags tag-colors tag-var-counts show-tags?
            selected? cart?]}
    event-handler]
   (let [mouse-event-handler (fn [node event]
                               (event-handler state-atom var node event))
         label-text (fn [string font]
                      (assoc (chip/lazy-static-text string color font)
                             :mouse-event-handler mouse-event-handler
                             :can-gain-focus? true))
         label-body (layouts/with-margins 10 0 0 10
                      (layouts/vertically-2 {}
                                            (label-text name-line
                                                        (spring-graph-font))
                                            (when namespace-line
                                              (label-text namespace-line
                                                          (small-spring-graph-font)))
                                            (when (and show-tags?
                                                       (seq tags))
                                              (apply content-flow
                                                     (map (fn [tag-definition]
                                                            [tag/create-graph-chip
                                                             state-atom
                                                             tag-definition
                                                             (get tag-colors (:id tag-definition) [0.5 0.5 0.5])
                                                             (small-spring-graph-font)
                                                             tag-var-counts])
                                                          tags)))))]
     (assoc (if (or selected? cart?)
              (layouts/box selected-label-box-margin
                           (visuals/rectangle-2
                            :fill-color (if selected?
                                          selected-label-box-fill-color
                                          cart-label-box-fill-color)
                            :draw-color selected-label-box-border-color
                            :line-width selected-label-box-line-width
                            :corner-arc-radius selected-label-box-corner-arc-radius)
                           label-body)
              label-body)
            :local-id var))))

(deftest test-label-text-does-not-wrap
  (let [state-atom (dependable-atom/atom {:selected-index nil
                                          :selected-var nil
                                          :version 0})
        var ["example.namespace" (apply str (repeat 300 "x"))]
        label-node (label-content state-atom
                                  var
                                  [1.0 1.0 1.0]
                                  (label-values @state-atom var [] {} {}))
        text-nodes (filter #(= :flow-gl.gui.visuals/text-area (:type %))
                           (tree-seq coll? seq label-node))]
    (is (= 2 (count text-nodes)))
    (is (every? #(nil? (:rows %)) text-nodes))
    (is (= ["example.namespace" (apply str (repeat 300 "x"))]
           (:local-id label-node)))))

(defn- tag-graph-chip-count
  [label-node]
  (count (filter (fn [node]
                   (and (vector? node)
                        (identical? tag/create-graph-chip (first node))))
                 (tree-seq coll? seq label-node))))

(deftest test-var-tags-can-be-hidden-from-the-var-label
  (let [var ["example.a" "x"]
        tag-definition {:id 1 :label "layout"}
        label-node-for (fn [show-var-tags?]
                         (let [state {:show-var-tags? show-var-tags?
                                      :tag-associations {var #{1}}
                                      :version 0}]
                           (label-content
                            (dependable-atom/atom state)
                            var
                            [1.0 1.0 1.0]
                            (label-values state
                                          var
                                          [tag-definition]
                                          {1 [0.5 0.5 0.5]}
                                          {1 1}))))]
    (is (= 1 (tag-graph-chip-count (label-node-for true))))
    (is (= 0 (tag-graph-chip-count (label-node-for false))))))

(deftest test-selected-var-label-has-a-white-bounding-box-around-its-tags
  (let [var ["example.a" "x"]
        tag-definition {:id 1 :label "layout"}
        state {:show-var-tags? true
               :tag-associations {var #{1}}
               :selected-index 0
               :selected-var var
               :version 0}
        label-node-for (fn [selected?]
                         (label-content
                          (dependable-atom/atom state)
                          var
                          [1.0 1.0 1.0]
                          (label-values state
                                        var
                                        [tag-definition]
                                        {1 [0.5 0.5 0.5]}
                                        {1 1}
                                        selected?)))]
    (testing "the selected label is wrapped in a white box with a 20% background"
      (let [label-node (label-node-for true)
            [background inner] (:children label-node)]
        (is (= :fungl.layouts/box (:type label-node)))
        (is (= [1.0 1.0 1.0 0.2] (:fill-color background)))
        (is (= [1.0 1.0 1.0 1.0] (:draw-color background)))
        (is (= selected-label-box-line-width (:line-width background)))
        (testing "tags are inside the bounding box"
          (is (= 1 (tag-graph-chip-count inner))))
        (with-bindings (application/create-event-handling-state)
          (testing "the box width fits the content instead of the available width"
            (let [compiled (view-compiler/compile-view-calls label-node)]
              (is (= 202.0 (:width (layout/measure compiled 10000 10000)))))))))
    (testing "an unselected label has no bounding box"
      (let [label-node (label-node-for false)]
        (is (not= :fungl.layouts/box (:type label-node)))
        (is (= 1 (tag-graph-chip-count label-node)))))))

(defn- create-label-node
  ([state-atom var color label-values]
   (create-label-node state-atom var color label-values
                      label-mouse-event-handler))
  ([state-atom var color label-values event-handler]
   [async-renderer/async-renderer
    (label-content state-atom
                   var
                   color
                   label-values
                   event-handler)]))

(defn- neighbour-label
  "Returns the var label component that is used in the graph for a var."
  [state-atom var]
  (let [state @state-atom
        tags (:tags state)
        tag-associations (:tag-associations state)]
    (label-content state-atom
                   var
                   (var-label-color state var)
                   (label-values state
                                 var
                                 (tags-of-var tags
                                              (get tag-associations var #{}))
                                 (tag/tag-colors tags)
                                 (tag/tag-var-counts tag-associations)
                                 (= var (:selected-var state))
                                 (contains? (set (:cart state)) var))
                   label-mouse-event-handler)))

(deftest test-cart-var-label-has-a-bounding-box-with-namespace-color
  (let [var ["example.a" "x"]
        namespace-color [0.2 0.4 0.6]
        state {:vars [var]
               :cart [var]
               :namespace-colors {"example.a" namespace-color}
               :selected-index nil
               :selected-var nil
               :version 0}
        state-atom (dependable-atom/atom state)
        label-node (label-content
                    state-atom
                    var
                    (node-label-color state 0)
                    (label-values state var [] {} {} false true))]
    (is (= namespace-color (node-label-color state 0)))
    (is (= :fungl.layouts/box (:type label-node)))
    (let [[background _] (:children label-node)
          text-node (first (filter #(= :flow-gl.gui.visuals/text-area (:type %))
                                   (tree-seq coll? seq label-node)))]
      (is (= cart-label-box-fill-color (:fill-color background)))
      (is (= 0.0 (nth (:fill-color background) 3)))
      (is (= selected-label-box-border-color (:draw-color background)))
      (is (= namespace-color (:color text-node))))))

(deftest test-label-node-renders-through-the-async-renderer-component
  (let [state-atom (dependable-atom/atom {:selected-index nil
                                          :selected-var nil
                                          :version 0})
        label-node (create-label-node state-atom
                                      [:example :label]
                                      [1.0 1.0 1.0]
                                      (label-values @state-atom
                                                    [:example :label]
                                                    []
                                                    {}
                                                    {}))]
    (is (= async-renderer/async-renderer (first label-node)))
    (is (= [:example :label]
           (:local-id (second label-node))))))

(deftest test-label-view-call-is-reused-when-unrelated-state-changes
  (with-bindings (application/create-event-handling-state)
    (let [var ["example.a" "x"]
          state-atom (dependable-atom/atom {:vars [var]
                                            :tags []
                                            :tag-associations {}
                                            :namespace-colors {}
                                            :selected-index nil
                                            :selected-var nil
                                            :show-var-tags? true
                                            :version 0})
          compile-label (fn []
                          (let [state @state-atom]
                            (view-compiler/compile-view-calls
                             [create-label-node
                              state-atom
                              var
                              [1.0 1.0 1.0]
                              (label-values state var [] {} {})])))
          first-label (compile-label)]
      (is (identical? first-label (compile-label)))
      (swap! state-atom assoc :scale 2.0)
      (is (identical? first-label (compile-label))))))

(deftest test-background-click-clears-only-the-selected-var
  (let [state-atom (dependable-atom/atom
                    (-> {:selected-index 0
                         :selected-var [:example :label]
                         :version 1}
                        (chip-selection/with-selected-tag-ids :group-layout #{1})))]
    (spring-view-mouse-event-handler state-atom nil
                                     {:type :mouse-clicked
                                      :handling-phase :going-down})
    (is (= 0 (:selected-index @state-atom)))
    (spring-view-mouse-event-handler state-atom nil
                                     {:type :mouse-clicked
                                      :handling-phase :on-target})
    (is (nil? (:selected-index @state-atom)))
    (is (= #{1} (chip-selection/tag-ids @state-atom :group-layout)))))

(deftest test-label-event-handler-is-on-text-leaf
  (let [state-atom (dependable-atom/atom {:selected-index nil
                                          :selected-var nil
                                          :vars [[:example :label]]
                                          :version 0})
        label-node (label-content state-atom
                                  [:example :label]
                                  [1.0 1.0 1.0]
                                  (label-values @state-atom
                                                [:example :label]
                                                []
                                                {}
                                                {}))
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

(declare graph-point-to-content)

(defn- label-layer-content-transform
  "Returns the content transform of the graph at the given scale: the content
  size and the translation from content coordinates to screen coordinates.
  The canvas size and the scale come from the scroll-state-atom; the node's
  own canvas size is used as a fallback for tests."
  [scroll-state-atom positions node-count [fallback-width fallback-height]]
  (let [{:keys [canvas-width canvas-height scale]} @scroll-state-atom]
    (graph-content-transform (or canvas-width fallback-width)
                             (or canvas-height fallback-height)
                             positions
                             node-count
                             (or scale 1.0))))

(defn- label-layer-placements
  "Returns the content coordinates of every child placement, in child order.
  Node labels are placed from their graph position and group labels from their
  stored graph-space center. The scale and the translation are read from the
  scroll-state-atom here, in the layout pass, so that the label content does
  not depend on the zoom or the scroll offset."
  [{:keys [scroll-state-atom positions-array node-count children placements] :as node}]
  (cond
    (and scroll-state-atom positions-array)
    (let [{:keys [scale translate-x translate-y]} (label-layer-content-transform
                                                   scroll-state-atom positions-array node-count
                                                   [(:canvas-width node) (:canvas-height node)])
          to-content (fn [graph-point]
                       (let [[x y] (graph-point-to-content
                                    translate-x translate-y scale graph-point)]
                         [(Math/round (+ x 6.0))
                          (Math/round (- y 10.0))]))]
      (mapv (fn [child]
              (if-some [node-index (:placements-index child)]
                (to-content [(aget ^floats positions-array (int (* 2 node-index)))
                             (aget ^floats positions-array (int (inc (* 2 node-index))))])
                (to-content (:center child))))
            children))

    ;; explicit placements (tests and precomputed layouts)
    placements
    placements

    :else
    (mapv (constantly [0 0]) children)))

(defn- label-layer-get-size
  "The size of the label layer, which is the size of the graph content at the
  current scale. Computed here instead of in graph-content so that graph-content
  does not depend on the scale."
  [{:keys [scroll-state-atom positions-array node-count canvas-width canvas-height width height]}
   _available-width
   _available-height]
  (if (and scroll-state-atom positions-array)
    (let [{content-width :width content-height :height} (label-layer-content-transform
                                                         scroll-state-atom positions-array node-count
                                                         [(or canvas-width width)
                                                          (or canvas-height height)])]
      {:width content-width
       :height content-height})
    {:width (or canvas-width width 1.0)
     :height (or canvas-height height 1.0)}))

(defn- label-layer-make-layout
  "Places the labels and drops the ones that are outside the visible area, so
  that labels that are not on the screen are not rendered. The placements and
  the visible rect are derived from the scroll-state-atom here, in the layout
  pass, so that the label content does not depend on the zoom or the scroll
  offset and is reused across pans."
  [{:keys [scroll-state-atom canvas-width canvas-height visible-rect placements*] :as node}]
  (let [visible-rect (or visible-rect
                         (when scroll-state-atom
                           (visible-content-rect @scroll-state-atom
                                                 (double (or canvas-width 0))
                                                 (double (or canvas-height 0)))))
        placements (mapv label-placement
                         (:children node)
                         (label-layer-placements node))
        placed-children (placing/place-children (:children node)
                                                placements)]
    (assoc node
           :placements placements
           :children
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
    (namespace-filter/namespace-label
     group-key
     (get (:namespace-var-counts state) group-key))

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
    (testing "a namespace label shows the number of its vars"
      (is (= "example.a 3"
             (group-label-text (assoc state :namespace-var-counts {"example.a" 3})
                               "example.a"))))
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

(def ^:private group-box-padding 24.0)

(defn- group-bounds
  "Returns [group-key [minimum-x minimum-y maximum-x maximum-y]] pairs for
  the groups of the given node indices in graph coordinates. Groups without
  nodes are not returned."
  [groups node-indices ^floats positions]
  (->> (group-by (fn [node-index]
                   (nth groups node-index))
                 node-indices)
       (sort-by (comp str key))
       (mapv (fn [[group-key node-indices]]
               (let [first-index (first node-indices)
                     first-x (aget positions (int (* 2 first-index)))
                     first-y (aget positions (int (inc (* 2 first-index))))]
                 [group-key
                  (reduce (fn [[minimum-x minimum-y maximum-x maximum-y] node-index]
                            (let [x (aget positions (int (* 2 node-index)))
                                  y (aget positions (int (inc (* 2 node-index))))]
                              [(min minimum-x x)
                               (min minimum-y y)
                               (max maximum-x x)
                               (max maximum-y y)]))
                          [first-x first-y first-x first-y]
                          (rest node-indices))])))))

(deftest test-group-bounds
  (let [positions (float-array [0.0 0.0 10.0 0.0 0.0 10.0 10.0 10.0])]
    (is (= [[:first [0.0 0.0 10.0 0.0]]
            [:second [0.0 10.0 10.0 10.0]]]
           (group-bounds [:first :first :second :second]
                         [0 1 2 3]
                         positions)))
    (testing "only the groups of the given nodes are returned"
      (is (= [[:first [0.0 0.0 10.0 0.0]]]
             (group-bounds [:first :first :second :second]
                           [0 1]
                           positions))))
    (testing "a single node group has a zero sized bound"
      (is (= [[:first [5.0 7.0 5.0 7.0]]]
             (group-bounds [:first]
                           [0]
                           (float-array [5.0 7.0])))))))

(defn- group-bounding-boxes
  "Returns [group-key rectangle color] triples for the groups of the given
  nodes. The rectangle is in content coordinates and is padded around the
  nodes of the group. Groups without a label are left out."
  [state groups node-indices positions translate-x translate-y scale]
  (let [tag-colors-by-id (tag/tag-colors (:tags state))]
    (->> (group-bounds groups node-indices positions)
         (keep (fn [[group-key [minimum-x minimum-y maximum-x maximum-y]]]
                 (when (group-label-text state group-key)
                   (let [[content-left content-top]
                         (graph-point-to-content translate-x translate-y scale
                                                 [minimum-x maximum-y])
                         [content-right content-bottom]
                         (graph-point-to-content translate-x translate-y scale
                                                 [maximum-x minimum-y])]
                     [group-key
                      {:x (- (double content-left) group-box-padding)
                       :y (- (double content-top) group-box-padding)
                       :width (+ (- (double content-right)
                                    (double content-left))
                                 (* 2.0 group-box-padding))
                       :height (+ (- (double content-bottom)
                                     (double content-top))
                                  (* 2.0 group-box-padding))}
                      (group-label-color state tag-colors-by-id group-key)]))))
         vec)))

(deftest test-group-bounding-boxes
  (let [state {:tags [{:id 1 :label "layout"}]
               :namespace-colors {"example.a" [0.1 0.2 0.3]}
               :namespace-var-counts {"example.a" 1}}
        positions (float-array [0.0 0.0 10.0 0.0])]
    (let [[[group-key rectangle color]]
          (group-bounding-boxes state
                                ["example.a" "example.a"]
                                [0 1]
                                positions
                                60.0
                                60.0
                                1.0)]
      (is (= "example.a" group-key))
      (is (= {:x 36.0 :y 36.0 :width 58.0 :height 48.0}
             rectangle))
      (is (= (group-label-color state {} "example.a")
             color)))
    (testing "the y axis is flipped with the graph transform"
      (let [[[_ {:keys [x y width height]} _]]
            (group-bounding-boxes state
                                  ["example.a" "example.a"]
                                  [0 1]
                                  (float-array [0.0 0.0 10.0 0.0])
                                  60.0
                                  80.0
                                  2.0)]
        (is (= 36.0 x))
        (is (= 56.0 y))
        (is (= 68.0 width))
        (is (= 48.0 height))))
    (testing "tag groups use the color of the tag label"
      (let [tag-state {:tags [{:id 1 :label "layout"}]}
            [[_group-key _rectangle color]]
            (group-bounding-boxes tag-state
                                  [1 1]
                                  [0 1]
                                  positions
                                  60.0
                                  60.0
                                  1.0)]
        (is (= (group-label-color tag-state (tag/tag-colors (:tags tag-state)) 1)
               color))))
    (testing "groups without a label are left out"
      (is (= []
             (group-bounding-boxes {:tags []}
                                   [:monolithic :monolithic]
                                   [0 1]
                                   positions
                                   60.0
                                   60.0
                                   1.0))))))

(def ^:private group-label-nodes-atom (atom {}))

(def ^:private group-label-background-color [0.0 0.0 0.0 0.7])
(def ^:private group-label-box-margin 5)
(def ^:private group-label-corner-arc-radius 20)

(defn- group-label-node
  "Returns the text node of a group label with a black background box. The node
  is cached by its content so that the same node object is used while the label
  stays the same, which lets the view compiler reuse the measured text."
  [label-text color]
  (let [key [label-text color (long @font-size-atom)]]
    (or (get @group-label-nodes-atom key)
        (let [node (layouts/box group-label-box-margin
                                (visuals/rectangle-2
                                 :fill-color group-label-background-color
                                 :corner-arc-radius group-label-corner-arc-radius)
                                (spring-graph-text label-text {:color color}))]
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

(deftest test-group-label-node-has-a-black-background
  (let [node (group-label-node "example.a" [1.0 1.0 1.0])
        [background text-node] (:children node)]
    (is (= :fungl.layouts/box (:type node)))
    (is (= group-label-box-margin (:margin node)))
    (is (= group-label-background-color (:fill-color background)))
    (is (= 0.7 (nth (:fill-color background) 3)))
    (is (= group-label-corner-arc-radius (:corner-arc-radius background)))
    (is (= "example.a" (:string text-node)))))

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
  "The graph canvas node. Its size is the size of the graph content at the
  current scale, computed by get-size from the scroll-state-atom, like the label
  layer does. The draw function reads the scale from the scroll-state-atom when
  it draws, so graph-content does not depend on the scale at all."
  [state-atom ^floats positions visible-node-indices visible-edges
   version scroll-state-atom node-count canvas-width canvas-height]
  {:type :dependency-graph
   :draw-function (fn [^Graphics2D graphics node-width node-height node-version]
                    (draw-graph! state-atom positions visible-node-indices visible-edges
                                 graphics node-width node-height node-version
                                 (or (:scale @scroll-state-atom) 1.0)))
   :get-size (fn [_node _available-width _available-height]
               (let [{content-width :width content-height :height}
                     (label-layer-content-transform scroll-state-atom positions node-count
                                                    [canvas-width canvas-height])]
                 {:width content-width
                  :height content-height}))
   :image-function-parameter-keys [:width :height :version]
   :version version
   :can-gain-focus? true
   :mouse-event-handler (fn [node event]
                          (graph-mouse-event-handler state-atom visible-node-indices node event))})

(defn- graph-content
  [state-atom]
  ;; Debug counter used when profiling graph-content calls. Guarded because the
  ;; development tools state binding is not present in headless tests.
  (when (bound? #'fungl.development-tools-state/state-atom)
    (fungl.development-tools-state/swap-application-loop-log!
     (fn [log]
       (update log :graph-content-called (fnil inc 0)))))
  (let [{:keys [settled? positions-array node-count version
                canvas-width canvas-height selected-index
                vars edges tags tag-associations] :as state} @state-atom
        visible-nodes (visible-node-indices state)
        shown-edges (visible-edges edges visible-nodes)
        ^floats positions (current-position-array state)]
    (if (and settled? positions-array)
      (let [label-node-indices (->> (when (visualization-flag state :show-var-labels?)
                                      (set (range node-count)))
                                    (filter visible-nodes)
                                    sort)
            tag-colors-by-id (tag/tag-colors tags)
            tag-var-counts (tag/tag-var-counts tag-associations)
            ;; The node labels are hidden when the var labels toggle is off.
            ;; The group labels are shown instead, at the middle point of every
            ;; group. The monolithic layout has no group to label.
            ;; The group labels are placed at the middle point of every group in
            ;; graph coordinates; label-layer-make-layout transforms them to
            ;; content coordinates with the current scale.
            group-center-by-key (when (and (empty? label-node-indices)
                                           (not= [:monolithic]
                                                 (current-group-layout-signature state)))
                                  (into {}
                                        (group-center-entries (groups-for-state state)
                                                              (sort visible-nodes)
                                                              positions)))
            group-labels (when (seq group-center-by-key)
                           (keep (fn [[group-key center]]
                                   (when-let [label-text (group-label-text state group-key)]
                                     [group-key label-text center]))
                                 group-center-by-key))
            ;; The children are unplaced. label-layer-make-layout computes their
            ;; content positions, the content size and the culling from the
            ;; scroll-state-atom, so the label content does not depend on the
            ;; zoom or the scroll offset.
            node-label-children (mapv (fn [node-index]
                                        ;; The local id keeps the id and the
                                        ;; compilation path of the label stable
                                        ;; when other labels appear or
                                        ;; disappear, so that the rendered
                                        ;; label image can be reused.
                                        (let [var (nth vars node-index)]
                                          {:local-id var
                                           :placements-index node-index
                                           :node [create-label-node
                                                  state-atom
                                                  var
                                                  (node-label-color state node-index)
                                                  (label-values state
                                                                var
                                                                (tags-of-var tags
                                                                             (get tag-associations var #{}))
                                                                tag-colors-by-id
                                                                tag-var-counts
                                                                (= node-index selected-index)
                                                                (contains? (set (:cart state)) var))]}))
                                      label-node-indices)
            group-label-children (mapv (fn [[group-key label-text center]]
                                         {:local-id [:group-label group-key]
                                          :centered? true
                                          :center center
                                          :node (group-label-node
                                                 label-text
                                                 (group-label-color state
                                                                    tag-colors-by-id
                                                                    group-key))})
                                       group-labels)
            children (into node-label-children group-label-children)
            label-layer {:type :label-layer
                         :children children
                         :label-node-indices label-node-indices
                         :positions-array positions
                         :node-count node-count
                         :scroll-state-atom (:scroll-state-atom state)
                         :canvas-width canvas-width
                         :canvas-height canvas-height
                         :get-size label-layer-get-size
                         :available-area-for-children (fn [label-layer _available-width _available-height]
                                                        (repeat (count (:children label-layer))
                                                                {:available-width 10000
                                                                 :available-height 10000}))
                         :make-layout label-layer-make-layout}
            graph-node (graph-view-node state-atom positions visible-nodes shown-edges
                                        version
                                        (:scroll-state-atom state) node-count
                                        canvas-width canvas-height)]
        (layouts/superimpose graph-node label-layer))
      (graph-view-node state-atom positions visible-nodes shown-edges
                       version
                       (:scroll-state-atom state) node-count
                       canvas-width canvas-height))))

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

(declare top-right-aligned right-aligned panel-box)

(def ^:private panel-toggle-button-color [0.4 0.4 0.4])

(defn- panel-toggle-button
  [state-atom hidden? toggle! open-local-id close-local-id font]
  (chip/node (if hidden? open-local-id close-local-id)
             panel-toggle-button-color
             false
             (chip/text (shortcut-label (if hidden? "open" "close") :toggle-panel)
                        chip/text-color
                        font)
             (fn [_node event]
               (if (= :mouse-clicked (:type event))
                 (do
                   (toggle! state-atom)
                   :stop)
                 event))))

(defn- source-scroll-state-atom
  [state]
  (or (:source-scroll-state-atom state)
      (dependable-atom/atom {:x 0 :y 0})))

(defn- source-code-content
  [state-atom font]
  (let [state @state-atom
        {:keys [selected-var]} state
        source (source-code-for-var selected-var)]
    (fill-available-area
     (source-scroll-view (source-scroll-state-atom state)
                         [layouts/vertically-2 {}
                          (if source
                            (for [row (string/split source #"\n")]
                              (source-text row))
                            (when selected-var
                              (source-text (str "No source available for "
                                                (var-label selected-var)))))]))))

(deftest test-source-code-content-has-no-prompt-without-selection
  (let [state-atom (dependable-atom/atom
                    {:selected-var nil
                     :tags []
                     :tag-associations {}
                     :source-scroll-state-atom (dependable-atom/atom {:x 0 :y 0})})
        source-node (source-code-content state-atom (small-spring-graph-font))
        text-nodes (filter #(= :flow-gl.gui.visuals/text-area (:type %))
                           (tree-seq coll? seq source-node))]
    (is (not-any? (fn [text-node]
                    (and (:string text-node)
                         (string/includes? (:string text-node)
                                           "No source available")))
                  text-nodes))))

(defn- tab-content-maximum-height
  "Returns the height that is left for the content of a tab after the tab
  headers."
  [state]
  (max 1
       (- (long (filter-panel-height state))
          100)))

(deftest test-tab-content-maximum-height
  (is (= 250 (tab-content-maximum-height {:canvas-height 700})))
  (is (= 1 (tab-content-maximum-height {:canvas-height 100}))))

(defn- bottom-panel
  "Places the child at the given y with the given height so that the graph can
  use the whole window under it. Mouse clicks and presses that are not on the
  widgets of the panel are stopped so that they do not reach the graph under
  the panel. Wheel events are let through, so that the graph can be scrolled
  also when the mouse is over the panel background."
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
                           (if (and (contains? #{:mouse-clicked
                                                 :mouse-pressed}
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

(deftest test-bottom-panel-lets-the-wheel-reach-the-graph
  (let [panel (bottom-panel 500 {:type :panel :width 100 :height 50})
        wheel-event {:type :mouse-wheel-rotated
                     :handling-phase :coming-up
                     :precise-wheel-rotation 1.0}]
    (is (= wheel-event
           ((:mouse-event-handler panel) panel wheel-event)))
    (is (= :stop
           ((:mouse-event-handler panel) panel
                                         {:type :mouse-clicked
                                          :handling-phase :on-target})))))

(def ^:private minimum-tag-filter-panel-height 90)

(defn- clamp-filter-panel-height
  "Returns the panel height clamped between the minimum height and the canvas
  height."
  [height canvas-height]
  (let [canvas-height (long (or canvas-height 1000))
        maximum-height (max minimum-tag-filter-panel-height canvas-height)]
    (max minimum-tag-filter-panel-height
         (min maximum-height
              (long height)))))

(deftest test-clamp-filter-panel-height
  (is (= 350 (clamp-filter-panel-height 350 700)))
  (is (= minimum-tag-filter-panel-height
         (clamp-filter-panel-height 10 700)))
  (is (= 700 (clamp-filter-panel-height 1000 700)))
  (is (= minimum-tag-filter-panel-height
         (clamp-filter-panel-height 10 50))))

(defn- filter-panel-height
  "Returns the height of the bottom panel. The default height is half of the
  canvas. The height set by dragging the top edge is kept in the state."
  [state]
  (let [canvas-height (long (or (:canvas-height state) 1000))]
    (clamp-filter-panel-height
     (or (:filter-panel-height state)
         (quot canvas-height 2))
     canvas-height)))

(deftest test-filter-panel-height
  (is (= 350 (filter-panel-height {:canvas-height 700})))
  (is (= 400 (filter-panel-height {:canvas-height 700
                                   :filter-panel-height 400})))
  (is (= 700 (filter-panel-height {:canvas-height 700
                                   :filter-panel-height 1000}))))

(defn- set-filter-panel-height!
  [state-atom height]
  (let [canvas-height (:canvas-height @state-atom 1000)
        height (clamp-filter-panel-height height canvas-height)]
    (swap! state-atom
           (fn [state]
             (if (= height (:filter-panel-height state))
               state
               (-> state
                   (assoc :filter-panel-height height)
                   (update :version inc)))))))

(deftest test-set-filter-panel-height
  (let [state-atom (dependable-atom/atom {:canvas-height 700
                                          :version 0})]
    (set-filter-panel-height! state-atom 420)
    (is (= 420 (:filter-panel-height @state-atom)))
    (is (= 1 (:version @state-atom)))
    (set-filter-panel-height! state-atom 420)
    (is (= 1 (:version @state-atom)))
    (set-filter-panel-height! state-atom 1000)
    (is (= 700 (:filter-panel-height @state-atom)))
    (is (= 2 (:version @state-atom)))))

(defn- set-filter-panel-height-dragging!
  [state-atom dragging?]
  (swap! state-atom
         (fn [state]
           (if (= (boolean dragging?)
                  (boolean (:filter-panel-height-dragging? state)))
             state
             (-> state
                 (assoc :filter-panel-height-dragging? dragging?)
                 (update :version inc))))))

(deftest test-set-filter-panel-height-dragging
  (let [state-atom (dependable-atom/atom {:version 0})]
    (set-filter-panel-height-dragging! state-atom true)
    (is (true? (:filter-panel-height-dragging? @state-atom)))
    (is (= 1 (:version @state-atom)))
    (set-filter-panel-height-dragging! state-atom true)
    (is (= 1 (:version @state-atom)))
    (set-filter-panel-height-dragging! state-atom false)
    (is (false? (:filter-panel-height-dragging? @state-atom)))
    (is (= 2 (:version @state-atom)))))

(defn- event-y-coordinate
  "Returns the window y coordinate of a mouse event."
  [event]
  (or (:y event)
      (:local-y event)))

(defn- panel-height-at-event
  "Returns the panel height that places the top edge of the panel at the mouse
  event."
  [state event]
  (clamp-filter-panel-height
   (- (double (or (:canvas-height state) 1000))
      (double (event-y-coordinate event)))
   (:canvas-height state)))

(deftest test-panel-height-at-event
  (is (= 400 (panel-height-at-event {:canvas-height 700}
                                    {:y 300})))
  (is (= 450 (panel-height-at-event {:canvas-height 700}
                                    {:local-y 250})))
  (is (= minimum-tag-filter-panel-height
         (panel-height-at-event {:canvas-height 700}
                                {:y 699})))
  (is (= 700 (panel-height-at-event {:canvas-height 700}
                                    {:y 0}))))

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

(deftest test-filter-panel-toggle-button-shows-the-shortcut
  (let [state-atom (dependable-atom/atom {:filter-panel-hidden? false
                                          :version 0})
        button-strings (fn []
                         (let [button (filter-panel-toggle-button state-atom (visuals/default-font))]
                           (set (filter string? (tree-seq coll? seq button)))))]
    (is (contains? (button-strings) "close (f)"))
    (swap! state-atom assoc :filter-panel-hidden? true)
    (is (contains? (button-strings) "open (f)"))))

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
  "Returns a layout that fills the available area and places the child at its
  right edge, like bottom-aligned places it at the bottom edge."
  [child]
  {:children [child]
   :get-size (fn [_node available-width available-height]
               {:width available-width
                :height available-height})
   :make-layout (fn [node]
                  (update node :children
                          (fn [[child]]
                            [(placing/place-child child
                                                  (- (:width node)
                                                     (or (:width child) 0))
                                                  0
                                                  (:width child)
                                                  (:height child))])))})

(defn- top-right-aligned
  "Returns a layout that places the child at the top right corner. The layout
  is as high as the child so that it can be used inside a vertical stack."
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

(deftest test-right-aligned-fills-the-area-and-places-the-child-at-the-right
  (with-bindings (view-compiler/state-bindings)
    (let [alignment (right-aligned {:width 100 :height 50})]
      (is (= {:width 1000 :height 500}
             ((:get-size alignment) alignment 1000 500)))
      (let [[child] (:children ((:make-layout alignment)
                                (assoc alignment
                                       :width 1000
                                       :height 500)))]
        (is (= [900 0 100 50]
               ((juxt :x :y :width :height) child)))))))

(deftest test-top-right-aligned-is-as-high-as-the-child
  (with-bindings (view-compiler/state-bindings)
    (let [alignment (top-right-aligned {:width 100 :height 50})]
      (is (= {:width 1000 :height 50}
             ((:get-size alignment) alignment 1000 500)))
      (let [[child] (:children ((:make-layout alignment)
                                (assoc alignment :width 1000)))]
        (is (= [900 0]
               ((juxt :x :y) child)))))))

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

(def ^:private tab-button-color [0.3 0.45 0.6])
(def ^:private clear-button-color [0.55 0.35 0.35])

(def ^:private tabs
  [{:id :group-layout :label "group layout"}
   {:id :filters :label "filters"}
   {:id :cart :label "cart"}
   {:id :tags :label "tags"}
   {:id :neighbours :label "neighbours"}
   {:id :visualization :label "visualization"}])

(defn- available-tabs
  "Returns the tabs that are shown. The tags and neighbours tabs are shown only
  when a var is selected."
  [state]
  (filterv (fn [tab]
             (or (not (contains? selected-var-tab-ids (:id tab)))
                 (:selected-var state)))
           tabs))

(defn- active-tab
  "Returns the tab that is shown. Falls back to the group layout tab when the
  active tab is not available."
  [state]
  (if (some (fn [tab]
              (= (:id tab) (:active-tab state)))
            (available-tabs state))
    (:active-tab state)
    :group-layout))

(defn- set-active-tab!
  [state-atom tab]
  (swap! state-atom
         (fn [state]
           (-> state
               (assoc :active-tab tab)
               (update :version inc)))))

(defn- tab-button
  [state-atom tab font]
  (chip/node [:tab (:id tab)]
             tab-button-color
             (= (:id tab) (active-tab @state-atom))
             (chip/text (:label tab) chip/text-color font)
             (fn [_node event]
               (if (= :mouse-clicked (:type event))
                 (do
                   (set-active-tab! state-atom (:id tab))
                   :stop)
                 event))))

(defn- clear-tab-chips!
  "Clears all chip selections of the tab."
  [state-atom tab]
  (swap! state-atom
         (fn [state]
           (-> state
               (chip-selection/clear tab)
               (update :version inc)))))

(defn- clear-tab-button
  [state-atom font]
  (let [tab (active-tab @state-atom)]
    (when (contains? #{:group-layout :filters} tab)
      (chip/node [:clear-tab tab]
                 clear-button-color
                 false
                 (chip/text "clear" chip/text-color font)
                 (fn [_node event]
                   (if (= :mouse-clicked (:type event))
                     (do
                       (clear-tab-chips! state-atom tab)
                       :stop)
                     event))))))

(deftest test-tab-button-switches-the-tab
  (let [state-atom (dependable-atom/atom {:active-tab :group-layout
                                          :version 0})
        button (tab-button state-atom {:id :filters :label "filters"} (visuals/default-font))]
    (is (= :stop ((:mouse-event-handler button) button {:type :mouse-clicked})))
    (is (= :filters (:active-tab @state-atom)))))

(deftest test-active-tab-falls-back-when-the-selected-var-tab-disappears
  (is (= :group-layout
         (active-tab {:active-tab :tags}))))

(deftest test-available-tabs
  (is (= [:group-layout :filters :cart :visualization]
         (mapv :id (available-tabs {}))))
  (is (= [:group-layout :filters :cart :tags :neighbours :visualization]
         (mapv :id (available-tabs {:selected-var ["example.a" "x"]})))))

(deftest test-clear-tab-button-clears-the-chips-of-the-tab
  (let [state-atom (dependable-atom/atom
                    (-> {:active-tab :filters
                         :version 0}
                        (chip-selection/with-selected-tag-ids :filters #{1})
                        (chip-selection/with-selected-namespaces :filters #{"example.a"})))
        button (clear-tab-button state-atom (visuals/default-font))]
    (is (= :stop ((:mouse-event-handler button) button {:type :mouse-clicked})))
    (is (= #{} (chip-selection/tag-ids @state-atom :filters)))
    (is (= #{} (chip-selection/namespaces @state-atom :filters)))))

(deftest test-clear-tab-button-is-not-shown-in-the-var-tabs
  (doseq [tab [:cart :tags]]
    (is (nil? (clear-tab-button (dependable-atom/atom
                                 {:active-tab tab
                                  :selected-var ["example.a" "x"]
                                  :cart [["example.a" "x"]]
                                  :version 0})
                                (visuals/default-font))))))

;;; ---------------------------------------------------------------------------
;;; Var search
;;; ---------------------------------------------------------------------------

(def ^:private maximum-suggestion-count 4)

(defn matching-vars
  "Returns the vars whose fully qualified name matches the query, the best
  matches first. A var matches when the query is its prefix or occurs in the
  name or in the namespace. A blank query matches nothing."
  [vars query & [{:keys [limit]
                  :or {limit maximum-suggestion-count}}]]
  (let [lower-query (string/lower-case (or query ""))]
    (if (string/blank? lower-query)
      []
      (->> vars
           (keep (fn [var]
                   (let [label (var-label var)
                         lower-label (string/lower-case label)]
                     (cond
                       (string/starts-with? lower-label lower-query)
                       [0 label var]

                       (string/includes? lower-label (str "/" lower-query))
                       [1 label var]

                       (string/includes? lower-label lower-query)
                       [2 label var]))))
           (sort-by (fn [[score label _var]]
                      [score label]))
           (take limit)
           (mapv (fn [[_score _label var]]
                   var))))))

(deftest test-matching-vars
  (let [vars [["example.a" "alphabet"]
              ["example.b" "beta"]
              ["example.b" "alphabet-soup"]]]
    (testing "a blank query matches nothing"
      (is (= [] (matching-vars vars "")))
      (is (= [] (matching-vars vars "   "))))
    (testing "the whole fully qualified name is searched"
      (is (= [["example.b" "alphabet-soup"]
              ["example.b" "beta"]]
             (matching-vars vars "example.b")))
      (is (= [["example.b" "alphabet-soup"]]
             (matching-vars vars "b/alphabet"))))
    (testing "the name in the labels is searched"
      (is (= [["example.b" "beta"]]
             (matching-vars vars "beta"))))
    (testing "a var whose name starts with the query comes first"
      (is (= [["example.a" "alphabet"]
              ["example.b" "alphabet-soup"]]
             (matching-vars vars "alphabet"))))
    (testing "the result is limited"
      (is (= [["example.a" "alphabet"]]
             (matching-vars vars "example" {:limit 1}))))))

(def ^:private empty-var-search
  {:text ""
   :selected-index 0})

(defn- var-search
  "Returns the state of the var search box."
  [state]
  (merge empty-var-search (:var-search state)))

(deftest test-var-search
  (is (= empty-var-search (var-search {})))
  (is (= {:text "abc" :selected-index 1}
         (var-search {:var-search {:text "abc" :selected-index 1}}))))

(def ^:private search-dropdown-width 400)

(defn- search-suggestions
  "Returns at most maximum-suggestion-count vars that are suggested for the
  search text."
  [state]
  (matching-vars (:vars state) (:text (var-search state))))

(deftest test-search-suggestions-are-limited-to-four
  (let [vars (mapv (fn [index]
                     ["example.a" (str "var-" index)])
                   (range 6))]
    (is (= 4 (count (search-suggestions {:vars vars
                                         :var-search {:text "var"
                                                      :selected-index 0}}))))))

(defn- set-var-search!
  [state-atom var-search]
  (swap! state-atom
         (fn [state]
           (-> state
               (assoc :var-search var-search)
               (update :version inc)))))

(defn- set-var-search-text!
  "Sets the search text and selects the best suggestion."
  [state-atom text]
  (set-var-search! state-atom {:text text
                               :selected-index 0}))

(deftest test-set-var-search-text
  (let [state-atom (dependable-atom/atom {:var-search {:text "old"
                                                       :selected-index 2}
                                          :version 0})]
    (set-var-search-text! state-atom "new")
    (is (= {:text "new" :selected-index 0} (var-search @state-atom)))
    (is (= 1 (:version @state-atom)))))

(defn- clear-var-search!
  [state-atom]
  (set-var-search! state-atom empty-var-search))

(deftest test-clear-var-search
  (let [state-atom (dependable-atom/atom {:var-search {:text "old"
                                                       :selected-index 2}
                                          :version 0})]
    (clear-var-search! state-atom)
    (is (= empty-var-search (var-search @state-atom)))))

(defn- move-var-search-selection!
  "Moves the selected suggestion by the given amount within the suggestions."
  [state-atom amount]
  (let [state @state-atom
        suggestion-count (count (search-suggestions state))
        selected-index (max 0
                            (min (dec suggestion-count)
                                 (+ (:selected-index (var-search state))
                                    amount)))]
    (set-var-search! state-atom {:text (:text (var-search state))
                                 :selected-index selected-index})))

(deftest test-move-var-search-selection
  (let [state-atom (dependable-atom/atom {:vars [["example.a" "one"]
                                                 ["example.b" "two"]]
                                          :var-search {:text "e"
                                                       :selected-index 0}
                                          :version 0})]
    (move-var-search-selection! state-atom 1)
    (is (= 1 (:selected-index (var-search @state-atom))))
    (testing "the selection does not move past the last suggestion"
      (move-var-search-selection! state-atom 1)
      (is (= 1 (:selected-index (var-search @state-atom)))))
    (move-var-search-selection! state-atom -1)
    (is (= 0 (:selected-index (var-search @state-atom))))))

(defn- add-var-search-var!
  "Adds the var to the cart, clears the search and moves focus to the graph."
  [state-atom var]
  (add-cart-vars! state-atom [var] var)
  (clear-var-search! state-atom)
  (focus-graph!))

(deftest test-add-var-search-var
  (let [state-atom (dependable-atom/atom {:vars [["example.a" "one"]]
                                          :var-search {:text "one"
                                                       :selected-index 0}
                                          :cart []
                                          :selected-index nil
                                          :version 0})]
    (add-var-search-var! state-atom ["example.a" "one"])
    (is (= [["example.a" "one"]] (:cart @state-atom)))
    (is (= ["example.a" "one"] (:selected-var @state-atom)))
    (is (= empty-var-search (var-search @state-atom)))))

(defn- add-var-search-suggestion!
  "Adds the selected suggestion to the cart and clears the search. Returns the
  added var or nil when there is no suggestion."
  [state-atom & [{:keys [index]}]]
  (let [state @state-atom
        suggestions (search-suggestions state)
        var (nth suggestions
                 (or index (:selected-index (var-search state)))
                 nil)]
    (when var
      (add-var-search-var! state-atom var)
      var)))

(deftest test-add-var-search-suggestion
  (let [state-atom (dependable-atom/atom {:vars [["example.a" "alpha"]
                                                 ["example.a" "alphabet"]]
                                          :var-search {:text "example.a"
                                                       :selected-index 1}
                                          :cart []
                                          :version 0})]
    (is (= ["example.a" "alphabet"]
           (add-var-search-suggestion! state-atom)))
    (is (= [["example.a" "alphabet"]] (:cart @state-atom)))
    (is (= "" (:text (var-search @state-atom)))))
  (testing "there is nothing to add without suggestions"
    (let [state-atom (dependable-atom/atom {:vars [["example.a" "alpha"]]
                                            :var-search {:text "beta"
                                                         :selected-index 0}
                                            :cart []
                                            :version 0})]
      (is (nil? (add-var-search-suggestion! state-atom)))
      (is (= [] (:cart @state-atom))))))

(defn- focus-graph!
  "Moves the keyboard focus to the graph view so that its shortcuts, including
  command wheel zooming, work again."
  []
  (when (bound? #'keyboard/state-atom)
    (when-let [scene-graph (:scene-graph @keyboard/state-atom)]
      (when-let [graph-node (scene-graph/find-first #(= :spring-view (:type %))
                                                    scene-graph)]
        (keyboard/move-focus-2! graph-node)))))

(defn- search-box-keyboard-event-handler
  "Handles the keys that move the selection in the suggestions and that add the
  selected suggestion to the cart. The handler is on the ancestor of the
  focused text field, so it sees the events during the descent before the text
  field. Other keys are left to the text field."
  [state-atom _node event]
  (if (and (= :key-pressed (:type event))
           (= :descent (:phase event)))
    (let [state @state-atom
          suggestion-count (count (search-suggestions state))]
      (cond
        (= :escape (:key event))
        (do
          (when (not (string/blank? (:text (var-search state))))
            (clear-var-search! state-atom))
          (focus-graph!)
          :stop-propagation)

        (and (= :down (:key event))
             (pos? suggestion-count))
        (do
          (move-var-search-selection! state-atom 1)
          :stop-propagation)

        (and (= :up (:key event))
             (pos? suggestion-count))
        (do
          (move-var-search-selection! state-atom -1)
          :stop-propagation)

        (and (= :enter (:key event))
             (pos? suggestion-count))
        (do
          (add-var-search-suggestion! state-atom)
          :stop-propagation)

        :else
        event))
    event))

(deftest test-search-box-enter-adds-the-selected-suggestion-to-the-cart
  (let [state-atom (dependable-atom/atom {:vars [["example.a" "alpha"]
                                                 ["example.b" "beta"]]
                                          :var-search {:text "alpha"
                                                       :selected-index 0}
                                          :cart []
                                          :version 0})
        key-event (fn [key]
                    {:type :key-pressed
                     :key key
                     :phase :descent})]
    (testing "enter adds the selected suggestion to the cart"
      (is (= :stop-propagation
             (search-box-keyboard-event-handler state-atom nil
                                                (key-event :enter))))
      (is (= [["example.a" "alpha"]] (:cart @state-atom)))
      (is (= "" (:text (var-search @state-atom)))))

    (testing "down and up move the selection"
      (set-var-search-text! state-atom "a")
      (is (= :stop-propagation
             (search-box-keyboard-event-handler state-atom nil
                                                (key-event :down))))
      (is (= 1 (:selected-index (var-search @state-atom))))
      (is (= :stop-propagation
             (search-box-keyboard-event-handler state-atom nil
                                                (key-event :up))))
      (is (= 0 (:selected-index (var-search @state-atom)))))

    (testing "escape clears the search"
      (is (= :stop-propagation
             (search-box-keyboard-event-handler state-atom nil
                                                (key-event :escape))))
      (is (= "" (:text (var-search @state-atom)))))

    (testing "other keys are left to the text field"
      (is (= {:type :key-pressed
              :key :a
              :character "a"
              :phase :descent}
             (search-box-keyboard-event-handler state-atom nil
                                                {:type :key-pressed
                                                 :key :a
                                                 :character "a"
                                                 :phase :descent}))))))

(deftest test-escape-moves-focus-out-of-the-search-box
  (with-bindings (keyboard/state-bindings)
    (let [graph-node {:type :spring-view
                      :id [:graph]
                      :can-gain-focus? true}
          search-node {:type :text-area
                       :id [:search]
                       :can-gain-focus? true}
          scene-graph {:id []
                       :children [graph-node search-node]}
          state-atom (dependable-atom/atom
                      {:vars [["example.a" "alpha"]]
                       :var-search {:text "alpha"
                                    :selected-index 0}
                       :cart []
                       :version 0})]
      (swap! keyboard/state-atom assoc :scene-graph scene-graph
             :focused-node-id [:search]
             :focused-node search-node
             :focused-handler nil)
      (is (= :stop-propagation
             (search-box-keyboard-event-handler
              state-atom
              nil
              {:type :key-pressed
               :key :escape
               :phase :descent})))
      (is (= "" (:text (var-search @state-atom))))
      (is (= [:graph] (:focused-node-id @keyboard/state-atom))))))

(deftest test-graph-clicks-move-focus-to-the-graph
  (letfn [(with-search-focused [function]
            (with-bindings (keyboard/state-bindings)
              (let [graph-node {:type :spring-view
                                :id [:graph]
                                :can-gain-focus? true}
                    search-node {:type :text-area
                                 :id [:search]
                                 :can-gain-focus? true}
                    scene-graph {:id []
                                 :children [graph-node search-node]}]
                (swap! keyboard/state-atom assoc :scene-graph scene-graph
                       :focused-node-id [:search]
                       :focused-node search-node
                       :focused-handler nil)
                (function)
                (is (= [:graph] (:focused-node-id @keyboard/state-atom))))))]
    (testing "clicking the graph background"
      (with-search-focused
        (fn []
          (spring-view-mouse-event-handler
           (dependable-atom/atom {:vars []
                                  :selected-index nil
                                  :cart []
                                  :version 0})
           nil
           {:type :mouse-clicked
            :handling-phase :on-target}))))
    (testing "clicking a graph node"
      (with-search-focused
        (fn []
          (graph-mouse-event-handler
           (dependable-atom/atom {:vars []
                                  :selected-index nil
                                  :cart []
                                  :version 0})
           #{}
           nil
           {:type :mouse-clicked
            :handling-phase :on-target}))))
    (testing "clicking a graph label"
      (with-search-focused
        (fn []
          (label-mouse-event-handler
           (dependable-atom/atom {:vars [:a]
                                  :selected-index nil
                                  :selected-var nil
                                  :cart []
                                  :version 0})
           :a
           nil
           {:type :mouse-clicked
            :handling-phase :on-target}))))))

(def ^:private search-box-border-color [0.55 0.55 0.6 1.0])
(def ^:private search-box-border-line-width 2)
(def ^:private search-box-width 200)
(def ^:private search-hint-color [0.65 0.65 0.7])

(defn- fill-width
  "Returns a layout that gives the child the given width and places the child
  over the whole width. The text area of the search box shrinks to the width of
  its text, so filling the width makes the whole box handle the mouse clicks."
  [width child]
  {:children [child]
   :get-size (fn [node _available-width _available-height]
               {:width width
                :height (:height (first (:children node)))})
   :available-area-for-children (fn [_node _available-width available-height]
                                  [{:available-width width
                                    :available-height available-height}])
   :make-layout (fn [node]
                  (update node :children
                          (fn [[child]]
                            [(placing/place-child child
                                                  0
                                                  0
                                                  width
                                                  (:height child))])))})

(defn- search-text-field
  [state-atom font]
  [text-area/text-area-3
   {:style {:color chip/text-color
            :font font}
    :text (:text (var-search @state-atom))
    :on-text-change (fn [text]
                      (set-var-search-text! state-atom text))}])

(defn- search-box
  "Returns the search box that is shown to the right of the tab headers. The
  box searches the vars by their fully qualified names. It is drawn with an
  edge line only, without a background, and it has the same height as the chips
  next to it."
  [state-atom font]
  (assoc (layouts/with-margin
           chip/outer-margin
           (layouts/box 10
                        (visuals/rectangle-2 :fill-color nil
                                             :draw-color search-box-border-color
                                             :line-width search-box-border-line-width
                                             :corner-arc-radius chip/corner-arc-radius)
                        (layouts/superimpose
                         (fill-width search-box-width
                                     (search-text-field state-atom font))
                         (when (string/blank? (:text (var-search @state-atom)))
                           (assoc (chip/text "search vars" search-hint-color font)
                                  :local-id :var-search-hint)))))
         :local-id :var-search
         :keyboard-event-handler [search-box-keyboard-event-handler state-atom]))

(deftest test-search-box-has-no-background-and-a-border-line
  (with-bindings (application/create-event-handling-state)
    (let [state-atom (dependable-atom/atom {:vars [["example.a" "alpha"]]
                                            :version 0})
          box (search-box state-atom (visuals/default-font))
          rectangle (first (filter #(= :flow-gl.gui.visuals/rectangle (:type %))
                                   (tree-seq coll? seq box)))]
      (is (nil? (:fill-color rectangle)))
      (is (= search-box-border-color (:draw-color rectangle)))
      (is (= 4 (count (:draw-color rectangle))))
      (is (= search-box-border-line-width (:line-width rectangle))))))

(deftest test-search-box-has-a-text-field-and-a-keyboard-handler
  (with-bindings (application/create-event-handling-state)
    (let [state-atom (dependable-atom/atom {:vars [["example.a" "alpha"]]
                                            :version 0})
          box (search-box state-atom (visuals/default-font))
          text-field-calls (filter #(and (vector? %)
                                         (identical? text-area/text-area-3
                                                     (first %)))
                                   (tree-seq coll? seq box))]
      (is (= :var-search (:local-id box)))
      (is (= 1 (count text-field-calls)))
      (is (some? (:keyboard-event-handler box))))))

(deftest test-search-box-text-field-handles-clicks-over-the-whole-box
  (with-bindings (application/create-event-handling-state)
    (let [state-atom (dependable-atom/atom {:vars [["example.a" "alpha"]]
                                            :version 0})
          box (search-box state-atom (small-spring-graph-font))
          laid-out (layout/layout-scene-graph
                    (view-compiler/compile-view-calls box)
                    1000 700)
          focusable-nodes (filter :can-gain-focus?
                                  (scene-graph/flatten laid-out))]
      (is (= 1 (count focusable-nodes)))
      (testing "the focusable text field covers the whole width of the box"
        (is (<= search-box-width (:width (first focusable-nodes))))))))

(defn- search-suggestion-mouse-event-handler
  [state-atom var _node event]
  (if (= :mouse-clicked (:type event))
    (do
      (add-var-search-var! state-atom var)
      :stop)
    event))

(defn- search-suggestion
  "Returns the suggestion as the same label that is used in the graph and in
  the cart. Clicking the suggestion adds the var to the cart."
  [state-atom var index]
  (let [state @state-atom
        selected? (= index (:selected-index (var-search state)))
        tags (:tags state)
        tag-associations (:tag-associations state)
        tag-colors (tag/tag-colors tags)
        tag-var-counts (tag/tag-var-counts tag-associations)]
    {:local-id [:search-suggestion var]
     :mouse-event-handler (fn [_node event]
                            (search-suggestion-mouse-event-handler state-atom
                                                                   var
                                                                   nil
                                                                   event))
     :node (dissoc (label-content state-atom
                                  var
                                  (if selected?
                                    selected-label-color
                                    (get (:namespace-colors state)
                                         (var-namespace var)
                                         [1.0 1.0 1.0]))
                                  (label-values state
                                                var
                                                (tags-of-var tags
                                                             (get tag-associations var #{}))
                                                tag-colors
                                                tag-var-counts)
                                  search-suggestion-mouse-event-handler)
                   :local-id)}))

(deftest test-search-suggestion-adds-the-var-to-the-cart
  (let [state-atom (dependable-atom/atom {:vars [["example.a" "alpha"]]
                                          :var-search {:text "alpha"
                                                       :selected-index 0}
                                          :cart []
                                          :namespace-colors {}
                                          :tags []
                                          :tag-associations {}
                                          :version 0})
        suggestion (search-suggestion state-atom ["example.a" "alpha"] 0)]
    (is (= [:search-suggestion ["example.a" "alpha"]]
           (:local-id suggestion)))
    (is (map? (:node suggestion)))
    (is (contains? (:node suggestion) :children))
    (is (= :stop ((:mouse-event-handler suggestion)
                  suggestion
                  {:type :mouse-clicked})))
    (is (= [["example.a" "alpha"]] (:cart @state-atom)))
    (is (= "" (:text (var-search @state-atom))))))

(deftest test-selecting-a-search-result-moves-focus-to-the-graph
  (letfn [(with-search-focused [function]
            (with-bindings (keyboard/state-bindings)
              (let [graph-node {:type :spring-view
                                :id [:graph]
                                :can-gain-focus? true}
                    search-node {:type :text-area
                                 :id [:search]
                                 :can-gain-focus? true}
                    scene-graph {:id []
                                 :children [graph-node search-node]}]
                (swap! keyboard/state-atom assoc :scene-graph scene-graph
                       :focused-node-id [:search]
                       :focused-node search-node
                       :focused-handler nil)
                (function)
                (is (= [:graph] (:focused-node-id @keyboard/state-atom))))))]
    (testing "clicking a suggestion"
      (with-search-focused
        (fn []
          (let [var ["example.a" "alpha"]
                state-atom (dependable-atom/atom
                            {:vars [var]
                             :var-search {:text "alpha"
                                          :selected-index 0}
                             :cart []
                             :selected-index nil
                             :version 0})]
            (search-suggestion-mouse-event-handler
             state-atom var nil {:type :mouse-clicked})))))
    (testing "pressing enter on a suggestion"
      (with-search-focused
        (fn []
          (let [var ["example.a" "alpha"]
                state-atom (dependable-atom/atom
                            {:vars [var]
                             :var-search {:text "alpha"
                                          :selected-index 0}
                             :cart []
                             :selected-index nil
                             :version 0})]
            (search-box-keyboard-event-handler
             state-atom
             nil
             {:type :key-pressed
              :key :enter
              :phase :descent})))))))

(defn- search-dropdown
  "Returns the dropdown that lists the vars matching the search text, or nil
  when there is nothing to suggest."
  [state-atom]
  (let [state @state-atom
        suggestions (search-suggestions state)]
    (when (seq suggestions)
      (assoc (layouts/box 5
                          (visuals/rectangle-2 :fill-color panel-background-color
                                               :corner-arc-radius 20)
                          (layouts/with-maximum-size
                            search-dropdown-width
                            nil
                            (layouts/vertically-2
                             {}
                             (map-indexed (fn [index var]
                                            [search-suggestion state-atom var index])
                                          suggestions))))
             :local-id :search-dropdown
             :z 2))))

(deftest test-search-dropdown-lists-the-matching-vars
  (let [state-atom (dependable-atom/atom {:vars [["example.a" "alpha"]
                                                 ["example.b" "beta"]]
                                          :var-search {:text "example.a"
                                                       :selected-index 0}
                                          :namespace-colors {}
                                          :tags []
                                          :tag-associations {}
                                          :canvas-height 700
                                          :version 0})
        dropdown (search-dropdown state-atom)
        suggestion-vars (->> (tree-seq coll? seq dropdown)
                             (filter #(and (vector? %)
                                           (identical? search-suggestion (first %))))
                             (mapv #(nth % 2)))]
    (is (= [["example.a" "alpha"]] suggestion-vars)))
  (testing "there is no dropdown without a query"
    (is (nil? (search-dropdown (dependable-atom/atom
                                {:vars [["example.a" "alpha"]]
                                 :canvas-height 700}))))))

(defn- place-search-box-and-suggestions
  "Places the search box at the origin and the suggestions above it with the
  right edges aligned. Only the measured sizes are used, so the search box
  does not have to be laid out first."
  [node]
  (let [[search-box dropdown] (:children node)
        placed-search-box (placing/place-child search-box
                                               0
                                               0
                                               (:width search-box)
                                               (:height search-box))]
    (assoc node
           :children
           (if dropdown
             [placed-search-box
              (placing/place-child dropdown
                                   (- (:width search-box) (:width dropdown))
                                   (- (:height dropdown))
                                   (:width dropdown)
                                   (:height dropdown))]
             [placed-search-box]))))

(deftest test-place-search-box-and-suggestions
  (with-bindings (application/create-event-handling-state)
    (let [node {:children [{:type ::search-box :width 230 :height 60}
                           {:type :search-dropdown :width 400 :height 90}]}
          placed (place-search-box-and-suggestions node)
          [search-box dropdown] (:children placed)]
      (is (= [0 0 230 60]
             ((juxt :x :y :width :height) search-box)))
      (is (= [-170 -90 400 90]
             ((juxt :x :y :width :height) dropdown))))
    (testing "without suggestions only the search box is placed"
      (is (= 1 (count (:children (place-search-box-and-suggestions
                                  {:children [{:width 230 :height 60}]}))))))))

(defn- search-box-with-suggestions
  "Returns the search box together with the search suggestions. The
  suggestions are children of the search box, so they are placed from its
  measured size instead of from the layout of the whole panel."
  [state-atom font]
  (let [search-box (search-box state-atom font)
        dropdown (search-dropdown state-atom)]
    {:type ::search-box-with-suggestions
     :children (cond-> [search-box]
                 dropdown
                 (conj dropdown))
     :get-size (fn [node _available-width _available-height]
                 (let [search-box (first (:children node))]
                   {:width (:width search-box)
                    :height (:height search-box)}))
     :available-area-for-children
     (fn [node available-width available-height]
       (repeat (count (:children node))
               {:available-width available-width
                :available-height available-height}))
     :make-layout place-search-box-and-suggestions}))

(deftest test-search-suggestions-are-placed-above-the-search-box
  (with-bindings (application/create-event-handling-state)
    (let [state-atom (dependable-atom/atom
                      {:vars [["example.a" "alpha"]
                              ["example.b" "beta"]
                              ["example.c" "gamma"]
                              ["example.d" "delta"]
                              ["example.e" "epsilon"]]
                       :namespace-colors {}
                       :tags []
                       :tag-associations {}
                       :active-tab :group-layout
                       :filter-panel-hidden? false
                       :var-search {:text "e" :selected-index 0}
                       :source-scroll-state-atom (dependable-atom/atom {:x 0 :y 0})
                       :cart-scroll-state-atom (dependable-atom/atom {:x 0 :y 0})
                       :version 0})
          scene (search-box-with-suggestions state-atom
                                             (small-spring-graph-font))
          laid-out (layout/layout-node-in-two-passes
                    (view-compiler/compile-view-calls scene)
                    1000 700)
          [search-box dropdown] (:children laid-out)]
      (is (= 4 (count (search-suggestions @state-atom))))
      (testing "the suggestions do not make the search box taller"
        (is (= (:height search-box) (:height laid-out))))
      (testing "the bottom edge of the dropdown is the top edge of the search box"
        (is (== (:y search-box)
                (+ (:y dropdown) (:height dropdown)))))
      (testing "the right edge of the dropdown is the right edge of the search box"
        (is (== (+ (:x search-box) (:width search-box))
                (+ (:x dropdown) (:width dropdown))))))))

(def ^:private visualization-toggle-color [0.30 0.50 0.38])

(def ^:private minimum-group-spacing 0.2)
(def ^:private maximum-group-spacing 4.0)
(def ^:private group-spacing-slider-width 300)
(def ^:private group-spacing-slider-height 28)
(def ^:private group-spacing-slider-padding 10.0)
(def ^:private group-spacing-slider-knob-radius 9.0)
(def ^:private group-spacing-wheel-step 0.1)

(defn- clamp-group-spacing
  [spacing]
  (max (double minimum-group-spacing)
       (min (double maximum-group-spacing)
            (double spacing))))

(deftest test-clamp-group-spacing
  (is (= 1.0 (clamp-group-spacing 1.0)))
  (is (= minimum-group-spacing (clamp-group-spacing -10)))
  (is (= maximum-group-spacing (clamp-group-spacing 10))))

(defn- group-spacing-at-position
  "Returns the group spacing that the position on the slider selects."
  [width x]
  (let [usable-width (- (double width)
                        (* 2.0 group-spacing-slider-padding))]
    (if (pos? usable-width)
      (let [ratio (max 0.0
                       (min 1.0
                            (/ (- (double x) group-spacing-slider-padding)
                               usable-width)))]
        (clamp-group-spacing (+ (double minimum-group-spacing)
                                (* ratio (- (double maximum-group-spacing)
                                            (double minimum-group-spacing))))))
      (double minimum-group-spacing))))

(deftest test-group-spacing-at-position
  (let [width 200.0]
    (is (= minimum-group-spacing
           (group-spacing-at-position width 0.0)))
    (is (= maximum-group-spacing
           (group-spacing-at-position width width)))
    (is (< (Math/abs (- (group-spacing-at-position width (/ width 2.0))
                        (/ (+ minimum-group-spacing maximum-group-spacing) 2.0)))
           1.0e-9))))

(defn- group-spacing-slider-handle-x
  "Returns the middle point of the slider handle for the given spacing."
  [width spacing]
  (let [usable-width (- (double width)
                        (* 2.0 group-spacing-slider-padding))]
    (+ group-spacing-slider-padding
       (* usable-width
          (/ (- (clamp-group-spacing spacing)
                (double minimum-group-spacing))
             (- (double maximum-group-spacing)
                (double minimum-group-spacing)))))))

(deftest test-group-spacing-slider-handle-x
  (is (= group-spacing-slider-padding
         (group-spacing-slider-handle-x 200.0 minimum-group-spacing)))
  (is (= (- 200.0 group-spacing-slider-padding)
         (group-spacing-slider-handle-x 200.0 maximum-group-spacing))))

(defn- set-group-spacing!
  [state-atom spacing]
  (let [spacing (clamp-group-spacing spacing)]
    (swap! state-atom
           (fn [state]
             (if (= spacing (:group-spacing state 1.0))
               state
               (-> state
                   (assoc :group-spacing spacing)
                   (update :version inc)))))))

(deftest test-set-group-spacing
  (let [state-atom (dependable-atom/atom {:group-spacing 1.0
                                          :version 0})]
    (set-group-spacing! state-atom 2.0)
    (is (= 2.0 (:group-spacing @state-atom)))
    (is (= 1 (:version @state-atom)))
    (testing "the spacing stays inside the allowed range"
      (set-group-spacing! state-atom 100)
      (is (= maximum-group-spacing (:group-spacing @state-atom))))))

(defn- set-group-spacing-dragging!
  [state-atom dragging?]
  (swap! state-atom
         (fn [state]
           (if (= dragging? (boolean (:group-spacing-dragging? state)))
             state
             (-> state
                 (assoc :group-spacing-dragging? dragging?)
                 (update :version inc))))))

(deftest test-set-group-spacing-dragging
  (let [state-atom (dependable-atom/atom {:version 0})]
    (set-group-spacing-dragging! state-atom true)
    (is (true? (:group-spacing-dragging? @state-atom)))
    (is (= 1 (:version @state-atom)))
    (set-group-spacing-dragging! state-atom true)
    (is (= 1 (:version @state-atom)))
    (set-group-spacing-dragging! state-atom false)
    (is (false? (:group-spacing-dragging? @state-atom)))
    (is (= 2 (:version @state-atom)))))

(defn- group-spacing-slider
  [state-atom]
  (let [state @state-atom
        spacing (or (:group-spacing state) 1.0)]
    {:type ::group-spacing-slider
     :local-id :group-spacing-slider
     :height group-spacing-slider-height
     :version (:version state)
     :spacing spacing
     :get-size (fn [_node _available-width _available-height]
                 {:width group-spacing-slider-width
                  :height group-spacing-slider-height})
     :image-function-parameter-keys [:width :height :version :scale]
     :draw-function
     (fn [^Graphics2D graphics width height _version _scale]
       (let [width (double width)
             height (double height)
             track-y (/ height 2.0)
             knob-x (group-spacing-slider-handle-x width spacing)
             selected-color (Color. 100 190 140)
             track-color (Color. 80 80 90)
             knob-color (Color. 210 230 220)]
         (.setRenderingHint graphics
                            RenderingHints/KEY_ANTIALIASING
                            RenderingHints/VALUE_ANTIALIAS_ON)
         (.setStroke graphics
                     (BasicStroke. 4.0
                                   BasicStroke/CAP_ROUND
                                   BasicStroke/JOIN_ROUND))
         (.setColor graphics track-color)
         (.drawLine graphics
                    (int group-spacing-slider-padding)
                    (int track-y)
                    (int (- width group-spacing-slider-padding))
                    (int track-y))
         (.setColor graphics selected-color)
         (.drawLine graphics
                    (int group-spacing-slider-padding)
                    (int track-y)
                    (int knob-x)
                    (int track-y))
         (.setColor graphics knob-color)
         (.fill graphics
                (Ellipse2D$Double. (- knob-x group-spacing-slider-knob-radius)
                                   (- track-y group-spacing-slider-knob-radius)
                                   (* 2.0 group-spacing-slider-knob-radius)
                                   (* 2.0 group-spacing-slider-knob-radius)))))
     :mouse-event-handler
     (fn [node event]
       (let [event-type (:type event)
             local-x (:local-x event)
             dragging? (boolean (:group-spacing-dragging? @state-atom))]
         (cond
           (= :mouse-wheel-rotated event-type)
           (do
             (let [rotation (or (:precise-wheel-rotation event)
                                (:wheel-rotation event)
                                0)
                   adjustment (* group-spacing-wheel-step
                                 (if (:horizontal? event)
                                   (- (double rotation))
                                   (double rotation)))]
               (set-group-spacing! state-atom
                                   (+ (or (:group-spacing @state-atom) 1.0)
                                      adjustment)))
             :stop)

           (and (= :mouse-pressed event-type)
                (number? local-x))
           (do
             (set-group-spacing! state-atom
                                 (group-spacing-at-position (:width node)
                                                            local-x))
             (set-group-spacing-dragging! state-atom true)
             :stop)

           (and (= :mouse-moved event-type)
                dragging?
                (number? local-x))
           (do
             (set-group-spacing! state-atom
                                 (group-spacing-at-position (:width node)
                                                            local-x))
             :stop)

           (contains? #{:mouse-released :mouse-left} event-type)
           (do
             (set-group-spacing-dragging! state-atom false)
             (if (= :mouse-released event-type)
               :stop
               event))

           :else
           event)))}))

(deftest test-group-spacing-slider-maps-mouse-to-spacing
  (let [state-atom (dependable-atom/atom {:group-spacing 1.0
                                          :version 0})
        slider (group-spacing-slider state-atom)
        press (assoc slider :width 200)
        handler (:mouse-event-handler slider)]
    (testing "a move without a pressed button does not change the spacing"
      (handler press {:type :mouse-moved
                      :local-x 0})
      (is (= 1.0 (:group-spacing @state-atom)))
      (is (not (:group-spacing-dragging? @state-atom))))
    (testing "pressing anywhere on the slider sets the value and starts dragging"
      (handler press {:type :mouse-pressed
                      :local-x 0})
      (is (true? (:group-spacing-dragging? @state-atom)))
      (is (= minimum-group-spacing (:group-spacing @state-atom)))
      (handler press {:type :mouse-moved
                      :local-x 200})
      (is (= maximum-group-spacing (:group-spacing @state-atom))))
    (testing "releasing stops the following"
      (handler press {:type :mouse-released
                      :local-x 200})
      (is (false? (:group-spacing-dragging? @state-atom)))
      (handler press {:type :mouse-moved
                      :local-x 100})
      (is (= maximum-group-spacing (:group-spacing @state-atom))))
    (testing "vertical wheel rotates the slider"
      (set-group-spacing! state-atom 1.0)
      (is (= :stop
             (handler press {:type :mouse-wheel-rotated
                             :precise-wheel-rotation 1.0})))
      (is (< (Math/abs (- (:group-spacing @state-atom)
                          (+ 1.0 group-spacing-wheel-step)))
             1.0e-9)))
    (testing "horizontal wheel rotates the slider in the opposite direction"
      (set-group-spacing! state-atom 1.0)
      (is (= :stop
             (handler press {:type :mouse-wheel-rotated
                             :horizontal? true
                             :precise-wheel-rotation -1.0})))
      (is (< (Math/abs (- (:group-spacing @state-atom)
                          (+ 1.0 group-spacing-wheel-step)))
             1.0e-9)))))

(defn- visualization-toggle-chip
  [state-atom key label font]
  (chip/node [:visualization-toggle key]
             visualization-toggle-color
             (visualization-flag @state-atom key)
             (chip/text label chip/text-color font)
             (fn [_node event]
               (if (= :mouse-clicked (:type event))
                 (do
                   (toggle-visualization-option! state-atom key)
                   :stop)
                 event))))

(deftest test-visualization-toggle-chip-toggles-the-option
  (let [state-atom (dependable-atom/atom {:version 0})
        chip (visualization-toggle-chip state-atom
                                        :show-var-labels?
                                        "var labels (d)"
                                        (visuals/default-font))]
    (is (= :stop ((:mouse-event-handler chip) chip {:type :mouse-clicked})))
    (is (true? (visualization-flag @state-atom :show-var-labels?)))
    (is (= :stop ((:mouse-event-handler chip) chip {:type :mouse-clicked})))
    (is (false? (visualization-flag @state-atom :show-var-labels?)))))

(defn- visualization-tab-content
  [state-atom font]
  (let [spacing (or (:group-spacing @state-atom) 1.0)]
    (layouts/vertically-2
     {}
     (layouts/flow
      [visualization-toggle-chip state-atom :show-var-labels?
       (shortcut-label "var labels" :toggle-var-labels) font]
      [visualization-toggle-chip state-atom :show-var-namespaces?
       "var namespaces" font]
      [visualization-toggle-chip state-atom :show-var-counts?
       "var counts" font]
      [visualization-toggle-chip state-atom :show-var-tags?
       "var tags" font])
     (layouts/horizontally-2
      {:centered true
       :margin 10}
      (text (str "group spacing " (format "%.2f" (double spacing)))
            [1.0 1.0 1.0]
            font)
      (group-spacing-slider state-atom)))))

(deftest test-visualization-tab-shows-the-var-labels-shortcut
  (let [state-atom (dependable-atom/atom {:version 0})
        content (visualization-tab-content state-atom (visuals/default-font))]
    (is (some #{"var labels (d)"}
              (tree-seq coll? seq content)))))

(defn- chip-scroll-state-atom
  "Returns the scroll state atom of the chip listing of the tab."
  [state tab]
  (or (get-in state [:chip-scroll-state-atoms tab])
      (dependable-atom/atom {:x 0 :y 0})))

(defn- chip-scroll-pane
  "Returns the content inside a clipped scroll pane. The content scrolls with
  the mouse wheel. The clip node is placed at the origin of its wrapper so that
  the clipped image is rendered at the right position."
  [state-atom tab content]
  (let [scroll-state-atom (chip-scroll-state-atom @state-atom tab)]
    (assoc (fill-available-area
            (source-scroll-view scroll-state-atom content))
           :type :scroll-pane
           :local-id [:chip-scroll-pane tab])))

(defn- tab-content
  [state-atom font]
  (case (active-tab @state-atom)
    :group-layout
    [chip-scroll-pane
     state-atom
     :group-layout
     (layouts/vertically-2 {}
                           [tag/tag-filter-list state-atom :group-layout font]
                           [namespace-filter/namespace-filter-list
                            state-atom
                            :group-layout
                            (:namespace-colors @state-atom)
                            font]
                           [var-filter/defining-form-filter-list
                            state-atom :group-layout font]
                           [var-filter/visibility-filter-list
                            state-atom :group-layout font])]

    :filters
    [chip-scroll-pane
     state-atom
     :filters
     (layouts/vertically-2 {}
                           [tag/tag-filter-list state-atom :filters font]
                           [namespace-filter/namespace-filter-list
                            state-atom
                            :filters
                            (:namespace-colors @state-atom)
                            font]
                           [var-filter/defining-form-filter-list
                            state-atom :filters font]
                           [var-filter/visibility-filter-list
                            state-atom :filters font])]

    :cart
    {:local-id :cart-content
     :node [cart-tab-content state-atom font]}

    :tags
    [chip-scroll-pane
     state-atom
     :tags
     [tag/tag-list state-atom font]]

    :neighbours
    {:local-id :neighbours-content
     :node [neighbours/neighbours-tab-content
            state-atom
            neighbour-label
            font]}

    :visualization
    {:local-id :visualization-content
     :node [visualization-tab-content state-atom font]}

    nil))

(def ^:private panel-resize-handle-height 10)

(defn- panel-resize-handle
  "Returns the draggable top edge of the panel."
  [state-atom]
  (let [state @state-atom]
    {:type ::panel-resize-handle
     :local-id :panel-resize-handle
     :z 1
     :version (:version state)
     :get-size (fn [_node available-width _available-height]
                 {:width available-width
                  :height panel-resize-handle-height})
     :image-function-parameter-keys [:width :height :version]
     :draw-function
     (fn [^Graphics2D graphics width height _version]
       (let [bar-width (min 120.0 (* 0.15 (double width)))
             bar-height 4.0
             bar-x (/ (- (double width) bar-width) 2.0)
             bar-y (/ (- (double height) bar-height) 2.0)]
         (.setRenderingHint graphics
                            RenderingHints/KEY_ANTIALIASING
                            RenderingHints/VALUE_ANTIALIAS_ON)
         (.setColor graphics (Color. 150 150 165 200))
         (.fillRoundRect graphics
                         (int bar-x)
                         (int bar-y)
                         (int bar-width)
                         (int bar-height)
                         (int bar-height)
                         (int bar-height))))
     :mouse-event-handler
     (fn [_node event]
       (let [event-type (:type event)
             event-y (event-y-coordinate event)
             dragging? (boolean (:filter-panel-height-dragging? @state-atom))]
         (cond
           (and (= :mouse-pressed event-type)
                (number? event-y))
           (do
             (set-filter-panel-height! state-atom
                                       (panel-height-at-event @state-atom
                                                              (assoc event :y event-y)))
             (set-filter-panel-height-dragging! state-atom true)
             :stop)

           (and (= :mouse-moved event-type)
                dragging?
                (number? event-y))
           (do
             (set-filter-panel-height! state-atom
                                       (panel-height-at-event @state-atom
                                                              (assoc event :y event-y)))
             :stop)

           (= :mouse-released event-type)
           (do
             (set-filter-panel-height-dragging! state-atom false)
             :stop)

           :else
           event)))}))

(defn- tabbed-panel
  [state-atom]
  (let [state @state-atom
        canvas-height (long (:canvas-height state))
        font (small-spring-graph-font)]
    (if (filter-panel-hidden? state)
      (bottom-right-aligned
       (panel-box
        (filter-panel-toggle-button state-atom font)))
      (let [panel-height (filter-panel-height state)]
        (bottom-panel (- canvas-height panel-height)
                      panel-height
                      (layouts/superimpose
                       (bottom-aligned
                        (panel-box
                         (layouts/fill
                          :down
                          (layouts/vertically-2 {}
                                                (layouts/superimpose
                                                 ;; The tab buttons wrap before the
                                                 ;; search and close buttons so
                                                 ;; that they do not overlap.
                                                 (layouts/with-maximum-size
                                                   (max 100
                                                        (- (:canvas-width state)
                                                           500))
                                                   nil
                                                   (layouts/flow
                                                    (map (fn [tab]
                                                           [tab-button state-atom tab font])
                                                         (available-tabs state))))
                                                 (top-right-aligned
                                                  (apply layouts/horizontally-2
                                                         {}
                                                         (remove nil?
                                                                 [[search-box-with-suggestions state-atom font]
                                                                  [filter-panel-toggle-button state-atom font]]))))
                                                (layouts/flow
                                                 (when (contains? #{:group-layout :filters}
                                                                  (active-tab state))
                                                   [clear-tab-button state-atom font])))
                          [tab-content state-atom font])))
                       (panel-resize-handle state-atom)))))))

(defn- find-laid-out-node
  "Returns the first laid-out node that matches the predicate."
  [node predicate]
  (when (map? node)
    (if (predicate node)
      node
      (some #(find-laid-out-node % predicate)
            (:children node)))))

(deftest test-chip-tabs-have-scroll-panes-outside-the-clear-button
  (with-bindings (application/create-event-handling-state)
    (doseq [active-tab [:group-layout :filters :tags]]
      (testing (str active-tab)
        (let [scroll-state-atom (dependable-atom/atom {:x 0 :y 0})
              state-atom (dependable-atom/atom
                          {:canvas-height 700
                           :canvas-width 1000
                           :tags (mapv (fn [id] {:id id :label (str "tag-" id)})
                                       (range 20))
                           :tag-associations {}
                           :vars [["example.a" "x"]]
                           :namespace-colors {}
                           :selected-var ["example.a" "x"]
                           :active-tab active-tab
                           :filter-panel-hidden? false
                           :chip-selections {}
                           :chip-scroll-state-atoms {active-tab scroll-state-atom}
                           :version 0})
              panel (tabbed-panel state-atom)
              laid-out (layout/layout-scene-graph
                        (view-compiler/compile-view-calls panel)
                        1000 700)
              scroll-pane (find-laid-out-node
                           laid-out
                           #(= [:chip-scroll-pane active-tab] (:local-id %)))
              clip-node (find-laid-out-node scroll-pane
                                            #(= :clip (:type %)))]
          (is (some? scroll-pane))
          (is (= :scroll-pane (:type scroll-pane)))
          (is (some? clip-node))
          (testing "the chips can be scrolled"
            (is (= :stop
                   ((:mouse-event-handler clip-node)
                    clip-node
                    {:type :mouse-wheel-rotated
                     :handling-phase :going-down
                     :precise-wheel-rotation 2.0})))
            (is (neg? (:y @scroll-state-atom))))
          (when (contains? #{:group-layout :filters} active-tab)
            (let [clear-button (find-laid-out-node
                                laid-out
                                #(= [:clear-tab active-tab] (:local-id %)))]
              (is (some? clear-button))
              (testing "the clear button is above the scroll pane"
                (is (<= (+ (:y clear-button) (:height clear-button))
                        (:y scroll-pane)))))))))))

(deftest test-panel-resize-handle-drags-the-panel-height
  (let [state-atom (dependable-atom/atom
                    {:canvas-height 700
                     :canvas-width 1000
                     :filter-panel-height 350
                     :filter-panel-height-dragging? false
                     :version 0})
        handle (panel-resize-handle state-atom)
        handler (:mouse-event-handler handle)]
    (testing "a move without a press does not change the height"
      (handler handle {:type :mouse-moved :y 200})
      (is (= 350 (:filter-panel-height @state-atom)))
      (is (false? (:filter-panel-height-dragging? @state-atom))))
    (testing "pressing the top edge starts dragging and sets the height"
      (is (= :stop (handler handle {:type :mouse-pressed :y 300})))
      (is (= 400 (:filter-panel-height @state-atom)))
      (is (true? (:filter-panel-height-dragging? @state-atom))))
    (testing "moving changes the height"
      (is (= :stop (handler handle {:type :mouse-moved :y 200})))
      (is (= 500 (:filter-panel-height @state-atom))))
    (testing "releasing stops dragging"
      (is (= :stop (handler handle {:type :mouse-released :y 200})))
      (is (false? (:filter-panel-height-dragging? @state-atom)))
      (handler handle {:type :mouse-moved :y 100})
      (is (= 500 (:filter-panel-height @state-atom))))
    (testing "the height stays between the minimum and the canvas height"
      (handler handle {:type :mouse-pressed :y 699})
      (is (= minimum-tag-filter-panel-height
             (:filter-panel-height @state-atom)))
      (handler handle {:type :mouse-moved :y 0})
      (is (= 700 (:filter-panel-height @state-atom)))
      (handler handle {:type :mouse-released :y 0}))))

(deftest test-panel-resize-continues-when-the-mouse-leaves-the-handle
  (let [state-atom (dependable-atom/atom
                    {:canvas-height 700
                     :canvas-width 1000
                     :filter-panel-height 350
                     :filter-panel-height-dragging? true
                     :scroll-state-atom (dependable-atom/atom {:x 0 :y 0})
                     :version 0})]
    (is (= :stop (drag-event-handler state-atom
                                     {:type :mouse-moved
                                      :y 250})))
    (is (= 450 (:filter-panel-height @state-atom)))
    (is (= :stop (drag-event-handler state-atom
                                     {:type :mouse-released
                                      :y 250})))
    (is (false? (:filter-panel-height-dragging? @state-atom)))))

(deftest test-tabbed-panel-places-the-resize-handle-on-the-top-edge
  (with-bindings (application/create-event-handling-state)
    (let [panel-top-for (fn [panel-height]
                          (let [panel (tabbed-panel
                                       (dependable-atom/atom
                                        {:canvas-height 700
                                         :canvas-width 1000
                                         :tags []
                                         :tag-associations {}
                                         :vars [["example.a" "x"]]
                                         :namespace-colors {}
                                         :active-tab :group-layout
                                         :filter-panel-hidden? false
                                         :filter-panel-height panel-height
                                         :version 0}))
                                laid-out (layout/layout-scene-graph
                                          (view-compiler/compile-view-calls panel)
                                          1000 700)
                                handle (first
                                        (filter
                                         #(= :panel-resize-handle (:local-id %))
                                         (scene-graph/flatten laid-out)))]
                            (:y handle)))]
      (is (= 350 (panel-top-for nil)))
      (is (= 200 (panel-top-for 500))))))

(deftest test-tab-buttons-do-not-overlap-the-clear-button
  (with-bindings (application/create-event-handling-state)
    (let [panel (tabbed-panel
                 (dependable-atom/atom
                  {:canvas-height 700
                   :canvas-width 1000
                   :tags [{:id 0 :label "first"}]
                   :tag-associations {}
                   :vars [["example.a" "x"]]
                   :namespace-colors {}
                   :cart [["example.a" "x"]]
                   :selected-var ["example.a" "x"]
                   :selected-index 0
                   :active-tab :group-layout
                   :chip-selections {}
                   :filter-panel-hidden? false
                   :source-scroll-state-atom (dependable-atom/atom {:x 0 :y 0})
                   :cart-scroll-state-atom (dependable-atom/atom {:x 0 :y 0})
                   :version 0}))
          laid-out (layout/layout-scene-graph
                    (view-compiler/compile-view-calls panel)
                    1000 700)
          placed-nodes-by-local-id
          (letfn [(walk [node x y]
                    (let [x (+ x (or (:x node) 0))
                          y (+ y (or (:y node) 0))]
                      (concat (when (:local-id node)
                                [[(:local-id node) (assoc node :x x :y y)]])
                              (mapcat (fn [child]
                                        (walk child x y))
                                      (:children node)))))]
            (into {} (walk laid-out 0 0)))
          clear-button (get placed-nodes-by-local-id [:clear-tab :group-layout])
          tab-nodes (keep (fn [[local-id node]]
                            (when (and (vector? local-id)
                                       (= :tab (first local-id)))
                              node))
                          placed-nodes-by-local-id)]
      (is (= 6 (count tab-nodes)))
      (is (every? (fn [tab-node]
                    (or (not= (:y tab-node) (:y clear-button))
                        (<= (+ (:x tab-node) (:width tab-node))
                            (:x clear-button))))
                  tab-nodes))
      (testing "the clear button is below the tab buttons"
        (is (every? #(> (:y clear-button) (:y %)) tab-nodes))))))

(defn- view-call-functions
  "Returns the functions of the view calls in the view."
  [view]
  (set (keep (fn [node]
               (when (and (vector? node)
                          (fn? (first node)))
                 (first node)))
             (tree-seq coll? seq view))))

(defn- tab-view-calls
  "Returns the tab maps of the tab button view calls."
  [view]
  (into #{}
        (keep (fn [node]
                (when (and (vector? node)
                           (identical? tab-button (first node)))
                  (:id (nth node 2))))
              (tree-seq coll? seq view))))

(deftest test-tabbed-panel-has-the-tabs-and-the-clear-button
  (let [panel-for (fn [active-tab]
                    (tabbed-panel
                     (dependable-atom/atom
                      {:canvas-height 500
                       :canvas-width 1000
                       :tags [{:id 0 :label "first"}]
                       :tag-associations {}
                       :vars [["example.a" "x"]]
                       :namespace-colors {}
                       :active-tab active-tab
                       :filter-panel-hidden? false
                       :version 0})))
        panel (panel-for :group-layout)
        view-functions (view-call-functions panel)]
    (is (= #{:group-layout :filters :cart :visualization}
           (tab-view-calls panel)))
    (is (contains? view-functions clear-tab-button))
    (is (contains? view-functions filter-panel-toggle-button))
    (is (not (contains? (view-call-functions (panel-for :cart))
                        clear-tab-button)))))

(deftest test-panel-parts-are-view-calls
  (let [state-atom (dependable-atom/atom
                    {:canvas-height 500
                     :canvas-width 1000
                     :tags [{:id 0 :label "first"}]
                     :tag-associations {}
                     :vars [["example.a" "x"]]
                     :namespace-colors {}
                     :active-tab :filters
                     :filter-panel-hidden? false
                     :source-scroll-state-atom (dependable-atom/atom {:x 0 :y 0})
                     :version 0})
        font (small-spring-graph-font)
        panel-functions (view-call-functions (tabbed-panel state-atom))
        filter-functions (view-call-functions (tab-content state-atom font))]
    (testing "the tabbed panel caches its independent parts as view calls"
      (is (contains? panel-functions tab-content))
      (is (contains? panel-functions search-box-with-suggestions))
      (is (contains? panel-functions filter-panel-toggle-button)))
    (testing "the filter lists are view calls"
      (is (contains? filter-functions tag/tag-filter-list))
      (is (contains? filter-functions namespace-filter/namespace-filter-list))
      (is (contains? filter-functions var-filter/defining-form-filter-list))
      (is (contains? filter-functions var-filter/visibility-filter-list)))))

(deftest test-tabbed-panel-shows-the-source-and-tags-tabs-only-with-a-selection
  (let [base-state {:canvas-height 500
                    :canvas-width 1000
                    :tags []
                    :tag-associations {}
                    :vars [["example.a" "x"]]
                    :namespace-colors {}
                    :active-tab :group-layout
                    :filter-panel-hidden? false
                    :source-scroll-state-atom (dependable-atom/atom {:x 0 :y 0})
                    :version 0}
        state-atom-for (fn [state]
                         (dependable-atom/atom (merge base-state state)))
        panel-for (fn [state]
                    (tabbed-panel (state-atom-for state)))
        content-for (fn [state]
                      (tab-content (state-atom-for state)
                                   (small-spring-graph-font)))]
    (is (= #{:group-layout :filters :cart :visualization}
           (tab-view-calls (panel-for {}))))
    (is (= #{:group-layout :filters :cart :tags :neighbours :visualization}
           (tab-view-calls (panel-for {:selected-var ["example.a" "x"]}))))
    (testing "the cart content is shown only in the cart tab"
      (let [content-shown? (fn [content view-function]
                             (contains? (view-call-functions content)
                                        view-function))]
        (is (content-shown? (content-for {:selected-var ["example.a" "x"]
                                          :active-tab :cart})
                            cart-tab-content))
        (is (not (content-shown? (content-for {:selected-var ["example.a" "x"]})
                                 cart-tab-content)))))))

(defn- cart-label-mouse-event-handler
  "Handles a click on a var in the cart. A plain click makes the var the
  active var of the cart. Shift and command clicks change the cart like the
  clicks on a var in the graph."
  [state-atom var _node event]
  (if (= :mouse-clicked (:type event))
    (do
      (when-not (handle-var-click! state-atom var event)
        (activate-cart-var! state-atom var))
      :stop)
    event))

(deftest test-shift-click-cart-entry-adds-the-nearest-hop-vars-to-the-cart
  (let [state-atom (dependable-atom/atom {:vars [:a :b :c :d]
                                          :edges [[0 1] [1 2] [1 3]]
                                          :cart [:d :a]
                                          :selected-var :a
                                          :selected-index 1
                                          :version 0})
        shift-click {:type :mouse-clicked
                     :shift true}]
    (testing "adds the dependencies of the clicked var"
      (cart-label-mouse-event-handler state-atom :a nil shift-click)
      (is (= [:d :a :b] (:cart @state-atom)))
      (is (= :a (:selected-var @state-atom))))
    (testing "a second shift click adds the next hop"
      (cart-label-mouse-event-handler state-atom :a nil shift-click)
      (is (= [:d :a :b :c] (:cart @state-atom)))
      (is (= :a (:selected-var @state-atom))))))

(deftest test-shift-command-click-cart-entry-adds-dependencies-and-dependents
  (let [state-atom (dependable-atom/atom {:vars [:a :b :c :d]
                                          :edges [[3 0] [0 1] [1 2]]
                                          :cart [:a]
                                          :selected-var :a
                                          :selected-index 0
                                          :version 0})]
    (cart-label-mouse-event-handler state-atom :a nil
                                    {:type :mouse-clicked
                                     :shift true
                                     :meta true})
    (is (= [:a :b :d] (:cart @state-atom)))
    (is (= :a (:selected-var @state-atom)))))

(deftest test-command-click-cart-entry-removes-the-var-from-the-cart
  (let [state-atom (dependable-atom/atom {:vars [:a :b]
                                          :cart [:a :b]
                                          :selected-var :b
                                          :selected-index 1
                                          :version 0})]
    (cart-label-mouse-event-handler state-atom :a nil
                                    {:type :mouse-clicked
                                     :meta true})
    (is (= [:b] (:cart @state-atom)))
    (is (= :b (:selected-var @state-atom)))))

(defn- cart-entry
  "Returns the label of the var as it is drawn in the graph. Clicking the label
  makes the var the active var of the cart."
  [state-atom var tags tag-colors tag-associations]
  (let [state @state-atom
        color (get (:namespace-colors state)
                   (var-namespace var)
                   [1.0 1.0 1.0])
        tag-var-counts (tag/tag-var-counts tag-associations)]
    {:local-id [:cart-entry var]
     ;; The whole row can be clicked, not only the text of the label.
     :mouse-event-handler (fn [_node event]
                            (cart-label-mouse-event-handler state-atom var nil event))
     :node (dissoc (label-content state-atom
                                  var
                                  color
                                  (label-values state
                                                var
                                                (tags-of-var tags
                                                             (get tag-associations var #{}))
                                                tag-colors
                                                tag-var-counts
                                                (= var (:selected-var state)))
                                  cart-label-mouse-event-handler)
                   :local-id)}))

(deftest test-cart-entry-activates-the-var
  (let [state-atom (dependable-atom/atom {:vars [["example.a" "x"] ["example.a" "y"]]
                                          :cart [["example.a" "x"] ["example.a" "y"]]
                                          :selected-var ["example.a" "x"]
                                          :selected-index 0
                                          :namespace-colors {}
                                          :version 0})
        entry (cart-entry state-atom ["example.a" "y"] [] {} {})]
    (is (= [:cart-entry ["example.a" "y"]] (:local-id entry)))
    (is (map? (:node entry)))
    (is (contains? (:node entry) :children))
    (is (= :stop (cart-label-mouse-event-handler state-atom
                                                 ["example.a" "y"]
                                                 nil
                                                 {:type :mouse-clicked})))
    (is (= ["example.a" "y"] (:selected-var @state-atom)))
    (is (= 1 (:selected-index @state-atom)))))

(defn- cart-scroll-state-atom
  [state]
  (or (:cart-scroll-state-atom state)
      (dependable-atom/atom {:x 0 :y 0})))

(def ^:private show-only-cart-button-color [0.3 0.55 0.4])

(defn- set-show-only-cart!
  [state-atom show-only-cart?]
  (swap! state-atom
         (fn [state]
           (-> state
               (assoc :show-only-cart? show-only-cart?)
               (update :version inc)))))

(defn- toggle-show-only-cart!
  [state-atom]
  (set-show-only-cart! state-atom
                       (not (:show-only-cart? @state-atom))))

(deftest test-toggle-show-only-cart
  (let [state-atom (dependable-atom/atom {:version 0})]
    (toggle-show-only-cart! state-atom)
    (is (true? (:show-only-cart? @state-atom)))
    (toggle-show-only-cart! state-atom)
    (is (false? (:show-only-cart? @state-atom)))))

(defn- show-only-cart-button
  [state-atom font]
  (let [show-only-cart? (:show-only-cart? @state-atom)]
    (chip/node :show-only-cart
               show-only-cart-button-color
               show-only-cart?
               (chip/text (if show-only-cart?
                            "show all vars"
                            "show only cart")
                          chip/text-color
                          font)
               (fn [_node event]
                 (if (= :mouse-clicked (:type event))
                   (do
                     (toggle-show-only-cart! state-atom)
                     :stop)
                   event)))))

(deftest test-show-only-cart-button-toggles-the-filter
  (let [state-atom (dependable-atom/atom {:show-only-cart? false
                                          :version 0})
        button (show-only-cart-button state-atom (visuals/default-font))]
    (is (= :stop ((:mouse-event-handler button) button {:type :mouse-clicked})))
    (is (true? (:show-only-cart? @state-atom)))
    (is (= :stop ((:mouse-event-handler button) button {:type :mouse-clicked})))
    (is (false? (:show-only-cart? @state-atom)))))

(def ^:private copy-var-names-button-color [0.3 0.45 0.6])

(defn- cart-var-names-text
  "Returns the fully qualified names of the cart vars separated by linefeeds
  in the order they are shown in the cart."
  [cart]
  (string/join "\n"
               (map var-label
                    (sorted-cart-vars cart))))

(deftest test-cart-var-names-text
  (is (= "example.a/x\nexample.b/y"
         (cart-var-names-text [["example.b" "y"] ["example.a" "x"]])))
  (is (= "" (cart-var-names-text []))))

(defn- copy-var-names-button
  [state-atom font]
  (chip/node :copy-var-names
             copy-var-names-button-color
             false
             (chip/text "copy var names" chip/text-color font)
             (fn [_node event]
               (if (= :mouse-clicked (:type event))
                 (do
                   (clipboard/spit-plain-text-to-clipboard
                    (cart-var-names-text (:cart @state-atom)))
                   :stop)
                 event))))

(deftest test-copy-var-names-button-copies-the-cart-var-names
  (let [copied-text (atom nil)
        state-atom (dependable-atom/atom
                    {:cart [["example.b" "y"] ["example.a" "x"]]
                     :version 0})
        button (copy-var-names-button state-atom (visuals/default-font))]
    (with-redefs [clipboard/spit-plain-text-to-clipboard
                  (fn [text]
                    (reset! copied-text text))]
      (is (= :stop ((:mouse-event-handler button)
                    button
                    {:type :mouse-clicked})))
      (is (= "example.a/x\nexample.b/y" @copied-text))
      (testing "other events are passed through"
        (let [event {:type :mouse-moved}]
          (is (= event ((:mouse-event-handler button) button event))))))))

(def ^:private cart-pane-gap 10)

(defn- cart-panes
  "Returns a layout that places the cart var list and the source code next to
  each other. Both panes fill the height available to the layout, so their
  scroll panes know the height that is actually visible."
  [var-list source-code]
  {:type ::cart-panes
   :children [var-list source-code]
   :get-size (fn [_node available-width available-height]
               {:width available-width
                :height available-height})
   :available-area-for-children
   (fn [_node available-width available-height]
     (let [half-width (max 1 (quot (long available-width) 2))
           source-left (+ half-width cart-pane-gap)
           source-width (max 1 (- (long available-width) source-left))]
       [{:available-width half-width
         :available-height available-height}
        {:available-width source-width
         :available-height available-height}]))
   :make-layout
   (fn [node]
     (let [width (long (or (:width node) 0))
           height (max 0 (or (:height node) 0))
           half-width (max 1 (quot width 2))
           source-left (+ half-width cart-pane-gap)
           source-width (max 1 (- width source-left))]
       (update node :children
               (fn [[var-list source-code]]
                 [(placing/place-child var-list
                                       0
                                       0
                                       half-width
                                       height)
                  (placing/place-child source-code
                                       source-left
                                       0
                                       source-width
                                       height)]))))})

(deftest test-cart-panes-fill-the-available-height
  (with-bindings (view-compiler/state-bindings)
    (let [panes (cart-panes {:width 100 :height 20}
                            {:width 100 :height 20})
          laid-out ((:make-layout panes)
                    (assoc panes :width 600 :height 180))
          [var-list source-code] (:children laid-out)]
      (is (= [0 0 300 180]
             ((juxt :x :y :width :height) var-list)))
      (is (= [310 0 290 180]
             ((juxt :x :y :width :height) source-code))))))

(defn- cart-tab-content
  "Returns the contents of the cart tab: the vars in the cart shown like the
  labels in the graph, with the name, the namespace and the tags, and the source
  code of the active var at the right side of the var list. The vars are sorted
  by namespace and then by var name. Clicking a var makes it the active var. The
  show only cart button filters the graph to the vars in the cart."
  [state-atom font]
  (let [state @state-atom
        tags (:tags state)
        tag-colors (tag/tag-colors tags)
        tag-associations (:tag-associations state)]
    (layouts/fill
     :down
     (layouts/flow (show-only-cart-button state-atom font)
                   (copy-var-names-button state-atom font))
     (cart-panes
      (fill-available-area
       (source-scroll-view
        (cart-scroll-state-atom state)
        (layouts/vertically-2
         {}
         (map (fn [var]
                [cart-entry state-atom var tags tag-colors tag-associations])
              (sorted-cart-vars (:cart state))))))
      [source-code-content state-atom font]))))

(deftest test-cart-scroll-views-reach-the-bottom-when-the-panel-is-narrow
  (doseq [[canvas-width panel-height] [[900 450]
                                       [1000 350]]]
    (testing (str "canvas width " canvas-width " and panel height "
                  panel-height)
      (let [cart-vars (mapv (fn [index]
                              [(str "example.ns" (mod index 5))
                               (str "var-" index)])
                            (range 20))
            selected-var (first cart-vars)
            source (apply str (interpose "\n"
                                         (map (fn [line-number]
                                                (str "source line " line-number))
                                              (range 100))))
            state-atom (dependable-atom/atom
                        {:vars cart-vars
                         :cart cart-vars
                         :selected-var selected-var
                         :selected-index 0
                         :tags []
                         :tag-associations {}
                         :namespace-colors {}
                         :canvas-width canvas-width
                         :canvas-height 700
                         :active-tab :cart
                         :filter-panel-hidden? false
                         :filter-panel-height panel-height
                         :chip-selections {}
                         :source-scroll-state-atom
                         (dependable-atom/atom {:x 0 :y 0})
                         :cart-scroll-state-atom
                         (dependable-atom/atom {:x 0 :y 0})
                         :version 0})
            layout-panel (fn []
                           (with-bindings
                             (application/create-event-handling-state)
                             (layout/layout-scene-graph
                              (view-compiler/compile-view-calls
                               (tabbed-panel state-atom))
                              canvas-width
                              700)))]
        (with-redefs [source-by-var {selected-var source}]
          (let [laid-out (layout-panel)
                clips (->> (scene-graph/flatten laid-out)
                           (filter #(= :clip (:type %)))
                           (sort-by :x)
                           vec)]
            (is (= 2 (count clips)))
            (is (every? (fn [clip]
                          (and (pos? (:height clip))
                               (<= (+ (:y clip) (:height clip)) 700)))
                        clips))
            (doseq [[clip scroll-state-atom]
                    [[(first clips) (:cart-scroll-state-atom @state-atom)]
                     [(second clips) (:source-scroll-state-atom @state-atom)]]]
              (is (= :stop
                     ((:mouse-event-handler clip)
                      clip
                      {:type :mouse-wheel-rotated
                       :handling-phase :going-down
                       :precise-wheel-rotation 10000}))))
            (let [relaid-out (layout-panel)
                  relaid-nodes (scene-graph/flatten relaid-out)
                  relaid-clips (->> relaid-nodes
                                    (filter #(= :clip (:type %)))
                                    (sort-by :x)
                                    vec)
                  entry-bottoms (->> relaid-nodes
                                     (filter #(and (vector? (:local-id %))
                                                   (= :cart-entry
                                                      (first (:local-id %)))))
                                     (map #(+ (:y %) (:height %))))
                  source-line-bottoms (->> relaid-nodes
                                           (filter #(and (= :flow-gl.gui.visuals/text-area
                                                            (:type %))
                                                         (string/starts-with?
                                                          (str (:string %))
                                                          "source line")))
                                           (map #(+ (:y %) (:height %))))
                  left-clip-bottom (+ (:y (first relaid-clips))
                                      (:height (first relaid-clips)))
                  right-clip-bottom (+ (:y (second relaid-clips))
                                       (:height (second relaid-clips)))]
              (is (< (Math/abs (- (apply max entry-bottoms)
                                  left-clip-bottom))
                     0.01))
              (is (< (Math/abs (- (apply max source-line-bottoms)
                                  right-clip-bottom))
                     0.01)))))))))

(deftest test-neighbours-tab-shows-the-referring-selected-and-referred-vars
  (with-bindings (application/create-event-handling-state)
    (let [selected ["example.a" "selected"]
          referring ["example.b" "caller"]
          referred ["example.c" "callee"]
          state-atom (dependable-atom/atom
                      {:canvas-height 700
                       :canvas-width 1000
                       :tags []
                       :tag-associations {}
                       :vars [selected referring referred]
                       :namespace-colors {"example.a" [1.0 0.0 0.0]
                                          "example.b" [0.0 1.0 0.0]
                                          "example.c" [0.0 0.0 1.0]}
                       :var-metadata {}
                       :active-tab :neighbours
                       :selected-var selected
                       :selected-index 0
                       :cart []
                       :dependents-by-var {selected [referring]}
                       :dependencies-by-var {selected [referred]}
                       :show-var-tags? false
                       :filter-panel-hidden? false
                       :version 0})
          laid-out (layout/layout-scene-graph
                    (view-compiler/compile-view-calls
                     (tabbed-panel state-atom))
                    1000
                    700)
          nodes-by-local-id (into {}
                                  (keep (fn [node]
                                          (when-let [local-id (:local-id node)]
                                            [local-id node])))
                                  (scene-graph/flatten laid-out))
          referring-node (get nodes-by-local-id referring)
          selected-node (get nodes-by-local-id selected)
          referred-node (get nodes-by-local-id referred)]
      (is (some? (get nodes-by-local-id [:tab :neighbours])))
      (is (some? referring-node))
      (is (some? selected-node))
      (is (some? referred-node))
      (is (< (:x referring-node) (:x selected-node)))
      (is (< (:x selected-node) (:x referred-node))))))

(deftest test-cart-tab-lists-the-cart-vars
  (let [cart-vars [["example.b" "b"] ["example.a" "z"] ["example.a" "a"]]
        content (cart-tab-content
                 (dependable-atom/atom {:vars cart-vars
                                        :cart cart-vars
                                        :selected-var (second cart-vars)
                                        :selected-index 1
                                        :tags [{:id 1 :label "one"}]
                                        :tag-associations {["example.a" "z"] #{1}}
                                        :namespace-colors {"example.a" [1.0 0.0 0.0]
                                                           "example.b" [0.0 1.0 0.0]}
                                        :canvas-width 1000
                                        :canvas-height 500
                                        :cart-scroll-state-atom (dependable-atom/atom {:x 0 :y 0})
                                        :version 0})
                 (small-spring-graph-font))
        cart-entry-vars (->> (tree-seq coll? seq content)
                             (filter #(and (vector? %)
                                           (identical? cart-entry (first %))))
                             (mapv #(nth % 2)))]
    (is (= [["example.a" "a"] ["example.a" "z"] ["example.b" "b"]]
           cart-entry-vars))))

(deftest test-cart-entries-show-the-full-var-label
  (with-bindings (application/create-event-handling-state)
    (let [var ["a.very.long.namespace.name" "a-very-long-var-name-that-does-not-fit"]
          state-atom (dependable-atom/atom
                      {:vars [var]
                       :cart [var]
                       :selected-var var
                       :selected-index 0
                       :tags [{:id 1 :label "a tag with a long label"}]
                       :tag-associations {var #{1}}
                       :namespace-colors {}
                       :canvas-width 1000
                       :canvas-height 700
                       :cart-scroll-state-atom (dependable-atom/atom {:x 0 :y 0})
                       :version 0})
          content (cart-tab-content state-atom (small-spring-graph-font))
          laid-out (layout/layout-scene-graph
                    (view-compiler/compile-view-calls content)
                    1000 700)
          text-nodes (filter #(= :flow-gl.gui.visuals/text-area (:type %))
                             (tree-seq map? :children laid-out))]
      (testing "the full var name and namespace are shown"
        (is (some #(= (second var) (:string %)) text-nodes))
        (is (some #(= (first var) (:string %)) text-nodes)))
      (testing "the tag and its direct var count are shown"
        (is (some #(= "a tag with a long label 1" (:string %)) text-nodes))))))

(deftest test-visualization-tab-lays-out-the-slider
  (with-bindings (application/create-event-handling-state)
    (let [panel (tabbed-panel
                 (dependable-atom/atom
                  {:canvas-height 700
                   :canvas-width 1000
                   :tags []
                   :tag-associations {}
                   :vars [["example.a" "x"]]
                   :namespace-colors {}
                   :active-tab :visualization
                   :filter-panel-hidden? false
                   :group-spacing 1.0
                   :version 0}))
          laid-out (layout/layout-scene-graph
                    (view-compiler/compile-view-calls panel)
                    1000 700)
          slider (first (filter #(= :group-spacing-slider (:local-id %))
                                (scene-graph/flatten laid-out)))
          label (first (filter #(= "group spacing 1.00" (:string %))
                               (tree-seq map? :children laid-out)))]
      (is (some? slider))
      (is (= group-spacing-slider-width (:width slider)))
      (is (some? label))
      (testing "the slider is to the right of its label"
        (is (> (:x slider) (:x label)))))))

(deftest test-tabbed-panel-places-the-tabs-left-and-the-buttons-right
  (with-bindings (application/create-event-handling-state)
    (let [panel (tabbed-panel
                 (dependable-atom/atom
                  {:canvas-height 700
                   :canvas-width 1000
                   :tags [{:id 0 :label "first"}]
                   :tag-associations {}
                   :vars [["example.a" "x"]]
                   :namespace-colors {}
                   :active-tab :group-layout
                   :filter-panel-hidden? false
                   :version 0}))
          laid-out (layout/layout-scene-graph
                    (view-compiler/compile-view-calls panel)
                    1000 700)
          nodes-by-local-id (into {}
                                  (keep (fn [node]
                                          (when (:local-id node)
                                            [(:local-id node) node])))
                                  (scene-graph/flatten laid-out))
          x-of (fn [local-id]
                 (:x (get nodes-by-local-id local-id)))]
      (testing "both tabs are visible and in order"
        (is (some? (x-of [:tab :group-layout])))
        (is (some? (x-of [:tab :filters])))
        (is (< (x-of [:tab :group-layout])
               (x-of [:tab :filters]))))
      (testing "the close button is on the right edge"
        (is (> (x-of :close-filter-panel) 700)))
      (testing "the clear button is below the tab headers"
        (is (> (:y (get nodes-by-local-id [:clear-tab :group-layout]))
               (:y (get nodes-by-local-id [:tab :group-layout]))))))))
(deftest test-tabbed-panel-places-the-search-box-right-of-the-tabs
  (with-bindings (application/create-event-handling-state)
    (let [panel (tabbed-panel
                 (dependable-atom/atom
                  {:canvas-height 700
                   :canvas-width 1000
                   :tags []
                   :tag-associations {}
                   :vars [["example.a" "x"]]
                   :namespace-colors {}
                   :active-tab :group-layout
                   :filter-panel-hidden? false
                   :version 0}))
          laid-out (layout/layout-scene-graph
                    (view-compiler/compile-view-calls panel)
                    1000 700)
          nodes-by-local-id (into {}
                                  (keep (fn [node]
                                          (when (:local-id node)
                                            [(:local-id node) node])))
                                  (scene-graph/flatten laid-out))
          right-edge (fn [local-id]
                       (let [node (get nodes-by-local-id local-id)]
                         (+ (:x node) (:width node))))]
      (testing "the search box is to the right of the tabs"
        (is (> (:x (get nodes-by-local-id :var-search))
               (right-edge [:tab :cart]))))
      (testing "the close button is to the right of the search box"
        (is (<= (right-edge :var-search)
                (:x (get nodes-by-local-id :close-filter-panel)))))
      (testing "the clear button is below the tab headers"
        (is (> (:y (get nodes-by-local-id [:clear-tab :group-layout]))
               (:y (get nodes-by-local-id [:tab :group-layout]))))))))

(defn- spring-scene-wheel-event-handler
  "Scrolls the graph with the wheel. The handler is on the root of the scene,
  so it also receives the wheel events that happen over the bottom panel. An
  event that a scrollable panel already handled is left alone."
  [state-atom _node event]
  (if (and (= :mouse-wheel-rotated (:type event))
           (not= :going-down (:handling-phase event))
           (not (:handled? event))
           (not (:meta event))
           (some? (:scroll-state-atom @state-atom)))
    (let [amount (* 10 (or (:precise-wheel-rotation event) 0))
          scroll-state-atom (:scroll-state-atom @state-atom)
          scroll (if (:horizontal? event)
                   (update @scroll-state-atom :x - amount)
                   (update @scroll-state-atom :y - amount))]
      (reset! scroll-state-atom scroll)
      (assoc event :handled? true))
    event))

(deftest test-spring-scene-wheel-event-handler
  (let [scroll-state-atom (dependable-atom/atom {:x 0 :y 0})
        state-atom (dependable-atom/atom {:scroll-state-atom scroll-state-atom})
        handler (partial spring-scene-wheel-event-handler state-atom nil)]
    (testing "scrolls vertically"
      (is (true? (:handled? (handler {:type :mouse-wheel-rotated
                                      :handling-phase :coming-up
                                      :precise-wheel-rotation 2.0}))))
      (is (= {:x 0 :y -20.0} @scroll-state-atom)))
    (testing "scrolls horizontally with shift"
      (handler {:type :mouse-wheel-rotated
                :handling-phase :coming-up
                :precise-wheel-rotation 1.0
                :horizontal? true})
      (is (= {:x -10.0 :y -20.0} @scroll-state-atom)))
    (testing "does not scroll twice when a child handled the wheel"
      (is (= {:type :mouse-wheel-rotated
              :handling-phase :coming-up
              :precise-wheel-rotation 1.0
              :handled? true}
             (handler {:type :mouse-wheel-rotated
                       :handling-phase :coming-up
                       :precise-wheel-rotation 1.0
                       :handled? true})))
      (is (= {:x -10.0 :y -20.0} @scroll-state-atom)))
    (testing "does not scroll during the descent"
      (handler {:type :mouse-wheel-rotated
                :handling-phase :going-down
                :precise-wheel-rotation 1.0})
      (is (= {:x -10.0 :y -20.0} @scroll-state-atom)))))

(defn- spring-scene
  [state-atom]
  (let [state @state-atom
        graph-scene {:type :spring-view
                     :children [[ui/scroll-pane (graph-content state-atom)
                                 (:scroll-state-atom state)]]
                     :keyboard-event-handler [spring-view-keyboard-event-handler state-atom]
                     :can-gain-focus? true
                     :mouse-event-handler [spring-view-mouse-event-handler state-atom]}]
    ;; The graph always uses the whole window and the tabbed panel is drawn on
    ;; top of its lower half. The graph stays the first child so that the
    ;; compilation paths of the graph stay the same when the panel appears or
    ;; disappears. Otherwise every node in the graph would be compiled again
    ;; and the rendered label images could not be reused.
    (assoc (layouts/superimpose graph-scene
                                (when (or (seq (:tags state))
                                          (seq (:vars state)))
                                  [tabbed-panel state-atom]))
           :mouse-event-handler [spring-scene-wheel-event-handler state-atom])))

(deftest test-spring-scene-keeps-the-graph-as-the-first-child
  (let [state-atom (dependable-atom/atom
                    {:settled? false
                     :positions-array (float-array 0)
                     :node-count 0
                     :scale 1.0
                     :canvas-width 1000
                     :canvas-height 500
                     :selected-index nil
                     :vars []
                     :edges []
                     :selected-var nil
                     :tags []
                     :tag-associations {}
                     :namespace-colors {}
                     :active-tab :group-layout
                     :source-scroll-state-atom (dependable-atom/atom {:x 0 :y 0})
                     :scroll-state-atom (dependable-atom/atom {:x 0 :y 0})
                     :version 0})]
    (testing "without tags or vars the graph is the only child"
      (let [scene (spring-scene state-atom)]
        (is (= 1 (count (:children scene))))
        (is (= :spring-view (:type (first (:children scene)))))))
    (testing "the tabs are shown at the bottom when there are tags"
      (swap! state-atom assoc :tags [{:id 0 :label "first"}])
      (let [scene (spring-scene state-atom)]
        (is (= 2 (count (:children scene))))
        (is (= :spring-view (:type (first (:children scene)))))
        (is (= tabbed-panel (first (second (:children scene)))))))
    (testing "the tabs are shown when there are vars"
      (swap! state-atom assoc
             :tags []
             :vars [["example.a" "x"]]
             :namespace-colors {"example.a" [1.0 0.0 0.0]})
      (let [scene (spring-scene state-atom)]
        (is (= 2 (count (:children scene))))
        (is (= :spring-view (:type (first (:children scene)))))
        (is (= tabbed-panel (first (second (:children scene)))))))
    (testing "with a selected var the graph is still the first child"
      (swap! state-atom assoc :selected-var ["example" "a"])
      (let [scene (spring-scene state-atom)]
        (is (= 2 (count (:children scene))))
        (is (= :spring-view (:type (first (:children scene)))))
        (is (= tabbed-panel (first (second (:children scene)))))))
    (testing "the cart does not add a panel of its own"
      (swap! state-atom assoc :cart [["example.a" "x"]])
      (let [scene (spring-scene state-atom)]
        (is (= 2 (count (:children scene))))
        (is (= :spring-view (:type (first (:children scene)))))
        (is (= tabbed-panel (first (second (:children scene)))))))))

(deftest test-var-tabs-do-not-get-an-unbounded-height
  (with-bindings (application/create-event-handling-state)
    (doseq [active-tab [:tags :cart]]
      (let [state-atom (dependable-atom/atom
                        {:settled? true
                         :positions-array (float-array [0.0 0.0 10.0 0.0])
                         :node-count 2
                         :canvas-width 1000
                         :canvas-height 700
                         :scale 1.0
                         :version 0
                         :vars [["example.a" "x"] ["example.a" "y"]]
                         :edges [[0 1]]
                         :tags [{:id 1 :label "one"}]
                         :tag-associations {["example.a" "x"] #{1}}
                         :namespace-colors {"example.a" [1.0 0.0 0.0]}
                         :active-tab active-tab
                         :chip-selections {}
                         :cart [["example.a" "x"]]
                         :selected-var ["example.a" "x"]
                         :selected-index 0
                         :filter-panel-hidden? false
                         :scroll-state-atom (dependable-atom/atom {:x 0 :y 0})
                         :source-scroll-state-atom (dependable-atom/atom {:x 0 :y 0})
                         :cart-scroll-state-atom (dependable-atom/atom {:x 0 :y 0})})
            scene (spring-scene state-atom)
            laid-out (layout/layout-scene-graph
                      (view-compiler/compile-view-calls scene)
                      1000 700)
            nodes (filter map? (tree-seq map? :children laid-out))]
        (is (every? (fn [node]
                      (and (< (or (:width node) 0) 100000)
                           (< (or (:height node) 0) 100000)))
                    nodes))))))

(defn- spring-view-var-definitions
  "Returns the var definitions that the spring view gets as an argument, or the
  definitions of the analysis that was loaded with analyze!."
  [var-definitions]
  (or var-definitions
      (when (bound? #'analysis)
        (:var-definitions (var-get #'analysis)))
      []))

(defn spring-view [dependency-graph & [{:keys [var-definitions]}]]
  (let [var-definitions (spring-view-var-definitions var-definitions)]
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
          scroll-state-atom (dependable-atom/atom
                             (assoc (centered-scroll initial-viewport-width initial-canvas-height
                                                     (:width initial-content) (:height initial-content))
                                    :scale 1.0))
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
                              :meta-down? false
                              :selected-index nil
                              :selected-var nil
                              :cart []
                              :var-search {:text ""
                                           :selected-index 0}
                              :show-only-cart? false
                              :drag-start nil
                              :drag-current nil
                              :dragging? false
                              :active-tab :group-layout
                              :chip-selections {:group-layout {}
                                                :filters {}}
                              :group-layout-signature nil
                              :simulation-token (Object.)
                              :filter-panel-hidden? false
                              :scroll-state-atom scroll-state-atom
                              :source-scroll-state-atom (dependable-atom/atom {:x 0 :y 0})
                              :cart-scroll-state-atom (dependable-atom/atom {:x 0 :y 0})
                              :chip-scroll-state-atoms
                              {:group-layout (dependable-atom/atom {:x 0 :y 0})
                               :filters (dependable-atom/atom {:x 0 :y 0})
                               :tags (dependable-atom/atom {:x 0 :y 0})}
                              :neighbours-scroll-state-atoms
                              {:referring (dependable-atom/atom {:x 0 :y 0})
                               :referred (dependable-atom/atom {:x 0 :y 0})}
                              :filter-panel-height-dragging? false
                              :last-window-width initial-viewport-width
                              :last-window-height initial-viewport-height
                              :canvas-width initial-viewport-width
                              :canvas-height initial-canvas-height
                              :simulation-running? false
                              :simulation-error nil
                              :layout layout
                              :node-distance graph-node-distance
                              :position-lock (Object.)
                              :show-var-labels? false
                              :show-var-namespaces? true
                              :show-var-counts? true
                              :show-var-tags? true
                              :group-spacing 1.0
                              :applied-group-spacing 1.0
                              :group-spacing-dragging? false
                              :var-metadata (var-metadata/metadata-by-var var-definitions)
                              :namespace-var-counts (var-metadata/namespace-var-counts vars)
                              :dependencies-by-var (dependencies-by-var-for-edges edges vars)
                              :dependents-by-var (dependents-by-var-for-edges edges vars)}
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
        (fn [_dependency-graph & _options]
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
            (let [state @state-atom
                  signature (current-group-layout-signature state)
                  group-spacing (or (:group-spacing state) 1.0)]
              ;; Generate the layout whenever the groups selected on the group
              ;; layout tab change. Without a group selection the signature is
              ;; [:monolithic] and this generates the regular monolithic layout.
              (cond
                (not= signature (:group-layout-signature state))
                (apply-group-layout! state-atom signature)

                ;; Tune the group spacing live with a simulation that starts
                ;; from the currently displayed layout.
                (not= group-spacing (:applied-group-spacing state))
                (apply-group-layout! state-atom signature true)))
            (spring-scene state-atom)))
        {::state-atom state-atom}))))

(deftest test-spring-view-returned-view-accepts-the-options
  (with-redefs [state/load-state! (fn [])]
    (let [view-function (spring-view [] {:var-definitions []})]
      (is (fn? view-function))
      (is (some? (view-function [] {}))))))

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
  (reset! state/file-name "temp/mappa-state.edn")
  (analyze! "../mappa/src")

  ;; (reset! state/file-name "temp/clojure-scope-state.edn")
  ;; (analyze! "src")
  [spring-view (:dependency-graph analysis #_core-analysis)])

#_(application/def-start tagging-view-demo)
(application/def-start spring-view-demo)
#_(application/def-start animation-demo)

#_(when (deref mappa/event-channel-atom)
    (clojure.core.async/>!! @mappa/event-channel-atom
                            {:type :reset}))
