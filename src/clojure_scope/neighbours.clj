(ns clojure-scope.neighbours
  "The neighbours tab visualization. It shows the selected var in the middle,
  the vars that refer to it on the left and the vars it refers to on the right."
  (:require
   [clojure.test :refer [deftest is testing]]
   [flow-gl.gui.visuals :as visuals]
   [fungl.dependable-atom :as dependable-atom]
   [fungl.layout.placing :as placing]
   [fungl.layouts :as layouts]))

(defn- var-sort-key
  [var]
  (if (vector? var)
    [(str (first var)) (str (second var))]
    [(pr-str var)]))

(defn- sorted-vars
  [vars]
  (vec (sort-by var-sort-key (distinct vars))))

(defn- related-vars
  [state map-key dependency-graph-map-key dependency-graph-var-key selected-var]
  (if (contains? state map-key)
    (get (get state map-key) selected-var [])
    (->> (:dependency-graph state)
         (filter (fn [dependency]
                   (= selected-var (get dependency dependency-graph-var-key))))
         (map dependency-graph-map-key))))

(defn referring-vars
  "Returns the vars that refer directly to the selected var."
  [state selected-var]
  (sorted-vars
   (related-vars state :dependents-by-var :dependent :dependency selected-var)))

(deftest test-referring-vars
  (let [selected ["example.a" "x"]]
    (is (= [["example.a" "z"] ["example.b" "y"]]
           (referring-vars
            {:dependents-by-var {selected [["example.b" "y"]
                                           ["example.a" "z"]
                                           ["example.b" "y"]]}}
            selected)))
    (is (= []
           (referring-vars {:dependents-by-var {}} selected)))
    (testing "falls back to the dependency graph"
      (is (= [["example.b" "y"]]
             (referring-vars
              {:dependency-graph
               [{:dependent ["example.b" "y"]
                 :dependency selected}
                {:dependent selected
                 :dependency ["example.c" "w"]}]}
              selected))))))

(defn referred-vars
  "Returns the vars that the selected var refers directly to."
  [state selected-var]
  (sorted-vars
   (related-vars state :dependencies-by-var :dependency :dependent selected-var)))

(deftest test-referred-vars
  (let [selected ["example.a" "x"]]
    (is (= [["example.a" "z"] ["example.b" "y"]]
           (referred-vars
            {:dependencies-by-var {selected [["example.b" "y"]
                                             ["example.a" "z"]]}}
            selected)))
    (is (= []
           (referred-vars {:dependencies-by-var {}} selected)))
    (testing "falls back to the dependency graph"
      (is (= [["example.c" "w"]]
             (referred-vars
              {:dependency-graph
               [{:dependent ["example.b" "y"]
                 :dependency selected}
                {:dependent selected
                 :dependency ["example.c" "w"]}]}
              selected))))))

(defn- clamp-scroll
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

(defn- content-node
  [node]
  (some-> node :children first :children first))

(defn- scroll-view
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
               (let [content (content-node node)
                     viewport-width (double (or (:width node) 0))
                     viewport-height (double (or (:height node) 0))
                     content-width (double (or (:width content) viewport-width))
                     content-height (double (or (:height content) viewport-height))
                     amount (* 10 (or (:precise-wheel-rotation event) 0))
                     scroll (if (:horizontal? event)
                              (update @scroll-state-atom :x - amount)
                              (update @scroll-state-atom :y - amount))]
                 (reset! scroll-state-atom
                         (clamp-scroll scroll
                                       viewport-width
                                       viewport-height
                                       content-width
                                       content-height)))
               :stop)
             event))))

(def ^:private arrow-width 40)

(defn- column-widths
  [available-width]
  (let [remaining (max 3 (- (long (or available-width 0))
                            (* 2 arrow-width)))
        column-width (max 1 (quot remaining 3))]
    [column-width
     column-width
     (max 1 (- remaining (* 2 column-width)))]))

(deftest test-column-widths
  (let [[left middle right] (column-widths 1000)]
    (is (pos? left))
    (is (pos? middle))
    (is (pos? right))
    (is (= 1000 (+ left middle right (* 2 arrow-width))))))

(defn- neighbours-layout
  [referring-node left-arrow selected-node right-arrow referred-node]
  {:type ::neighbours-layout
   :children [referring-node left-arrow selected-node right-arrow referred-node]
   :get-size (fn [_node available-width available-height]
               {:width available-width
                :height available-height})
   :available-area-for-children
   (fn [_node available-width available-height]
     (let [[left-width middle-width right-width] (column-widths available-width)]
       [{:available-width left-width
         :available-height available-height}
        {:available-width arrow-width
         :available-height available-height}
        {:available-width middle-width
         :available-height available-height}
        {:available-width arrow-width
         :available-height available-height}
        {:available-width right-width
         :available-height available-height}]))
   :make-layout
   (fn [node]
     (let [width (long (or (:width node) 0))
           height (or (:height node) 0)
           [left-width middle-width right-width] (column-widths width)
           left-arrow-x left-width
           middle-x (+ left-width arrow-width)
           right-arrow-x (+ middle-x middle-width)
           right-x (+ right-arrow-x arrow-width)
           [referring-node left-arrow selected-node right-arrow referred-node]
           (:children node)
           centered-y (fn [child]
                        (max 0.0
                             (/ (- (double height)
                                   (double (or (:height child) 0)))
                                2.0)))]
       (assoc node
              :children
              [(placing/place-child referring-node
                                    0
                                    0
                                    left-width
                                    height)
               (placing/place-child left-arrow
                                    left-arrow-x
                                    (centered-y left-arrow)
                                    arrow-width
                                    (or (:height left-arrow) 0))
               (placing/place-child selected-node
                                    middle-x
                                    0
                                    middle-width
                                    height)
               (placing/place-child right-arrow
                                    right-arrow-x
                                    (centered-y right-arrow)
                                    arrow-width
                                    (or (:height right-arrow) 0))
               (placing/place-child referred-node
                                    right-x
                                    0
                                    right-width
                                    height)])))})

(defn- scroll-state-atom
  [state key]
  (or (get-in state [:neighbours-scroll-state-atoms key])
      (dependable-atom/atom {:x 0 :y 0})))

(defn- fill-area
  "Fills the available area and places the child at the origin so that a clip
  node is rendered at the right position."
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

(defn- label-column
  [state-atom render-label vars scroll-state-atom]
  (fill-area
   (scroll-view
    scroll-state-atom
    (layouts/vertically-2 {:margin 10}
                          (map (fn [var]
                                 (render-label state-atom var))
                               vars)))))

(defn- selected-column
  [state-atom render-label selected-var]
  (fill-area
   (visuals/clip
    (layouts/with-margins 10 10 10 10
      (render-label state-atom selected-var)))))

(defn- arrow
  [font]
  (visuals/static-text "->"
                       [1.0 1.0 1.0]
                       font
                       Double/POSITIVE_INFINITY
                       Double/POSITIVE_INFINITY))

(defn neighbours-tab-content
  "Returns the neighbours tab content for the selected var. render-label is
  called with the state atom and a var and returns the same var label
  component that is used in the graph."
  [state-atom render-label font]
  (let [state @state-atom
        selected-var (:selected-var state)]
    (if selected-var
      (let [referring (referring-vars state selected-var)
            referred (referred-vars state selected-var)]
        (neighbours-layout
         (label-column state-atom render-label referring
                       (scroll-state-atom state :referring))
         (arrow font)
         (selected-column state-atom render-label selected-var)
         (arrow font)
         (label-column state-atom render-label referred
                       (scroll-state-atom state :referred))))
      (layouts/with-margins 10 10 10 10
        (visuals/static-text "select a var to see its neighbours"
                             [1.0 1.0 1.0]
                             font
                             Double/POSITIVE_INFINITY
                             Double/POSITIVE_INFINITY)))))

(deftest test-neighbours-tab-content-places-neighbours-around-the-selected-var
  (let [selected ["example.a" "selected"]
        referring ["example.b" "caller"]
        referred ["example.c" "callee"]
        state-atom (dependable-atom/atom
                    {:selected-var selected
                     :dependents-by-var {selected [referring]}
                     :dependencies-by-var {selected [referred]}})
        content (neighbours-tab-content
                 state-atom
                 (fn [_state-atom var]
                   {:local-id var
                    :get-size (fn [_node _available-width _available-height]
                                {:width 100 :height 40})})
                 (visuals/default-font))
        nodes (filter (fn [node]
                        (contains? #{selected referring referred}
                                   (:local-id node)))
                      (tree-seq coll? seq content))]
    (is (= #{referring selected referred}
           (set (map :local-id nodes))))))
