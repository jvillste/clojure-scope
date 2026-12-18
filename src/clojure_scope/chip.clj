(ns clojure-scope.chip
  "A colored, rounded chip with a label. Chips are used for showing and
  selecting tags and namespaces."
  (:require
   [clojure.test :refer [deftest is testing]]
   [flow-gl.graphics.font :as font]
   [flow-gl.graphics.text :as text]
   [flow-gl.gui.visuals :as visuals]
   [fungl.dependable-atom :as dependable-atom]
   [fungl.layout :as layout]
   [fungl.layouts :as layouts]))

(def ^:private unselected-color-factor 0.60)

(def ^:private border-color [1.0 1.0 1.0 1.0])
(def ^:private border-line-width 2)
(def ^:private margin 10)

(def outer-margin
  "The free space around a chip."
  5)

(def text-color
  "The color of the text of a chip."
  [1.0 1.0 1.0])

(def corner-arc-radius
  "The radius of the rounded corners of a chip."
  30)

(defn text
  "Returns a chip text that does not wrap."
  [string color font]
  (visuals/static-text string
                       color
                       font
                       Double/POSITIVE_INFINITY
                       Double/POSITIVE_INFINITY))

(defn- lazy-text-area-get-size [font node _available-width _available-height]
  (let [string (:string node)]
    {:width (if (and string (not= string ""))
              (font/width font string)
              0)
     :height (font/height font)}))

(defn- draw-lazy-text [graphics string color font]
  (when (and string (not= string ""))
    (text/draw-rows graphics
                    (text/rows-for-text color font string Double/POSITIVE_INFINITY))))

(defn lazy-static-text
  "Creates a text area whose size is measured from the font metrics. The
  text rows are laid out only when the text is drawn, so building the node
  does not measure the text. Use this for text that is rendered in a
  background thread."
  [string color font]
  (assert (string? string)
          "Lazy static text must be given a string")
  {:type :flow-gl.gui.visuals/text-area
   :color color
   :font font
   :string string
   :get-size [lazy-text-area-get-size font]
   :draw-function draw-lazy-text
   :image-function-parameter-keys [:string :color :font]})

(deftest test-lazy-static-text
  (let [font (font/built-in-font {:name :monospaced :size 20})
        node (lazy-static-text "hello" text-color font)
        static-size (layout/measure (visuals/static-text "hello"
                                                         text-color
                                                         font
                                                         Double/POSITIVE_INFINITY
                                                         Double/POSITIVE_INFINITY)
                                    100 100)
        lazy-size (layout/measure node 100 100)]
    (is (nil? (:rows node)))
    (is (= (font/width font "hello") (:width lazy-size)))
    (is (== (:width static-size) (:width lazy-size)))
    (is (<= (:height static-size) (:height lazy-size)))))

(defn background-color
  "Returns the background color of a chip. The color of an unselected chip is
  dimmed."
  [color selected?]
  (if selected?
    color
    (mapv (fn [color-value]
            (* unselected-color-factor (double color-value)))
          color)))

(deftest test-background-color
  (let [color [0.2 0.4 0.6]
        selected-color (background-color color true)
        unselected-color (background-color color false)]
    (is (= color selected-color))
    (is (every? (fn [[selected-value unselected-value]]
                  (< unselected-value selected-value))
                (map vector selected-color unselected-color)))))

(def ^:private disabled-color [0.35 0.35 0.35])
(def ^:private pressed-background-color [0.0 0.0 0.0 1.0])

(def ^:private pressed-local-id-atom
  (dependable-atom/atom nil))

(defn- wrap-button-mouse-event-handler
  [local-id mouse-event-handler]
  (fn [node event]
    (let [event-type (:type event)
          handling-phase (:handling-phase event)]
      (when (not= :going-down handling-phase)
        (cond
          (= :mouse-pressed event-type)
          (reset! pressed-local-id-atom local-id)

          (and (= local-id @pressed-local-id-atom)
               (contains? #{:mouse-released :mouse-clicked :mouse-left} event-type))
          (reset! pressed-local-id-atom nil))))
    (mouse-event-handler node event)))

(defn node
  "Returns a chip with the given local id, color and child. A selected chip is
  drawn with a border and a disabled chip is drawn with a gray background. The
  background is black while the mouse button is pressed on the chip."
  ([local-id color selected? child mouse-event-handler]
   (node local-id color selected? false child mouse-event-handler))
  ([local-id color selected? disabled? child mouse-event-handler]
   (let [pressed? (= local-id @pressed-local-id-atom)]
     (assoc (layouts/with-margin outer-margin
              (layouts/box margin
                           (visuals/rectangle-2 :fill-color (if pressed?
                                                              pressed-background-color
                                                              (if disabled?
                                                                disabled-color
                                                                (background-color color selected?)))
                                                :draw-color (when selected? border-color)
                                                :line-width (if selected? border-line-width 0)
                                                :corner-arc-radius corner-arc-radius)
                           child))
            :local-id local-id
            :mouse-event-handler (wrap-button-mouse-event-handler local-id mouse-event-handler)))))

(deftest test-disabled-node-has-gray-background
  (let [fill-color (fn [node]
                     (-> node :children first :children first :fill-color))
        chip (node [:tag 0]
                   [0.5 0.0 0.0]
                   false
                   true
                   (text "tag" text-color (visuals/default-font))
                   (fn [_node _event]))]
    (is (= disabled-color (fill-color chip)))))

(deftest test-node-draw-color-has-alpha
  (let [draw-color (fn [selected?]
                     (-> (node [:tag 0]
                               [0.5 0.5 0.5]
                               selected?
                               (text "tag" text-color (visuals/default-font))
                               (fn [_node _event]))
                         :children
                         first
                         :children
                         first
                         :draw-color))]
    (is (= border-color (draw-color true)))
    (is (nil? (draw-color false)))))

(deftest test-node-has-outer-margin
  (is (= {:left-margin outer-margin
          :right-margin outer-margin
          :top-margin outer-margin
          :bottom-margin outer-margin}
         (select-keys (node [:tag 0]
                            [0.5 0.5 0.5]
                            false
                            (text "tag" text-color (visuals/default-font))
                            (fn [_node _event]))
                      [:left-margin :right-margin :top-margin :bottom-margin]))))

(deftest test-node-background-is-black-while-mouse-button-is-down
  (let [local-id [:pressed-button]
        events (atom [])
        button-node (fn []
                      (node local-id
                            [0.5 0.5 0.5]
                            false
                            (text "button" text-color (visuals/default-font))
                            (fn [_node event]
                              (swap! events conj (:type event))
                              event)))
        fill-color (fn [node]
                     (-> node :children first :children first :fill-color))]
    (try
      (reset! pressed-local-id-atom nil)
      (is (not= pressed-background-color (fill-color (button-node))))
      (let [node (button-node)]
        ((:mouse-event-handler node) node {:type :mouse-pressed
                                           :handling-phase :on-target})
        (is (= pressed-background-color (fill-color (button-node))))
        ((:mouse-event-handler node) node {:type :mouse-released
                                           :handling-phase :on-target})
        (is (not= pressed-background-color (fill-color (button-node)))))
      (testing "releasing outside the chip clears the pressed color"
        (let [node (button-node)]
          ((:mouse-event-handler node) node {:type :mouse-pressed
                                             :handling-phase :on-target})
          (is (= pressed-background-color (fill-color (button-node))))
          ((:mouse-event-handler node) node {:type :mouse-left
                                             :handling-phase :on-target})
          (is (not= pressed-background-color (fill-color (button-node))))))
      (testing "the original event handler still receives the events"
        (is (= [:mouse-pressed :mouse-released :mouse-pressed :mouse-left]
               @events)))
      (finally
        (reset! pressed-local-id-atom nil)))))

(defn command-click?
  "Returns true when the event has the command key down."
  [event]
  (boolean (or (:meta event)
               (:control event)
               (:meta? event)
               (:control? event)
               (:command event))))
