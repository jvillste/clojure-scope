(ns clojure-scope.tag
  "Tags for the vars of the dependency graph. A tag has a unique numeric id and
  a label. The vars associated with a tag are stored in the :tag-associations
  map of the application state, from a var to the set of its tag ids."
  (:require
   [clojure.string :as string]
   [clojure.test :refer [deftest is testing]]
   [flow-gl.gui.visuals :as visuals]
   [fungl.color :as color]
   [fungl.dependable-atom :as dependable-atom]
   [fungl.layouts :as layouts]))

(def ^:private hue-golden-angle 137.508)
(def ^:private double-click-milliseconds 400)
(def ^:private unselected-color-factor 0.35)
(def ^:private default-label "new tag")
(def ^:private fallback-color [0.5 0.5 0.5])
(def ^:private text-color [1.0 1.0 1.0])
(def ^:private border-color [1.0 1.0 1.0 1.0])
(def ^:private border-line-width 2)
(def ^:private chip-margin 4)
(def ^:private chip-corner-arc-radius 8)
(def ^:private add-button-margin 8)
(def ^:private add-button-color [0.45 0.45 0.55])
(def ^:private editing-caret "|")

(defn initial-state
  "Returns the tag related part of the application state."
  []
  {:tags []
   :next-tag-id 0
   :tag-associations {}
   :selected-tag-id nil
   :editing-tag-id nil
   :editing-tag-label nil
   :last-tag-click nil})

(deftest test-initial-state
  (is (= #{:tags
           :next-tag-id
           :tag-associations
           :selected-tag-id
           :editing-tag-id
           :editing-tag-label
           :last-tag-click}
         (set (keys (initial-state)))))
  (is (empty? (:tags (initial-state))))
  (is (= {} (:tag-associations (initial-state)))))

(defn tag-colors
  "Returns a map from tag id to an [r g b] color with a distinct hue."
  [tags]
  (into {}
        (map (fn [tag]
               [(:id tag)
                (color/hsluv-to-rgb (mod (* hue-golden-angle (double (:id tag)))
                                         360.0)
                                    0.72
                                    0.55)]))
        tags))

(deftest test-tag-colors
  (let [tag-colors (tag-colors [{:id 0 :label "first"}
                                {:id 1 :label "second"}
                                {:id 2 :label "third"}])]
    (is (= #{0 1 2}
           (set (keys tag-colors))))
    (is (= 3
           (count (set (vals tag-colors)))))
    (is (every? (fn [color-values]
                  (and (= 3 (count color-values))
                       (every? number? color-values)))
                (vals tag-colors)))))

(defn- chip-background-color
  [color selected?]
  (if selected?
    color
    (mapv (fn [color-value]
            (* unselected-color-factor (double color-value)))
          color)))

(deftest test-chip-background-color
  (let [color [0.2 0.4 0.6]
        selected-color (chip-background-color color true)
        unselected-color (chip-background-color color false)]
    (is (= color selected-color))
    (is (every? (fn [[selected-value unselected-value]]
                  (< unselected-value selected-value))
                (map vector selected-color unselected-color)))))

(defn- display-label
  [tag editing-tag-id editing-tag-label]
  (if (and (= (:id tag) editing-tag-id)
           editing-tag-label)
    editing-tag-label
    (:label tag)))

(deftest test-display-label
  (let [tag {:id 3 :label "old label"}]
    (is (= "old label" (display-label tag nil nil)))
    (is (= "old label" (display-label tag 3 nil)))
    (is (= "new label" (display-label tag 3 "new label")))
    (is (= "old label" (display-label tag 4 "new label")))))

(defn- click-type
  [previous-click tag-id time]
  (if (and previous-click
           (= tag-id (:tag-id previous-click))
           (number? time)
           (number? (:time previous-click))
           (<= (Math/abs (- (double time)
                            (double (:time previous-click))))
               (double double-click-milliseconds)))
    :double-click
    :single-click))

(deftest test-click-type
  (let [previous-click {:tag-id 1 :time 1000}]
    (is (= :double-click (click-type previous-click 1 1200)))
    (is (= :single-click (click-type previous-click 2 1200)))
    (is (= :single-click (click-type previous-click 1 2000)))
    (is (= :single-click (click-type nil 1 1200)))))

(defn toggle-association
  [tag-associations var tag-id]
  (let [tag-ids (get tag-associations var #{})]
    (if (contains? tag-ids tag-id)
      (let [remaining-tag-ids (disj tag-ids tag-id)]
        (if (empty? remaining-tag-ids)
          (dissoc tag-associations var)
          (assoc tag-associations var remaining-tag-ids)))
      (assoc tag-associations var (conj tag-ids tag-id)))))

(deftest test-toggle-association
  (let [var ["example.namespace" "name"]
        associations (toggle-association {} var 3)]
    (is (= {var #{3}} associations))
    (is (= {var #{3 5}} (toggle-association associations var 5)))
    (is (= {var #{5}} (toggle-association {var #{3 5}} var 3)))
    (is (= {} (toggle-association {var #{3}} var 3)))))

(defn tag-var-indices
  "Returns the indices of the vars associated with the tag."
  [vars tag-associations tag-id]
  (into #{}
        (keep-indexed (fn [index var]
                        (when (contains? (get tag-associations var #{})
                                         tag-id)
                          index)))
        vars))

(deftest test-tag-var-indices
  (let [vars [["example.a" "x"] ["example.a" "y"] ["example.b" "z"]]
        associations {["example.a" "x"] #{1}
                      ["example.b" "z"] #{1 2}}]
    (is (= #{0 2} (tag-var-indices vars associations 1)))
    (is (= #{2} (tag-var-indices vars associations 2)))
    (is (= #{} (tag-var-indices vars associations 3)))))

(defn tagged-node-indices
  "Returns the indices of the vars that have at least one tag."
  [vars tag-associations]
  (into #{}
        (keep-indexed (fn [index var]
                        (when (seq (get tag-associations var))
                          index)))
        vars))

(deftest test-tagged-node-indices
  (let [vars [["example.a" "x"] ["example.a" "y"] ["example.b" "z"]]
        associations {["example.a" "y"] #{1}
                      ["example.b" "z"] #{1 2}}]
    (is (= #{1 2} (tagged-node-indices vars associations)))
    (is (= #{} (tagged-node-indices vars {})))))

(defn- update-label
  [tags tag-id label]
  (mapv (fn [tag]
          (if (= (:id tag) tag-id)
            (assoc tag :label label)
            tag))
        tags))

(defn- label-edit-result
  "Returns the label after the event and a status of :edited, :finished,
  :cancelled or :ignored."
  [label event]
  (cond
    (not= :key-pressed (:type event))
    {:label label :status :ignored}

    (= :escape (:key event))
    {:label label :status :cancelled}

    (= :enter (:key event))
    {:label label :status :finished}

    (= :back-space (:key event))
    {:label (subs label 0 (max 0 (dec (count label))))
     :status :edited}

    (and (:character event)
         (not (:control? event))
         (not (:alt? event))
         (not (:meta? event))
         (not (Character/isISOControl (char (:character event)))))
    {:label (str label (:character event))
     :status :edited}

    :else
    {:label label :status :ignored}))

(deftest test-label-edit-result
  (testing "appends characters"
    (is (= {:label "new tag" :status :edited}
           (label-edit-result "new ta" {:type :key-pressed
                                        :character \g}))))
  (testing "removes the last character on back space"
    (is (= {:label "new ta" :status :edited}
           (label-edit-result "new tag" {:type :key-pressed
                                         :key :back-space})))
    (is (= {:label "" :status :edited}
           (label-edit-result "" {:type :key-pressed
                                  :key :back-space}))))
  (testing "finishes on enter and cancels on escape"
    (is (= :finished (:status (label-edit-result "label" {:type :key-pressed
                                                          :key :enter}))))
    (is (= :cancelled (:status (label-edit-result "label" {:type :key-pressed
                                                           :key :escape})))))
  (testing "ignores characters with modifiers and non key pressed events"
    (is (= :ignored (:status (label-edit-result "label" {:type :key-pressed
                                                         :character \a
                                                         :control? true}))))
    (is (= :ignored (:status (label-edit-result "label" {:type :key-released
                                                         :character \a}))))))

(defn apply-label-edit-event!
  "Applies a keyboard event to the tag label that is being edited. Returns
  :stop-propagation when the event was consumed."
  [state-atom event]
  (let [{:keys [editing-tag-id editing-tag-label]} @state-atom
        {:keys [label status]} (label-edit-result editing-tag-label event)]
    (case status
      :ignored
      event

      :edited
      (do
        (swap! state-atom
               (fn [state]
                 (-> state
                     (assoc :editing-tag-label label)
                     (update :version inc))))
        :stop-propagation)

      :finished
      (do
        (swap! state-atom
               (fn [state]
                 (-> state
                     (assoc :tags (if (string/blank? label)
                                    (:tags state)
                                    (update-label (:tags state)
                                                  editing-tag-id
                                                  label)))
                     (assoc :editing-tag-id nil
                            :editing-tag-label nil)
                     (update :version inc))))
        :stop-propagation)

      :cancelled
      (do
        (swap! state-atom
               (fn [state]
                 (-> state
                     (assoc :editing-tag-id nil
                            :editing-tag-label nil)
                     (update :version inc))))
        :stop-propagation))))

(deftest test-apply-label-edit-event
  (testing "finishes editing by renaming the tag"
    (let [state-atom (dependable-atom/atom {:tags [{:id 0 :label "old"}]
                                            :editing-tag-id 0
                                            :editing-tag-label "new"
                                            :version 0})]
      (is (= :stop-propagation
             (apply-label-edit-event! state-atom {:type :key-pressed
                                                  :key :enter})))
      (is (= [{:id 0 :label "new"}] (:tags @state-atom)))
      (is (nil? (:editing-tag-id @state-atom)))))
  (testing "cancels editing without renaming the tag"
    (let [state-atom (dependable-atom/atom {:tags [{:id 0 :label "old"}]
                                            :editing-tag-id 0
                                            :editing-tag-label "new"
                                            :version 0})]
      (is (= :stop-propagation
             (apply-label-edit-event! state-atom {:type :key-pressed
                                                  :key :escape})))
      (is (= [{:id 0 :label "old"}] (:tags @state-atom)))
      (is (nil? (:editing-tag-id @state-atom))))))

(defn- add-tag!
  "Adds a tag with the default label, associates it with the selected var and
  starts editing its label."
  [state-atom]
  (swap! state-atom
         (fn [state]
           (let [{:keys [next-tag-id selected-var]} state
                 tag-id (long (or next-tag-id 0))]
             (-> state
                 (update :tags (fnil conj []) {:id tag-id
                                               :label default-label})
                 (assoc :next-tag-id (inc tag-id)
                        :editing-tag-id tag-id
                        :editing-tag-label default-label
                        :last-tag-click nil)
                 (cond-> selected-var
                   (update :tag-associations toggle-association
                           selected-var tag-id))
                 (update :version inc))))))

(deftest test-add-tag
  (let [var ["example.namespace" "name"]
        state-atom (dependable-atom/atom {:tags []
                                          :next-tag-id 0
                                          :selected-var var
                                          :tag-associations {}
                                          :version 0})]
    (add-tag! state-atom)
    (is (= [{:id 0 :label "new tag"}]
           (:tags @state-atom)))
    (is (= {var #{0}} (:tag-associations @state-atom)))
    (is (= 0 (:editing-tag-id @state-atom)))
    (add-tag! state-atom)
    (is (= [{:id 0 :label "new tag"}
            {:id 1 :label "new tag"}]
           (:tags @state-atom)))
    (is (= {var #{0 1}} (:tag-associations @state-atom)))
    (is (= 2 (:next-tag-id @state-atom)))
    (is (= 1 (:editing-tag-id @state-atom)))))

(defn- select-tag!
  "Selects the tag and clears the selected var."
  [state-atom tag-id]
  (swap! state-atom
         (fn [state]
           (-> state
               (assoc :selected-index nil
                      :selected-var nil
                      :selected-tag-id tag-id
                      :selection-depth 0)
               (update :version inc)))))

(deftest test-select-tag
  (let [state-atom (dependable-atom/atom {:selected-index 2
                                          :selected-var ["example" "var"]
                                          :selected-tag-id nil
                                          :selection-depth 1
                                          :version 0})]
    (select-tag! state-atom 4)
    (is (= {:selected-index nil
            :selected-var nil
            :selected-tag-id 4
            :selection-depth 0}
           (select-keys @state-atom [:selected-index
                                     :selected-var
                                     :selected-tag-id
                                     :selection-depth])))))

(defn- tag-list-chip-mouse-event-handler
  [state-atom tag]
  (fn [_node event]
    (when (= :mouse-clicked (:type event))
      (let [time (or (:time event) (System/currentTimeMillis))
            click-type (click-type (:last-tag-click @state-atom) (:id tag) time)]
        (swap! state-atom
               (fn [state]
                 (case click-type
                   :double-click
                   (-> state
                       (assoc :editing-tag-id (:id tag)
                              :editing-tag-label (:label tag)
                              :last-tag-click nil)
                       (cond-> (:selected-var state)
                         (update :tag-associations toggle-association
                                 (:selected-var state) (:id tag)))
                       (update :version inc))

                   :single-click
                   (-> state
                       (assoc :last-tag-click {:tag-id (:id tag)
                                               :time time})
                       (cond-> (:selected-var state)
                         (update :tag-associations toggle-association
                                 (:selected-var state) (:id tag)))
                       (update :version inc)))))))
    (if (= :mouse-clicked (:type event))
      :stop
      event)))

(deftest test-double-click-tag-starts-editing-without-changing-association
  (let [var ["example.namespace" "name"]
        state-atom (dependable-atom/atom {:selected-var var
                                          :tag-associations {var #{3}}
                                          :last-tag-click nil
                                          :version 0})
        handler (tag-list-chip-mouse-event-handler state-atom {:id 3 :label "old label"})]
    (handler nil {:type :mouse-clicked
                  :handling-phase :on-target
                  :time 1000})
    (handler nil {:type :mouse-clicked
                  :handling-phase :on-target
                  :time 1100})
    (is (= {var #{3}} (:tag-associations @state-atom)))
    (is (= 3 (:editing-tag-id @state-atom)))
    (is (= "old label" (:editing-tag-label @state-atom)))
    (is (nil? (:last-tag-click @state-atom)))))

(defn- text [string color font]
  (visuals/static-text string
                       color
                       font
                       Double/POSITIVE_INFINITY
                       Double/POSITIVE_INFINITY))

(defn- chip-node
  [tag color selected? label font mouse-event-handler]
  (assoc (layouts/box chip-margin
                      (visuals/rectangle-2 :fill-color (chip-background-color color selected?)
                                           :draw-color (when selected? border-color)
                                           :line-width (if selected? border-line-width 0)
                                           :corner-arc-radius chip-corner-arc-radius)
                      (text label text-color font))
         :local-id [:tag (:id tag)]
         :mouse-event-handler mouse-event-handler))

(deftest test-chip-draw-color-has-alpha
  (let [draw-color (fn [selected?]
                     (-> (chip-node {:id 0 :label "tag"}
                                    fallback-color
                                    selected?
                                    "tag"
                                    (visuals/default-font)
                                    (fn [_node _event]))
                         :children
                         first
                         :draw-color))]
    (is (= border-color (draw-color true)))
    (is (nil? (draw-color false)))))

(defn- graph-chip-mouse-event-handler
  [state-atom tag _node event]
  (when (= :mouse-clicked (:type event))
    (select-tag! state-atom (:id tag)))
  (if (= :mouse-clicked (:type event))
    :stop
    event))

(deftest test-graph-chip-click-selects-the-tag
  (let [state-atom (dependable-atom/atom {:selected-index 1
                                          :selected-var ["example" "var"]
                                          :selected-tag-id nil
                                          :selection-depth 1
                                          :version 0})]
    (is (= :stop
           (graph-chip-mouse-event-handler state-atom
                                           {:id 2 :label "tag"}
                                           nil
                                           {:type :mouse-clicked
                                            :handling-phase :on-target})))
    (is (= 2 (:selected-tag-id @state-atom)))
    (is (nil? (:selected-var @state-atom)))))

(defn create-graph-chip
  "Creates the chip that shows a tag under a var label in the graph."
  [state-atom tag color font]
  (chip-node tag color true (:label tag) font
             (fn [node event]
               (graph-chip-mouse-event-handler state-atom tag node event))))

(defn- create-list-chip
  [state-atom tag color selected? font]
  (let [{:keys [editing-tag-id editing-tag-label]} @state-atom
        label (display-label tag editing-tag-id editing-tag-label)
        label (if (= (:id tag) editing-tag-id)
                (str label editing-caret)
                label)]
    (chip-node tag color selected? label font
               (tag-list-chip-mouse-event-handler state-atom tag))))

(defn- create-add-tag-button
  [state-atom font]
  (assoc (layouts/box add-button-margin
                      (visuals/rectangle-2 :fill-color add-button-color
                                           :corner-arc-radius chip-corner-arc-radius)
                      (text "+" text-color font))
         :local-id :add-tag
         :mouse-event-handler (fn [_node event]
                                (if (= :mouse-clicked (:type event))
                                  (do (add-tag! state-atom)
                                      :stop)
                                  event))))

(defn tag-list
  "Returns a flow of the tag chips and the button that adds a tag. The chips
  of the tags associated with the selected var are highlighted."
  [state-atom font]
  (let [{:keys [tags tag-associations selected-var]} @state-atom
        colors (tag-colors tags)
        selected-tag-ids (get tag-associations selected-var #{})]
    (layouts/with-margins 0 0 8 0
      (apply layouts/flow
             (concat
              (map (fn [tag]
                     [create-list-chip state-atom tag
                      (get colors (:id tag) fallback-color)
                      (contains? selected-tag-ids (:id tag))
                      font])
                   tags)
              [[create-add-tag-button state-atom font]])))))

(deftest test-tag-list-contains-a-chip-for-each-tag-and-the-add-button
  (let [var ["example.namespace" "name"]
        state-atom (dependable-atom/atom {:tags [{:id 0 :label "first"}
                                                 {:id 1 :label "second"}]
                                          :tag-associations {var #{1}}
                                          :selected-var var
                                          :editing-tag-id nil
                                          :editing-tag-label nil})
        view-calls (-> (tag-list state-atom (visuals/default-font))
                       :children
                       first
                       :children)]
    (is (= [create-list-chip create-list-chip create-add-tag-button]
           (map first view-calls)))))
