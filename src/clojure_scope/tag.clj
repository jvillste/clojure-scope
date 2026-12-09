(ns clojure-scope.tag
  "Tags for the vars of the dependency graph. A tag has a unique numeric id and
  a label. The vars associated with a tag are stored in the :tag-associations
  map of the application state, from a var to the set of its tag ids."
  (:require
   [clojure-scope.state :as state]
   [clojure-scope.text-editor :as text-editor]
   [clojure.string :as string]
   [clojure.test :refer [deftest is testing use-fixtures]]
   [flow-gl.gui.keyboard :as keyboard]
   [flow-gl.gui.visuals :as visuals]
   [fungl.color :as color]
   [fungl.dependable-atom :as dependable-atom]
   [fungl.layouts :as layouts]))

(def ^:private hue-golden-angle 137.508)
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

(def ^:private persisted-state-keys
  [:tags :next-tag-id :tag-associations])

(defn- swap-tag-state!
  "Swaps the application state with the given function and arguments and saves
  the tags into the state file."
  [state-atom function & arguments]
  (let [new-state (apply swap! state-atom function arguments)]
    (state/swap-and-save! (fn [_persisted-state]
                            (select-keys new-state persisted-state-keys)))
    new-state))

(defn initial-state
  "Returns the tag related part of the application state. The tags are taken
  from the state that was loaded from the state file."
  []
  {:tags (:tags @state/state-atom)
   :next-tag-id (:next-tag-id @state/state-atom)
   :tag-associations (:tag-associations @state/state-atom)
   :selected-tag-id nil
   :selected-tag-ids #{}
   :editing-tag-id nil})

(defn- with-temporary-state-file
  [test-function]
  (let [file (java.io.File/createTempFile "clojure-scope-tag-state" ".edn")
        previous-file-name @state/file-name
        previous-state @state/state-atom]
    (try
      (reset! state/file-name (.getPath file))
      (reset! state/state-atom (state/initial-state))
      (test-function)
      (finally
        (reset! state/file-name previous-file-name)
        (reset! state/state-atom previous-state)
        (.delete file)))))

(use-fixtures :each with-temporary-state-file)

(deftest test-initial-state
  (is (= #{:tags
           :next-tag-id
           :tag-associations
           :selected-tag-id
           :selected-tag-ids
           :editing-tag-id}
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

(defn selected-tag-ids
  "Returns the tag ids selected for filtering the graph."
  [state]
  (or (:selected-tag-ids state)
      (when-let [tag-id (:selected-tag-id state)]
        #{tag-id})
      #{}))

(deftest test-selected-tag-ids
  (is (= #{2} (selected-tag-ids {:selected-tag-id 2})))
  (is (= #{1 2} (selected-tag-ids {:selected-tag-ids #{1 2}})))
  (is (= #{} (selected-tag-ids {}))))

(defn tag-var-indices-for-tag-ids
  "Returns the indices of the vars that are associated with every given tag."
  [vars tag-associations tag-ids]
  (let [tag-ids (set tag-ids)]
    (into #{}
          (keep-indexed (fn [index var]
                          (let [var-tag-ids (get tag-associations var #{})]
                            (when (or (empty? tag-ids)
                                      (every? var-tag-ids tag-ids))
                              index))))
          vars)))

(deftest test-tag-var-indices-for-tag-ids
  (let [vars [["example.a" "x"] ["example.a" "y"] ["example.b" "z"]]
        associations {["example.a" "x"] #{1 2}
                      ["example.a" "y"] #{1}
                      ["example.b" "z"] #{2}}]
    (is (= #{0 1} (tag-var-indices-for-tag-ids vars associations #{1})))
    (is (= #{0 2} (tag-var-indices-for-tag-ids vars associations #{2})))
    (is (= #{0} (tag-var-indices-for-tag-ids vars associations #{1 2})))
    (is (= #{0 1 2} (tag-var-indices-for-tag-ids vars associations #{})))
    (is (= #{} (tag-var-indices-for-tag-ids vars associations #{3})))))

(defn- update-label
  [tags tag-id label]
  (mapv (fn [tag]
          (if (= (:id tag) tag-id)
            (assoc tag :label label)
            tag))
        tags))

(deftest test-update-label
  (is (= [{:id 0 :label "old"}
          {:id 1 :label "new"}]
         (update-label [{:id 0 :label "old"}
                        {:id 1 :label "old"}]
                       1
                       "new"))))

(defn- editor-local-id
  "Returns the local id of the text editor of the tag."
  [tag-id]
  [:tag-editor tag-id])

(deftest test-editor-local-id
  (is (= [:tag-editor 3] (editor-local-id 3))))

(defn- commit-label!
  "Takes the edited label into use and stops the editing. A blank label keeps
  the old label."
  [state-atom tag-id label]
  (swap-tag-state! state-atom
                   (fn [state]
                     (-> state
                         (assoc :tags (if (string/blank? label)
                                        (:tags state)
                                        (update-label (:tags state) tag-id label)))
                         (assoc :editing-tag-id nil)
                         (update :version inc)))))

(deftest test-commit-label
  (testing "takes the edited label into use"
    (let [state-atom (dependable-atom/atom {:tags [{:id 0 :label "old"}]
                                            :editing-tag-id 0
                                            :version 0})]
      (commit-label! state-atom 0 "new")
      (is (= [{:id 0 :label "new"}] (:tags @state-atom)))
      (is (nil? (:editing-tag-id @state-atom)))))
  (testing "keeps the old label when the new label is blank"
    (let [state-atom (dependable-atom/atom {:tags [{:id 0 :label "old"}]
                                            :editing-tag-id 0
                                            :version 0})]
      (commit-label! state-atom 0 "  ")
      (is (= [{:id 0 :label "old"}] (:tags @state-atom)))
      (is (nil? (:editing-tag-id @state-atom))))))

(defn- cancel-label-editing!
  [state-atom]
  (swap! state-atom
         (fn [state]
           (-> state
               (assoc :editing-tag-id nil)
               (update :version inc)))))

(deftest test-cancel-label-editing
  (let [state-atom (dependable-atom/atom {:tags [{:id 0 :label "old"}]
                                          :editing-tag-id 0
                                          :version 0})]
    (cancel-label-editing! state-atom)
    (is (= [{:id 0 :label "old"}] (:tags @state-atom)))
    (is (nil? (:editing-tag-id @state-atom)))))

(defn- start-label-editing!
  "Starts editing the label of the tag and focuses the text editor of the tag
  in the next scene graph."
  [state-atom tag-id]
  (swap! state-atom
         (fn [state]
           (-> state
               (assoc :editing-tag-id tag-id)
               (update :version inc))))
  (text-editor/focus! (editor-local-id tag-id)))

(deftest test-start-label-editing
  (with-bindings (keyboard/state-bindings)
    (let [state-atom (dependable-atom/atom {:editing-tag-id nil
                                            :version 0})]
      (start-label-editing! state-atom 3)
      (is (= 3 (:editing-tag-id @state-atom)))
      (is (= 1 (count (:next-scene-graph-handlers @keyboard/state-atom)))))))

(defn- add-tag!
  "Adds a tag with the default label and associates it with the selected var.
  Returns the id of the new tag."
  [state-atom]
  (let [tag-id (long (or (:next-tag-id @state-atom) 0))]
    (swap-tag-state! state-atom
                     (fn [state]
                       (-> state
                           (update :tags (fnil conj []) {:id tag-id
                                                         :label default-label})
                           (assoc :next-tag-id (inc tag-id))
                           (cond-> (:selected-var state)
                             (update :tag-associations toggle-association
                                     (:selected-var state) tag-id))
                           (update :version inc))))
    tag-id))

(deftest test-add-tag
  (let [var ["example.namespace" "name"]
        state-atom (dependable-atom/atom {:tags []
                                          :next-tag-id 0
                                          :selected-var var
                                          :tag-associations {}
                                          :version 0})]
    (is (= 0 (add-tag! state-atom)))
    (is (= [{:id 0 :label "new tag"}]
           (:tags @state-atom)))
    (is (= {var #{0}} (:tag-associations @state-atom)))
    (is (= 1 (add-tag! state-atom)))
    (is (= [{:id 0 :label "new tag"}
            {:id 1 :label "new tag"}]
           (:tags @state-atom)))
    (is (= {var #{0 1}} (:tag-associations @state-atom)))
    (is (= 2 (:next-tag-id @state-atom)))))

(defn- update-selected-tag-ids!
  "Updates the tag filter selection and clears the selected var."
  [state-atom update-function]
  (swap! state-atom
         (fn [state]
           (let [tag-ids (set (update-function (selected-tag-ids state)))]
             (-> state
                 (assoc :selected-index nil
                        :selected-var nil
                        :selected-tag-ids tag-ids
                        :selected-tag-id (when (= 1 (count tag-ids))
                                           (first tag-ids))
                        :selection-depth 0)
                 (update :version inc))))))

(defn- select-tag!
  "Selects only the given tag and clears the selected var."
  [state-atom tag-id]
  (update-selected-tag-ids! state-atom (constantly #{tag-id})))

(deftest test-select-tag
  (let [state-atom (dependable-atom/atom {:selected-index 2
                                          :selected-var ["example" "var"]
                                          :selected-tag-id nil
                                          :selected-tag-ids #{}
                                          :selection-depth 1
                                          :version 0})]
    (select-tag! state-atom 4)
    (is (= {:selected-index nil
            :selected-var nil
            :selected-tag-id 4
            :selected-tag-ids #{4}
            :selection-depth 0}
           (select-keys @state-atom [:selected-index
                                     :selected-var
                                     :selected-tag-id
                                     :selected-tag-ids
                                     :selection-depth])))))

(defn- toggle-tag-filter!
  "Adds the tag to the filter selection or removes it when it is already
  selected."
  [state-atom tag-id]
  (update-selected-tag-ids! state-atom
                            (fn [tag-ids]
                              (if (contains? tag-ids tag-id)
                                (disj tag-ids tag-id)
                                (conj tag-ids tag-id)))))

(deftest test-toggle-tag-filter
  (let [state-atom (dependable-atom/atom {:selected-tag-ids #{1}
                                          :version 0})]
    (toggle-tag-filter! state-atom 2)
    (is (= #{1 2} (selected-tag-ids @state-atom)))
    (is (nil? (:selected-tag-id @state-atom)))
    (toggle-tag-filter! state-atom 1)
    (is (= #{2} (selected-tag-ids @state-atom)))
    (is (= 2 (:selected-tag-id @state-atom)))))

(defn- toggle-association!
  [state-atom tag-id]
  (swap-tag-state! state-atom
                   (fn [state]
                     (-> state
                         (cond-> (:selected-var state)
                           (update :tag-associations toggle-association
                                   (:selected-var state) tag-id))
                         (update :version inc)))))

(deftest test-toggle-association!
  (let [var ["example.namespace" "name"]
        state-atom (dependable-atom/atom {:selected-var var
                                          :tag-associations {}
                                          :version 0})]
    (toggle-association! state-atom 3)
    (is (= {var #{3}} (:tag-associations @state-atom)))
    (toggle-association! state-atom 3)
    (is (= {} (:tag-associations @state-atom)))))

(defn- tag-list-chip-mouse-event-handler
  [state-atom tag]
  (fn [_node event]
    (if (and (= :mouse-clicked (:type event))
             (not= (:id tag) (:editing-tag-id @state-atom)))
      (do
        (if (:shift event)
          (start-label-editing! state-atom (:id tag))
          (toggle-association! state-atom (:id tag)))
        :stop)
      event)))

(deftest test-shift-click-tag-starts-editing-without-changing-association
  (with-bindings (keyboard/state-bindings)
    (let [var ["example.namespace" "name"]
          state-atom (dependable-atom/atom {:selected-var var
                                            :tag-associations {var #{3}}
                                            :editing-tag-id nil
                                            :version 0})
          handler (tag-list-chip-mouse-event-handler state-atom {:id 3 :label "old label"})]
      (is (= :stop
             (handler nil {:type :mouse-clicked
                           :shift true})))
      (is (= {var #{3}} (:tag-associations @state-atom)))
      (is (= 3 (:editing-tag-id @state-atom))))))

(deftest test-click-tag-toggles-association
  (let [var ["example.namespace" "name"]
        state-atom (dependable-atom/atom {:selected-var var
                                          :tag-associations {}
                                          :editing-tag-id nil
                                          :version 0})
        handler (tag-list-chip-mouse-event-handler state-atom {:id 3 :label "old label"})]
    (is (= :stop (handler nil {:type :mouse-clicked})))
    (is (= {var #{3}} (:tag-associations @state-atom)))
    (is (nil? (:editing-tag-id @state-atom)))
    (handler nil {:type :mouse-clicked})
    (is (= {} (:tag-associations @state-atom)))))

(deftest test-click-on-the-tag-being-edited-lets-the-text-editor-handle-it
  (let [var ["example.namespace" "name"]
        state-atom (dependable-atom/atom {:selected-var var
                                          :tag-associations {var #{3}}
                                          :editing-tag-id 3
                                          :version 0})
        handler (tag-list-chip-mouse-event-handler state-atom {:id 3 :label "old label"})
        event {:type :mouse-clicked}]
    (is (= event (handler nil event)))
    (is (= {var #{3}} (:tag-associations @state-atom)))))

(defn- text [string color font]
  (visuals/static-text string
                       color
                       font
                       Double/POSITIVE_INFINITY
                       Double/POSITIVE_INFINITY))

(defn- chip-node
  [tag color selected? child mouse-event-handler]
  (assoc (layouts/box chip-margin
                      (visuals/rectangle-2 :fill-color (chip-background-color color selected?)
                                           :draw-color (when selected? border-color)
                                           :line-width (if selected? border-line-width 0)
                                           :corner-arc-radius chip-corner-arc-radius)
                      child)
         :local-id [:tag (:id tag)]
         :mouse-event-handler mouse-event-handler))

(deftest test-chip-draw-color-has-alpha
  (let [draw-color (fn [selected?]
                     (-> (chip-node {:id 0 :label "tag"}
                                    fallback-color
                                    selected?
                                    (text "tag" text-color (visuals/default-font))
                                    (fn [_node _event]))
                         :children
                         first
                         :draw-color))]
    (is (= border-color (draw-color true)))
    (is (nil? (draw-color false)))))

(defn- command-click?
  [event]
  (boolean (or (:meta event)
               (:control event)
               (:meta? event)
               (:control? event)
               (:command event))))

(defn- graph-chip-mouse-event-handler
  [state-atom tag _node event]
  ;; The click is handled only when the chip is the target of the click, so
  ;; that a panel drawn on top of the graph gets the click instead.
  (let [clicked? (and (= :mouse-clicked (:type event))
                      (not= :going-down (:handling-phase event)))]
    (when clicked?
      (if (command-click? event)
        (toggle-tag-filter! state-atom (:id tag))
        (select-tag! state-atom (:id tag))))
    (if clicked?
      :stop
      event)))

(deftest test-graph-chip-click-selects-the-tag
  (let [state-atom (dependable-atom/atom {:selected-index 1
                                          :selected-var ["example" "var"]
                                          :selected-tag-id nil
                                          :selected-tag-ids #{}
                                          :selection-depth 1
                                          :version 0})]
    (is (= :stop
           (graph-chip-mouse-event-handler state-atom
                                           {:id 2 :label "tag"}
                                           nil
                                           {:type :mouse-clicked
                                            :handling-phase :on-target})))
    (is (= 2 (:selected-tag-id @state-atom)))
    (is (= #{2} (:selected-tag-ids @state-atom)))
    (is (nil? (:selected-var @state-atom)))))

(deftest test-command-click-graph-chip-adds-the-tag-to-the-filter
  (let [state-atom (dependable-atom/atom {:selected-tag-ids #{1}
                                          :version 0})]
    (is (= :stop
           (graph-chip-mouse-event-handler state-atom
                                           {:id 2 :label "tag"}
                                           nil
                                           {:type :mouse-clicked
                                            :meta true
                                            :handling-phase :on-target})))
    (is (= #{1 2} (selected-tag-ids @state-atom)))
    (is (= :stop
           (graph-chip-mouse-event-handler state-atom
                                           {:id 1 :label "tag"}
                                           nil
                                           {:type :mouse-clicked
                                            :meta true
                                            :handling-phase :on-target})))
    (is (= #{2} (selected-tag-ids @state-atom)))))

(defn create-graph-chip
  "Creates the chip that shows a tag under a var label in the graph."
  [state-atom tag color font]
  (chip-node tag color true
             (text (:label tag) text-color font)
             (fn [node event]
               (graph-chip-mouse-event-handler state-atom tag node event))))

(defn- create-filter-chip
  [state-atom tag color selected? font]
  (chip-node tag color selected?
             (text (:label tag) text-color font)
             (fn [node event]
               (graph-chip-mouse-event-handler state-atom tag node event))))

(defn- create-list-chip
  [state-atom tag color selected? font]
  (let [editing? (= (:id tag) (:editing-tag-id @state-atom))]
    (chip-node tag color selected?
               [text-editor/text-editor
                (:label tag)
                (fn [label]
                  (commit-label! state-atom (:id tag) label))
                {:font font
                 :local-id (editor-local-id (:id tag))
                 :editing? editing?
                 :on-cancel (fn []
                              (cancel-label-editing! state-atom))}]
               (tag-list-chip-mouse-event-handler state-atom tag))))

(deftest test-list-chip-contains-the-tag-editor
  (let [state-atom (dependable-atom/atom {:tags [{:id 0 :label "label"}]
                                          :editing-tag-id nil
                                          :version 0})
        chip (create-list-chip state-atom
                               {:id 0 :label "label"}
                               fallback-color
                               false
                               (visuals/default-font))
        editor (second (:children chip))]
    (is (= [:tag 0] (:local-id chip)))
    (is (= text-editor/text-editor (first editor)))
    (is (= "label" (second editor)))
    (is (= [:tag-editor 0] (:local-id (nth editor 3))))
    (is (false? (:editing? (nth editor 3))))))

(deftest test-list-chip-is-in-editing-mode-when-the-tag-is-being-edited
  (let [state-atom (dependable-atom/atom {:tags [{:id 0 :label "label"}]
                                          :editing-tag-id 0
                                          :version 0})
        chip (create-list-chip state-atom
                               {:id 0 :label "label"}
                               fallback-color
                               false
                               (visuals/default-font))
        editor (second (:children chip))]
    (is (true? (:editing? (nth editor 3))))))

(defn- create-add-tag-button
  [state-atom font]
  (assoc (layouts/box add-button-margin
                      (visuals/rectangle-2 :fill-color add-button-color
                                           :corner-arc-radius chip-corner-arc-radius)
                      (text "+" text-color font))
         :local-id :add-tag
         :mouse-event-handler (fn [_node event]
                                (if (= :mouse-clicked (:type event))
                                  (do
                                    (add-tag! state-atom)
                                    :stop)
                                  event))))

(deftest test-add-tag-button-adds-and-associates-a-tag
  (let [var ["example.namespace" "name"]
        state-atom (dependable-atom/atom {:tags []
                                          :next-tag-id 0
                                          :selected-var var
                                          :tag-associations {}
                                          :editing-tag-id nil
                                          :version 0})
        button (create-add-tag-button state-atom (visuals/default-font))]
    (is (= :stop ((:mouse-event-handler button) button {:type :mouse-clicked})))
    (is (= [{:id 0 :label "new tag"}] (:tags @state-atom)))
    (is (= {var #{0}} (:tag-associations @state-atom)))
    (testing "does not start editing the label of the new tag"
      (is (nil? (:editing-tag-id @state-atom))))))

(defn tag-list
  "Returns a flow of the tag chips and the button that adds a tag. The chips
  of the tags associated with the selected var are highlighted."
  [state-atom font]
  (let [{:keys [tags tag-associations selected-var]} @state-atom
        colors (tag-colors tags)
        associated-tag-ids (get tag-associations selected-var #{})]
    (layouts/with-margins 0 0 8 0
      (apply layouts/flow
             (concat
              (map (fn [tag]
                     [create-list-chip state-atom tag
                      (get colors (:id tag) fallback-color)
                      (contains? associated-tag-ids (:id tag))
                      font])
                   tags)
              [[create-add-tag-button state-atom font]])))))

(defn tag-filter-list
  "Returns a flow of all tags for filtering the graph. A plain click selects
  only the tag and a command click adds the tag to the selection."
  [state-atom font]
  (let [{:keys [tags]} @state-atom
        colors (tag-colors tags)
        selected-ids (selected-tag-ids @state-atom)]
    (layouts/with-margins 0 0 8 0
      (apply layouts/flow
             (map (fn [tag]
                    [create-filter-chip state-atom tag
                     (get colors (:id tag) fallback-color)
                     (contains? selected-ids (:id tag))
                     font])
                  tags)))))

(deftest test-tag-filter-list-contains-a-chip-for-each-tag
  (let [state-atom (dependable-atom/atom {:tags [{:id 0 :label "first"}
                                                 {:id 1 :label "second"}]
                                          :selected-tag-ids #{1}})
        view-calls (-> (tag-filter-list state-atom (visuals/default-font))
                       :children
                       first
                       :children)]
    (is (= [create-filter-chip create-filter-chip]
           (map first view-calls)))
    (is (= [false true]
           (map #(nth % 4) view-calls)))))

(deftest test-tag-list-contains-a-chip-for-each-tag-and-the-add-button
  (let [var ["example.namespace" "name"]
        state-atom (dependable-atom/atom {:tags [{:id 0 :label "first"}
                                                 {:id 1 :label "second"}]
                                          :tag-associations {var #{1}}
                                          :selected-var var
                                          :editing-tag-id nil})
        view-calls (-> (tag-list state-atom (visuals/default-font))
                       :children
                       first
                       :children)]
    (is (= [create-list-chip create-list-chip create-add-tag-button]
           (map first view-calls)))))
