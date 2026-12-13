(ns clojure-scope.var-filter
  "Chips for filtering and grouping the vars by the form that defines them and
  by their visibility. The chips work like the namespace chips: a selected chip
  shows the vars that have the form or the visibility."
  (:require
   [clojure-scope.chip :as chip]
   [clojure-scope.chip-selection :as chip-selection]
   [clojure.test :refer [deftest is testing]]
   [flow-gl.gui.visuals :as visuals]
   [fungl.dependable-atom :as dependable-atom]
   [fungl.layouts :as layouts]))

(def ^:private defining-form-color [0.35 0.50 0.58])
(def ^:private visibility-color [0.55 0.45 0.32])

(defn- metadata-attribute
  [var-metadata var attribute]
  (get-in var-metadata [var attribute]))

(defn defining-forms
  "Returns the defining forms of the given vars in alphabetical order."
  [vars var-metadata]
  (->> vars
       (keep #(metadata-attribute var-metadata % :defining-form))
       distinct
       sort
       vec))

(deftest test-defining-forms
  (let [vars [["example.a" "x"] ["example.a" "y"] ["example.b" "z"]]
        var-metadata {["example.a" "x"] {:defining-form "defn"}
                      ["example.a" "y"] {:defining-form "def"}
                      ["example.b" "z"] {:defining-form "defn"}}]
    (is (= ["def" "defn"] (defining-forms vars var-metadata)))
    (is (= [] (defining-forms [] var-metadata)))))

(defn visibilities
  "Returns the visibilities of the given vars in alphabetical order."
  [vars var-metadata]
  (->> vars
       (keep #(metadata-attribute var-metadata % :visibility))
       distinct
       sort
       vec))

(deftest test-visibilities
  (let [vars [["example.a" "x"] ["example.a" "y"]]
        var-metadata {["example.a" "x"] {:visibility "public"}
                      ["example.a" "y"] {:visibility "private"}}]
    (is (= ["private" "public"] (visibilities vars var-metadata)))))

(defn var-indices-for-defining-forms
  "Returns the indices of the vars that are defined by one of the forms."
  [vars var-metadata defining-forms]
  (let [defining-forms (set defining-forms)]
    (into #{}
          (keep-indexed (fn [index var]
                          (when (contains? defining-forms
                                           (metadata-attribute var-metadata
                                                               var
                                                               :defining-form))
                            index)))
          vars)))

(deftest test-var-indices-for-defining-forms
  (let [vars [["example.a" "x"] ["example.a" "y"] ["example.b" "z"]]
        var-metadata {["example.a" "x"] {:defining-form "defn"}
                      ["example.a" "y"] {:defining-form "def"}
                      ["example.b" "z"] {:defining-form "defn"}}]
    (is (= #{0 2} (var-indices-for-defining-forms vars var-metadata #{"defn"})))
    (is (= #{0 1 2}
           (var-indices-for-defining-forms vars var-metadata #{"defn" "def"})))
    (is (= #{} (var-indices-for-defining-forms vars var-metadata #{"defmacro"})))))

(defn var-indices-for-visibilities
  "Returns the indices of the vars that have one of the visibilities."
  [vars var-metadata visibilities]
  (let [visibilities (set visibilities)]
    (into #{}
          (keep-indexed (fn [index var]
                          (when (contains? visibilities
                                           (metadata-attribute var-metadata
                                                               var
                                                               :visibility))
                            index)))
          vars)))

(deftest test-var-indices-for-visibilities
  (let [vars [["example.a" "x"] ["example.a" "y"]]
        var-metadata {["example.a" "x"] {:visibility "public"}
                      ["example.a" "y"] {:visibility "private"}}]
    (is (= #{0} (var-indices-for-visibilities vars var-metadata #{"public"})))
    (is (= #{1} (var-indices-for-visibilities vars var-metadata #{"private"})))
    (is (= #{0 1}
           (var-indices-for-visibilities vars var-metadata #{"public" "private"})))))

(defn defining-form-groups
  "Returns the defining form of every var."
  [vars var-metadata]
  (mapv (fn [var]
          (or (metadata-attribute var-metadata var :defining-form)
              "unknown"))
        vars))

(deftest test-defining-form-groups
  (let [vars [["example.a" "x"] ["example.b" "y"]]
        var-metadata {["example.a" "x"] {:defining-form "defn"}}]
    (is (= ["defn" "unknown"] (defining-form-groups vars var-metadata)))))

(defn visibility-groups
  "Returns the visibility of every var."
  [vars var-metadata]
  (mapv (fn [var]
          (or (metadata-attribute var-metadata var :visibility)
              "unknown"))
        vars))

(deftest test-visibility-groups
  (let [vars [["example.a" "x"] ["example.b" "y"]]
        var-metadata {["example.a" "x"] {:visibility "private"}}]
    (is (= ["private" "unknown"] (visibility-groups vars var-metadata)))))

(defn- update-selected!
  [state-atom tab with-selected values]
  (swap! state-atom
         (fn [state]
           (-> state
               (with-selected tab values)
               (update :version inc)))))

(defn- update-disabled!
  [state-atom tab with-disabled values]
  (swap! state-atom
         (fn [state]
           (-> state
               (with-disabled tab values)
               (update :version inc)))))

(defn- select-value!
  [state-atom tab values with-selected value]
  (update-selected! state-atom tab with-selected
                    (if (contains? values value)
                      #{}
                      #{value})))

(defn- toggle-value!
  [state-atom tab values with-selected value]
  (update-selected! state-atom tab with-selected
                    (if (contains? values value)
                      (disj values value)
                      (conj values value))))

(defn- toggle-all-values!
  [state-atom tab all-values values with-selected]
  (update-selected! state-atom tab with-selected
                    (if (and (seq all-values)
                             (every? values all-values))
                      #{}
                      (set all-values))))

(defn- disable-value!
  [state-atom tab values with-disabled value]
  (update-disabled! state-atom tab with-disabled
                    (if (contains? values value)
                      (disj values value)
                      (conj values value))))

(defn- defining-form-chip-mouse-event-handler
  [state-atom tab form _node event]
  (let [clicked? (and (= :mouse-clicked (:type event))
                      (not= :going-down (:handling-phase event)))
        state @state-atom
        selected (chip-selection/defining-forms state tab)
        disabled (chip-selection/disabled-defining-forms state tab)]
    (when clicked?
      (if (= tab :filters)
        (cond
          (:shift event)
          (disable-value! state-atom tab disabled
                          chip-selection/with-disabled-defining-forms
                          form)

          (chip/command-click? event)
          (toggle-value! state-atom tab selected
                         chip-selection/with-selected-defining-forms
                         form)

          :else
          (select-value! state-atom tab selected
                         chip-selection/with-selected-defining-forms
                         form))
        (cond
          (and (:shift event) (chip/command-click? event))
          (toggle-all-values! state-atom tab
                              (defining-forms (:vars state) (:var-metadata state))
                              selected
                              chip-selection/with-selected-defining-forms)

          (chip/command-click? event)
          (toggle-value! state-atom tab selected
                         chip-selection/with-selected-defining-forms
                         form)

          :else
          (select-value! state-atom tab selected
                         chip-selection/with-selected-defining-forms
                         form))))
    (if clicked?
      :stop
      event)))

(deftest test-defining-form-chip-click-selects-the-form
  (let [state-atom (dependable-atom/atom
                    {:vars [["example.a" "x"] ["example.a" "y"]]
                     :var-metadata {["example.a" "x"] {:defining-form "defn"}
                                    ["example.a" "y"] {:defining-form "def"}}
                     :version 0})
        event {:type :mouse-clicked
               :handling-phase :on-target}]
    (is (= :stop (defining-form-chip-mouse-event-handler state-atom
                   :filters
                   "defn"
                   nil
                   event)))
    (is (= #{"defn"} (chip-selection/defining-forms @state-atom :filters)))
    (testing "a shift click disables the form"
      (defining-form-chip-mouse-event-handler state-atom :filters "defn" nil
        (assoc event :shift true))
      (is (= #{} (chip-selection/defining-forms @state-atom :filters)))
      (is (= #{"defn"} (chip-selection/disabled-defining-forms @state-atom :filters))))))

(defn- visibility-chip-mouse-event-handler
  [state-atom tab visibility _node event]
  (let [clicked? (and (= :mouse-clicked (:type event))
                      (not= :going-down (:handling-phase event)))
        state @state-atom
        selected (chip-selection/visibilities state tab)
        disabled (chip-selection/disabled-visibilities state tab)]
    (when clicked?
      (if (= tab :filters)
        (cond
          (:shift event)
          (disable-value! state-atom tab disabled
                          chip-selection/with-disabled-visibilities
                          visibility)

          (chip/command-click? event)
          (toggle-value! state-atom tab selected
                         chip-selection/with-selected-visibilities
                         visibility)

          :else
          (select-value! state-atom tab selected
                         chip-selection/with-selected-visibilities
                         visibility))
        (cond
          (and (:shift event) (chip/command-click? event))
          (toggle-all-values! state-atom tab
                              (visibilities (:vars state) (:var-metadata state))
                              selected
                              chip-selection/with-selected-visibilities)

          (chip/command-click? event)
          (toggle-value! state-atom tab selected
                         chip-selection/with-selected-visibilities
                         visibility)

          :else
          (select-value! state-atom tab selected
                         chip-selection/with-selected-visibilities
                         visibility))))
    (if clicked?
      :stop
      event)))

(deftest test-visibility-chip-click-selects-the-visibility
  (let [state-atom (dependable-atom/atom
                    {:vars [["example.a" "x"] ["example.a" "y"]]
                     :var-metadata {["example.a" "x"] {:visibility "public"}
                                    ["example.a" "y"] {:visibility "private"}}
                     :version 0})
        event {:type :mouse-clicked
               :handling-phase :on-target}]
    (is (= :stop (visibility-chip-mouse-event-handler state-atom
                                                      :group-layout
                                                      "private"
                                                      nil
                                                      event)))
    (is (= #{"private"} (chip-selection/visibilities @state-atom
                                                     :group-layout)))
    (testing "a command click adds a visibility"
      (visibility-chip-mouse-event-handler state-atom :group-layout "public" nil
                                           (assoc event :meta true))
      (is (= #{"private" "public"}
             (chip-selection/visibilities @state-atom :group-layout))))))

(defn- create-chip
  [state-atom local-id color selected? disabled? label font mouse-event-handler]
  (chip/node local-id
             color
             selected?
             disabled?
             (chip/text label chip/text-color font)
             mouse-event-handler))

(defn defining-form-filter-list
  "Returns the chips of the defining forms of the vars for the tab."
  [state-atom tab font]
  (let [state @state-atom
        selected (chip-selection/defining-forms state tab)
        disabled (chip-selection/disabled-defining-forms state tab)]
    (layouts/with-margins 0 0 8 0
      (apply layouts/flow
             (map (fn [form]
                    [create-chip
                     state-atom
                     [:defining-form form]
                     defining-form-color
                     (contains? selected form)
                     (contains? disabled form)
                     form
                     font
                     (fn [node event]
                       (defining-form-chip-mouse-event-handler state-atom
                         tab
                         form
                         node
                         event))])
                  (defining-forms (:vars state) (:var-metadata state)))))))

(deftest test-defining-form-filter-list-shows-the-forms
  (let [state-atom (dependable-atom/atom
                    {:vars [["example.a" "x"] ["example.a" "y"]]
                     :var-metadata {["example.a" "x"] {:defining-form "defn"}
                                    ["example.a" "y"] {:defining-form "def"}}
                     :version 0})
        state-atom (dependable-atom/atom
                    (chip-selection/with-selected-defining-forms @state-atom
                      :filters
                      #{"defn"}))
        view-calls (-> (defining-form-filter-list state-atom
                         :filters
                         (visuals/default-font))
                       :children
                       first
                       :children)]
    (is (= [create-chip create-chip]
           (map first view-calls)))
    (is (= [false true] (map #(nth % 5) view-calls)))
    (is (= [false false] (map #(nth % 6) view-calls)))))

(defn visibility-filter-list
  "Returns the chips of the visibilities of the vars for the tab."
  [state-atom tab font]
  (let [state @state-atom
        selected (chip-selection/visibilities state tab)
        disabled (chip-selection/disabled-visibilities state tab)]
    (layouts/with-margins 0 0 8 0
      (apply layouts/flow
             (map (fn [visibility]
                    [create-chip
                     state-atom
                     [:visibility visibility]
                     visibility-color
                     (contains? selected visibility)
                     (contains? disabled visibility)
                     visibility
                     font
                     (fn [node event]
                       (visibility-chip-mouse-event-handler state-atom
                                                            tab
                                                            visibility
                                                            node
                                                            event))])
                  (visibilities (:vars state) (:var-metadata state)))))))

(deftest test-visibility-filter-list-shows-the-visibilities
  (let [state-atom (dependable-atom/atom
                    {:vars [["example.a" "x"] ["example.a" "y"]]
                     :var-metadata {["example.a" "x"] {:visibility "public"}
                                    ["example.a" "y"] {:visibility "private"}}
                     :version 0})
        state-atom (dependable-atom/atom
                    (chip-selection/with-disabled-visibilities @state-atom
                      :filters
                      #{"private"}))
        view-calls (-> (visibility-filter-list state-atom
                                               :filters
                                               (visuals/default-font))
                       :children
                       first
                       :children)]
    (is (= [false false] (map #(nth % 5) view-calls)))
    (is (= [true false] (map #(nth % 6) view-calls)))))
