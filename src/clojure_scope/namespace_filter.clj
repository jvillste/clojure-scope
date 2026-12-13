(ns clojure-scope.namespace-filter
  "Filtering the vars of the dependency graph by namespace. The namespaces are
  shown as chips at the bottom of the screen, like tags."
  (:require
   [clojure-scope.chip :as chip]
   [clojure-scope.chip-selection :as chip-selection]
   [clojure.test :refer [deftest is testing]]
   [flow-gl.gui.visuals :as visuals]
   [fungl.dependable-atom :as dependable-atom]
   [fungl.layouts :as layouts]))

(def ^:private fallback-color [0.5 0.5 0.5])

(defn namespaces
  "Returns the distinct namespaces of the vars in alphabetical order."
  [vars]
  (->> vars
       (map first)
       distinct
       sort
       vec))

(deftest test-namespaces
  (is (= ["example.a" "example.b"]
         (namespaces [["example.b" "y"]
                      ["example.a" "x"]
                      ["example.b" "z"]])))
  (is (= [] (namespaces []))))

(defn namespace-label
  "Returns the label of a namespace with the number of its vars after the
  namespace name."
  [namespace var-count]
  (if (some? var-count)
    (str namespace " " var-count)
    namespace))

(deftest test-namespace-label
  (is (= "example.a 3" (namespace-label "example.a" 3)))
  (is (= "example.a" (namespace-label "example.a" nil))))

(defn var-indices-for-namespaces
  "Returns the indices of the vars that belong to one of the namespaces."
  [vars namespaces]
  (let [namespaces (set namespaces)]
    (into #{}
          (keep-indexed (fn [index var]
                          (when (contains? namespaces (first var))
                            index)))
          vars)))

(deftest test-var-indices-for-namespaces
  (let [vars [["example.a" "x"] ["example.a" "y"] ["example.b" "z"]]]
    (is (= #{0 1} (var-indices-for-namespaces vars #{"example.a"})))
    (is (= #{0 1 2} (var-indices-for-namespaces vars #{"example.a" "example.b"})))
    (is (= #{} (var-indices-for-namespaces vars #{})))
    (is (= #{} (var-indices-for-namespaces vars #{"example.c"})))))

(defn- update-namespaces!
  "Updates the selected namespaces of the tab."
  [state-atom tab update-function]
  (swap! state-atom
         (fn [state]
           (-> state
               (chip-selection/with-selected-namespaces
                 tab
                 (update-function (chip-selection/namespaces state tab)))
               (update :version inc)))))

(defn- update-disabled-namespaces!
  "Updates the disabled namespaces of the filter tab."
  [state-atom update-function]
  (swap! state-atom
         (fn [state]
           (-> state
               (chip-selection/with-disabled-namespaces
                 :filters
                 (update-function (chip-selection/disabled-namespaces state :filters)))
               (update :version inc)))))

(defn- select-namespace!
  "Selects only the given namespace on the tab, or deselects it when it is
  selected already."
  [state-atom tab namespace]
  (update-namespaces! state-atom tab
                      (fn [namespaces]
                        (if (contains? namespaces namespace)
                          #{}
                          #{namespace}))))

(deftest test-select-namespace
  (let [state-atom (dependable-atom/atom {:version 0})]
    (select-namespace! state-atom :group-layout "example.a")
    (is (= #{"example.a"} (chip-selection/namespaces @state-atom :group-layout)))
    (testing "each tab has its own selection"
      (is (= #{} (chip-selection/namespaces @state-atom :filters))))
    (testing "a selected namespace is deselected"
      (select-namespace! state-atom :group-layout "example.a")
      (is (= #{} (chip-selection/namespaces @state-atom :group-layout))))))

(defn- toggle-namespace!
  "Adds the namespace to the selection of the tab or removes it when it is
  selected already."
  [state-atom tab namespace]
  (update-namespaces! state-atom tab
                      (fn [namespaces]
                        (if (contains? namespaces namespace)
                          (disj namespaces namespace)
                          (conj namespaces namespace)))))

(deftest test-toggle-namespace
  (let [state-atom (dependable-atom/atom {:version 0})]
    (toggle-namespace! state-atom :filters "example.a")
    (toggle-namespace! state-atom :filters "example.b")
    (is (= #{"example.a" "example.b"} (chip-selection/namespaces @state-atom :filters)))
    (toggle-namespace! state-atom :filters "example.a")
    (is (= #{"example.b"} (chip-selection/namespaces @state-atom :filters)))))

(defn- toggle-all-namespaces!
  "Selects all namespaces in the graph on the tab, or deselects them all when
  they are all selected already."
  [state-atom tab]
  (let [all-namespaces (set (namespaces (:vars @state-atom)))
        selected (chip-selection/namespaces @state-atom tab)]
    (update-namespaces!
     state-atom tab
     (constantly (if (and (seq all-namespaces)
                          (every? selected all-namespaces))
                   #{}
                   all-namespaces)))))

(deftest test-toggle-all-namespaces
  (let [state-atom (dependable-atom/atom {:vars [["example.a" "x"]
                                                 ["example.b" "y"]]
                                          :version 0})]
    (toggle-all-namespaces! state-atom :group-layout)
    (is (= #{"example.a" "example.b"}
           (chip-selection/namespaces @state-atom :group-layout)))
    (testing "deselects all namespaces when they are all selected"
      (toggle-all-namespaces! state-atom :group-layout)
      (is (= #{} (chip-selection/namespaces @state-atom :group-layout))))))

(defn- disable-namespace!
  "Disables the namespace on the filter tab, or makes it unselected when it is
  disabled already."
  [state-atom namespace]
  (update-disabled-namespaces!
   state-atom
   (fn [disabled-namespaces]
     (if (contains? disabled-namespaces namespace)
       (disj disabled-namespaces namespace)
       (conj disabled-namespaces namespace)))))

(deftest test-disable-namespace
  (let [state-atom (dependable-atom/atom {:version 0})]
    (select-namespace! state-atom :filters "example.a")
    (testing "disabling a selected namespace hides its vars and deselects it"
      (disable-namespace! state-atom "example.a")
      (is (= #{} (chip-selection/namespaces @state-atom :filters)))
      (is (= #{"example.a"} (chip-selection/disabled-namespaces @state-atom :filters))))
    (testing "disabling a disabled namespace makes it unselected"
      (disable-namespace! state-atom "example.a")
      (is (= #{} (chip-selection/disabled-namespaces @state-atom :filters))))
    (testing "selecting a disabled namespace enables it"
      (disable-namespace! state-atom "example.a")
      (select-namespace! state-atom :filters "example.a")
      (is (= #{"example.a"} (chip-selection/namespaces @state-atom :filters)))
      (is (= #{} (chip-selection/disabled-namespaces @state-atom :filters))))))

(defn- namespace-chip-mouse-event-handler
  [state-atom tab namespace _node event]
  (let [clicked? (and (= :mouse-clicked (:type event))
                      (not= :going-down (:handling-phase event)))]
    (when clicked?
      (if (= tab :filters)
        (cond
          (:shift event)
          (disable-namespace! state-atom namespace)

          (chip/command-click? event)
          (toggle-namespace! state-atom tab namespace)

          :else
          (select-namespace! state-atom tab namespace))
        (cond
          (and (:shift event) (chip/command-click? event))
          (toggle-all-namespaces! state-atom tab)

          (chip/command-click? event)
          (toggle-namespace! state-atom tab namespace)

          :else
          (select-namespace! state-atom tab namespace))))
    (if clicked?
      :stop
      event)))

(deftest test-namespace-chip-click-selects-the-namespace
  (let [state-atom (dependable-atom/atom {:vars [["example.a" "x"]
                                                 ["example.b" "y"]]
                                          :version 0})
        event {:type :mouse-clicked
               :handling-phase :on-target}]
    (testing "a plain click selects only the namespace"
      (is (= :stop
             (namespace-chip-mouse-event-handler state-atom
                                                 :group-layout
                                                 "example.a"
                                                 nil
                                                 event)))
      (is (= #{"example.a"} (chip-selection/namespaces @state-atom :group-layout)))
      (is (= #{} (chip-selection/namespaces @state-atom :filters))))
    (testing "a command click adds the namespace to the selection"
      (namespace-chip-mouse-event-handler state-atom
                                          :group-layout
                                          "example.b"
                                          nil
                                          (assoc event :meta true))
      (is (= #{"example.a" "example.b"}
             (chip-selection/namespaces @state-atom :group-layout))))
    (testing "a shift command click toggles all namespaces"
      (namespace-chip-mouse-event-handler state-atom
                                          :group-layout
                                          "example.a"
                                          nil
                                          (assoc event :meta true :shift true))
      (is (= #{} (chip-selection/namespaces @state-atom :group-layout)))
      (namespace-chip-mouse-event-handler state-atom
                                          :group-layout
                                          "example.a"
                                          nil
                                          (assoc event :meta true :shift true))
      (is (= #{"example.a" "example.b"}
             (chip-selection/namespaces @state-atom :group-layout))))
    (testing "a selected namespace is deselected by clicking it again"
      (namespace-chip-mouse-event-handler state-atom
                                          :group-layout
                                          "example.a"
                                          nil
                                          event)
      (is (= #{} (chip-selection/namespaces @state-atom :group-layout)))
      (namespace-chip-mouse-event-handler state-atom
                                          :group-layout
                                          "example.b"
                                          nil
                                          event)
      (is (= #{"example.b"} (chip-selection/namespaces @state-atom :group-layout))))
    (testing "a shift click disables the namespace on the filter tab"
      (namespace-chip-mouse-event-handler state-atom
                                          :filters
                                          "example.a"
                                          nil
                                          (assoc event :shift true))
      (is (= #{"example.a"}
             (chip-selection/disabled-namespaces @state-atom :filters)))
      (namespace-chip-mouse-event-handler state-atom
                                          :filters
                                          "example.a"
                                          nil
                                          (assoc event :shift true))
      (is (= #{}
             (chip-selection/disabled-namespaces @state-atom :filters))))))

(defn- create-namespace-chip
  ([state-atom tab namespace color selected? disabled? font]
   (create-namespace-chip state-atom tab namespace color selected? disabled? font nil))
  ([state-atom tab namespace color selected? disabled? font var-count]
   (chip/node [:namespace namespace]
              color
              selected?
              disabled?
              (chip/text (namespace-label namespace var-count) chip/text-color font)
              (fn [node event]
                (namespace-chip-mouse-event-handler state-atom
                                                    tab
                                                    namespace
                                                    node
                                                    event)))))

(defn namespace-filter-list
  "Returns the chips of the namespaces for the tab. On the group layout tab a
  plain click selects only the namespace, a command click adds the namespace to
  the selection and a shift command click toggles all namespaces. On the filter
  tab a shift click disables the namespace and the other clicks select or
  deselect it."
  [state-atom tab namespace-colors font]
  (let [{:keys [vars namespace-var-counts]} @state-atom
        selected (chip-selection/namespaces @state-atom tab)
        disabled (chip-selection/disabled-namespaces @state-atom tab)
        var-counts (merge (frequencies (map first vars))
                          namespace-var-counts)]
    (layouts/with-margins 0 0 8 0
      (apply layouts/flow
             (map (fn [namespace]
                    [create-namespace-chip state-atom tab namespace
                     (get namespace-colors namespace fallback-color)
                     (contains? selected namespace)
                     (contains? disabled namespace)
                     font
                     (get var-counts namespace)])
                  (namespaces vars))))))

(deftest test-namespace-filter-list-contains-a-chip-for-each-namespace
  (let [state-atom (dependable-atom/atom
                    {:vars [["example.b" "x"]
                            ["example.a" "y"]]
                     :version 0})
        state-atom (dependable-atom/atom
                    (chip-selection/with-selected-namespaces @state-atom
                      :group-layout
                      #{"example.a"}))
        view-calls (-> (namespace-filter-list state-atom
                                              :group-layout
                                              {"example.a" [0.7 0.2 0.2]
                                               "example.b" [0.2 0.7 0.2]}
                                              (visuals/default-font))
                       :children
                       first
                       :children)]
    (is (= [create-namespace-chip create-namespace-chip]
           (map first view-calls)))
    (is (= [true false]
           (map #(nth % 5) view-calls)))
    (is (= [false false]
           (map #(nth % 6) view-calls)))))

(deftest test-namespace-filter-list-shows-disabled-namespaces
  (let [state-atom (dependable-atom/atom
                    {:vars [["example.b" "x"]
                            ["example.a" "y"]]
                     :version 0})
        state-atom (dependable-atom/atom
                    (chip-selection/with-disabled-namespaces @state-atom
                      :filters
                      #{"example.a"}))
        view-calls (-> (namespace-filter-list state-atom
                                              :filters
                                              {}
                                              (visuals/default-font))
                       :children
                       first
                       :children)]
    (is (= [false false]
           (map #(nth % 5) view-calls)))
    (is (= [true false]
           (map #(nth % 6) view-calls)))))
