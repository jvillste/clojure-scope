(ns clojure-scope.namespace-filter
  "Filtering the vars of the dependency graph by namespace. The namespaces are
  shown as chips at the bottom of the screen, like tags."
  (:require
   [clojure-scope.chip :as chip]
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

(defn selected-namespaces
  "Returns the namespaces selected for filtering the graph."
  [state]
  (or (:selected-namespaces state)
      (when-let [namespace (:selected-namespace state)]
        #{namespace})
      #{}))

(deftest test-selected-namespaces
  (is (= #{"example.a"} (selected-namespaces {:selected-namespace "example.a"})))
  (is (= #{"example.a" "example.b"}
         (selected-namespaces {:selected-namespaces #{"example.a" "example.b"}})))
  (is (= #{} (selected-namespaces {}))))

(defn- update-selected-namespaces!
  "Updates the namespace filter selection and clears the selected var."
  [state-atom update-function]
  (swap! state-atom
         (fn [state]
           (let [namespaces (set (update-function (selected-namespaces state)))]
             (-> state
                 (assoc :selected-index nil
                        :selected-var nil
                        :selected-namespaces namespaces
                        :selected-namespace (when (= 1 (count namespaces))
                                              (first namespaces))
                        :selection-depth 0)
                 (update :version inc))))))

(deftest test-update-selected-namespaces
  (let [state-atom (dependable-atom/atom {:selected-index 2
                                          :selected-var ["example.a" "x"]
                                          :selection-depth 1
                                          :version 0})]
    (update-selected-namespaces! state-atom (constantly #{"example.a"}))
    (is (= {:selected-index nil
            :selected-var nil
            :selected-namespaces #{"example.a"}
            :selected-namespace "example.a"
            :selection-depth 0}
           (select-keys @state-atom [:selected-index
                                     :selected-var
                                     :selected-namespaces
                                     :selected-namespace
                                     :selection-depth])))))

(defn- select-namespace!
  "Selects only the given namespace and deselects all the other namespaces and
  the tags. A selected namespace is deselected instead."
  [state-atom namespace]
  (if (contains? (selected-namespaces @state-atom) namespace)
    (update-selected-namespaces! state-atom
                                 (fn [namespaces]
                                   (disj namespaces namespace)))
    (swap! state-atom
           (fn [state]
             (-> state
                 (assoc :selected-index nil
                        :selected-var nil
                        :selection-depth 0
                        :selected-namespaces #{namespace}
                        :selected-namespace namespace
                        :selected-tag-id nil
                        :selected-tag-ids #{})
                 (update :version inc))))))

(defn- toggle-namespace-filter!
  "Adds the namespace to the filter selection or removes it when it is already
  selected."
  [state-atom namespace]
  (update-selected-namespaces! state-atom
                               (fn [namespaces]
                                 (if (contains? namespaces namespace)
                                   (disj namespaces namespace)
                                   (conj namespaces namespace)))))

(deftest test-toggle-namespace-filter
  (let [state-atom (dependable-atom/atom {:selected-namespaces #{"example.a"}
                                          :version 0})]
    (toggle-namespace-filter! state-atom "example.b")
    (is (= #{"example.a" "example.b"} (selected-namespaces @state-atom)))
    (is (nil? (:selected-namespace @state-atom)))
    (toggle-namespace-filter! state-atom "example.a")
    (is (= #{"example.b"} (selected-namespaces @state-atom)))
    (is (= "example.b" (:selected-namespace @state-atom)))))

(defn- toggle-all-namespaces!
  "Selects all namespaces in the graph, or deselects them all when they are all
  selected already."
  [state-atom]
  (let [all-namespaces (set (namespaces (:vars @state-atom)))
        selected (selected-namespaces @state-atom)]
    (update-selected-namespaces!
     state-atom
     (constantly (if (and (seq all-namespaces)
                          (every? selected all-namespaces))
                   #{}
                   all-namespaces)))))

(deftest test-toggle-all-namespaces
  (let [state-atom (dependable-atom/atom {:vars [["example.a" "x"]
                                                 ["example.b" "y"]]
                                          :selected-namespaces #{"example.a"}
                                          :selected-namespace "example.a"
                                          :version 0})]
    (toggle-all-namespaces! state-atom)
    (is (= #{"example.a" "example.b"} (selected-namespaces @state-atom)))
    (is (nil? (:selected-namespace @state-atom)))
    (testing "deselects all namespaces when they are all selected"
      (toggle-all-namespaces! state-atom)
      (is (= #{} (selected-namespaces @state-atom)))
      (is (nil? (:selected-namespace @state-atom))))))

(defn- namespace-chip-mouse-event-handler
  [state-atom namespace _node event]
  (let [clicked? (and (= :mouse-clicked (:type event))
                      (not= :going-down (:handling-phase event)))]
    (when clicked?
      (cond
        (and (:shift event) (chip/command-click? event))
        (toggle-all-namespaces! state-atom)

        (chip/command-click? event)
        (toggle-namespace-filter! state-atom namespace)

        :else
        (select-namespace! state-atom namespace)))
    (if clicked?
      :stop
      event)))

(deftest test-namespace-chip-click-selects-the-namespace
  (let [state-atom (dependable-atom/atom {:vars [["example.a" "x"]
                                                 ["example.b" "y"]]
                                          :selected-index 1
                                          :selected-var ["example.a" "x"]
                                          :selected-tag-id 2
                                          :selected-tag-ids #{2}
                                          :selection-depth 1
                                          :version 0})
        event {:type :mouse-clicked
               :handling-phase :on-target}]
    (testing "a plain click selects only the namespace and deselects the tags"
      (is (= :stop
             (namespace-chip-mouse-event-handler state-atom "example.a" nil event)))
      (is (= "example.a" (:selected-namespace @state-atom)))
      (is (= #{"example.a"} (selected-namespaces @state-atom)))
      (is (nil? (:selected-var @state-atom)))
      (is (= #{} (:selected-tag-ids @state-atom)))
      (is (nil? (:selected-tag-id @state-atom))))
    (testing "a command click adds the namespace to the filter"
      (swap! state-atom assoc :selected-tag-id 2 :selected-tag-ids #{2})
      (namespace-chip-mouse-event-handler state-atom "example.b" nil
                                          (assoc event :meta true))
      (is (= #{"example.a" "example.b"} (selected-namespaces @state-atom)))
      (is (nil? (:selected-namespace @state-atom)))
      (is (= #{2} (:selected-tag-ids @state-atom))))
    (testing "a shift command click toggles all namespaces"
      (namespace-chip-mouse-event-handler state-atom "example.a" nil
                                          (assoc event :meta true :shift true))
      (is (= #{} (selected-namespaces @state-atom)))
      (is (nil? (:selected-namespace @state-atom)))
      (namespace-chip-mouse-event-handler state-atom "example.a" nil
                                          (assoc event :meta true :shift true))
      (is (= #{"example.a" "example.b"} (selected-namespaces @state-atom)))
      (is (nil? (:selected-namespace @state-atom))))
    (testing "a selected namespace is deselected by clicking it again"
      (namespace-chip-mouse-event-handler state-atom "example.a" nil event)
      (is (= #{"example.b"} (selected-namespaces @state-atom)))
      (namespace-chip-mouse-event-handler state-atom "example.b" nil event)
      (is (= #{} (selected-namespaces @state-atom)))
      (is (nil? (:selected-namespace @state-atom))))))

(defn- create-namespace-chip
  [state-atom namespace color selected? font]
  (chip/node [:namespace namespace]
             color
             selected?
             (chip/text namespace chip/text-color font)
             (fn [node event]
               (namespace-chip-mouse-event-handler state-atom namespace node event))))

(defn namespace-filter-list
  "Returns the chips of the namespaces for filtering the graph. A plain click
  selects only the namespace, a command click adds the namespace to the
  selection and a shift command click toggles all namespaces."
  [state-atom namespace-colors font]
  (let [{:keys [vars]} @state-atom
        selected (selected-namespaces @state-atom)]
    (layouts/with-margins 0 0 8 0
      (apply layouts/flow
             (map (fn [namespace]
                    [create-namespace-chip state-atom namespace
                     (get namespace-colors namespace fallback-color)
                     (contains? selected namespace)
                     font])
                  (namespaces vars))))))

(deftest test-namespace-filter-list-contains-a-chip-for-each-namespace
  (let [state-atom (dependable-atom/atom {:vars [["example.b" "x"]
                                                 ["example.a" "y"]]
                                          :selected-namespaces #{"example.a"}})
        view-calls (-> (namespace-filter-list state-atom
                                              {"example.a" [0.7 0.2 0.2]
                                               "example.b" [0.2 0.7 0.2]}
                                              (visuals/default-font))
                       :children
                       first
                       :children)]
    (is (= [create-namespace-chip create-namespace-chip]
           (map first view-calls)))
    (is (= [true false]
           (map #(nth % 4) view-calls)))))
