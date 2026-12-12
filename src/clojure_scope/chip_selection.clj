(ns clojure-scope.chip-selection
  "The tag and namespace chip selections of the group layout tab and the
  filter tab. The group layout tab selects the groups that are laid out. The
  filter tab selects the chips that filter the visible vars and can also
  disable chips, which hides the vars that have them."
  (:require
   [clojure.set :as set]
   [clojure.test :refer [deftest is testing]]))

(def ^:private default-selection
  {:tag-ids #{}
   :namespaces #{}
   :disabled-tag-ids #{}
   :disabled-namespaces #{}})

(defn selection
  "Returns the chip selection of the tab. The disabled sets are used only by
  the filter tab."
  [state tab]
  (merge default-selection
         (get-in state [:chip-selections tab])))

(defn tag-ids
  "Returns the selected tag ids of the tab."
  [state tab]
  (:tag-ids (selection state tab)))

(defn namespaces
  "Returns the selected namespaces of the tab."
  [state tab]
  (:namespaces (selection state tab)))

(defn disabled-tag-ids
  "Returns the disabled tag ids of the tab."
  [state tab]
  (:disabled-tag-ids (selection state tab)))

(defn disabled-namespaces
  "Returns the disabled namespaces of the tab."
  [state tab]
  (:disabled-namespaces (selection state tab)))

(defn- update-selection
  [state tab update-function]
  (update-in state [:chip-selections tab]
             (fn [selection]
               (update-function (merge default-selection selection)))))

(defn with-selected-tag-ids
  "Sets the selected tag ids of the tab. A selected tag is not disabled."
  [state tab tag-ids]
  (let [tag-ids (set tag-ids)]
    (update-selection state tab
                      (fn [selection]
                        (-> selection
                            (assoc :tag-ids tag-ids)
                            (update :disabled-tag-ids set/difference tag-ids))))))

(defn with-selected-namespaces
  "Sets the selected namespaces of the tab. A selected namespace is not
  disabled."
  [state tab namespaces]
  (let [namespaces (set namespaces)]
    (update-selection state tab
                      (fn [selection]
                        (-> selection
                            (assoc :namespaces namespaces)
                            (update :disabled-namespaces set/difference namespaces))))))

(defn with-disabled-tag-ids
  "Sets the disabled tag ids of the tab. A disabled tag is not selected."
  [state tab disabled-tag-ids]
  (let [disabled-tag-ids (set disabled-tag-ids)]
    (update-selection state tab
                      (fn [selection]
                        (-> selection
                            (assoc :disabled-tag-ids disabled-tag-ids)
                            (update :tag-ids set/difference disabled-tag-ids))))))

(defn with-disabled-namespaces
  "Sets the disabled namespaces of the tab. A disabled namespace is not
  selected."
  [state tab disabled-namespaces]
  (let [disabled-namespaces (set disabled-namespaces)]
    (update-selection state tab
                      (fn [selection]
                        (-> selection
                            (assoc :disabled-namespaces disabled-namespaces)
                            (update :namespaces set/difference disabled-namespaces))))))

(defn clear
  "Clears all chip selections of the tab, including the disabled chips."
  [state tab]
  (assoc-in state [:chip-selections tab] default-selection))

(deftest test-selection-is-empty-by-default
  (testing "an unknown tab has an empty selection"
    (is (= #{}
           (tag-ids {} :group-layout)
           (namespaces {} :group-layout)
           (disabled-tag-ids {} :filters)
           (disabled-namespaces {} :filters)))))

(deftest test-with-selected-tag-ids
  (let [state (with-selected-tag-ids {} :filters #{1 2})]
    (is (= #{1 2} (tag-ids state :filters)))
    (is (= #{} (disabled-tag-ids state :filters)))))

(deftest test-with-disabled-tag-ids
  (let [state (-> {}
                  (with-selected-tag-ids :filters #{1 2})
                  (with-disabled-tag-ids :filters #{2 3}))]
    (is (= #{1} (tag-ids state :filters)))
    (is (= #{2 3} (disabled-tag-ids state :filters)))))

(deftest test-selecting-a-disabled-tag-enables-it
  (let [state (-> {}
                  (with-disabled-tag-ids :filters #{2})
                  (with-selected-tag-ids :filters #{2}))]
    (is (= #{2} (tag-ids state :filters)))
    (is (= #{} (disabled-tag-ids state :filters)))))

(deftest test-with-selected-namespaces
  (let [state (-> {}
                  (with-disabled-namespaces :filters #{"example.a"})
                  (with-selected-namespaces :filters #{"example.a"}))]
    (is (= #{"example.a"} (namespaces state :filters)))
    (is (= #{} (disabled-namespaces state :filters)))))

(deftest test-with-disabled-namespaces
  (let [state (-> {}
                  (with-selected-namespaces :filters #{"example.a" "example.b"})
                  (with-disabled-namespaces :filters #{"example.b"}))]
    (is (= #{"example.a"} (namespaces state :filters)))
    (is (= #{"example.b"} (disabled-namespaces state :filters)))))

(deftest test-selections-are-separate-per-tab
  (let [state (-> {}
                  (with-selected-tag-ids :group-layout #{1})
                  (with-selected-tag-ids :filters #{2}))]
    (is (= #{1} (tag-ids state :group-layout)))
    (is (= #{2} (tag-ids state :filters)))))

(deftest test-clear
  (let [state (-> {}
                  (with-selected-tag-ids :filters #{1})
                  (with-selected-namespaces :filters #{"example.a"})
                  (with-disabled-tag-ids :filters #{2})
                  (with-disabled-namespaces :filters #{"example.b"})
                  (clear :filters))]
    (is (= #{}
           (tag-ids state :filters)
           (namespaces state :filters)
           (disabled-tag-ids state :filters)
           (disabled-namespaces state :filters)))))
