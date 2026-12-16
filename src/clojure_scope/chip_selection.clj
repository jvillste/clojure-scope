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
   :defining-forms #{}
   :visibilities #{}
   :disabled-tag-ids #{}
   :disabled-namespaces #{}
   :disabled-defining-forms #{}
   :disabled-visibilities #{}})

(def ^:private default-selections-by-tab
  "The filter tab hides tests by default by disabling the defining form that
  defines them."
  {:filters {:disabled-defining-forms #{"deftest"}}})

(defn- default-selection-for-tab
  [tab]
  (merge default-selection
         (get default-selections-by-tab tab)))

(defn selection
  "Returns the chip selection of the tab. The disabled sets are used only by
  the filter tab."
  [state tab]
  (merge (default-selection-for-tab tab)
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

(defn defining-forms
  "Returns the selected defining forms of the tab."
  [state tab]
  (:defining-forms (selection state tab)))

(defn visibilities
  "Returns the selected visibilities of the tab."
  [state tab]
  (:visibilities (selection state tab)))

(defn disabled-defining-forms
  "Returns the disabled defining forms of the tab."
  [state tab]
  (:disabled-defining-forms (selection state tab)))

(defn disabled-visibilities
  "Returns the disabled visibilities of the tab."
  [state tab]
  (:disabled-visibilities (selection state tab)))

(defn- update-selection
  [state tab update-function]
  (update-in state [:chip-selections tab]
             (fn [selection]
               (update-function (merge (default-selection-for-tab tab)
                                       selection)))))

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

(defn with-selected-defining-forms
  "Sets the selected defining forms of the tab. A selected form is not
  disabled."
  [state tab defining-forms]
  (let [defining-forms (set defining-forms)]
    (update-selection state tab
                      (fn [selection]
                        (-> selection
                            (assoc :defining-forms defining-forms)
                            (update :disabled-defining-forms
                                    set/difference defining-forms))))))

(defn with-disabled-defining-forms
  "Sets the disabled defining forms of the tab. A disabled form is not
  selected."
  [state tab disabled-defining-forms]
  (let [disabled-defining-forms (set disabled-defining-forms)]
    (update-selection state tab
                      (fn [selection]
                        (-> selection
                            (assoc :disabled-defining-forms disabled-defining-forms)
                            (update :defining-forms
                                    set/difference disabled-defining-forms))))))

(defn with-selected-visibilities
  "Sets the selected visibilities of the tab. A selected visibility is not
  disabled."
  [state tab visibilities]
  (let [visibilities (set visibilities)]
    (update-selection state tab
                      (fn [selection]
                        (-> selection
                            (assoc :visibilities visibilities)
                            (update :disabled-visibilities
                                    set/difference visibilities))))))

(defn with-disabled-visibilities
  "Sets the disabled visibilities of the tab. A disabled visibility is not
  selected."
  [state tab disabled-visibilities]
  (let [disabled-visibilities (set disabled-visibilities)]
    (update-selection state tab
                      (fn [selection]
                        (-> selection
                            (assoc :disabled-visibilities disabled-visibilities)
                            (update :visibilities
                                    set/difference disabled-visibilities))))))

(defn clear
  "Clears all chip selections of the tab, including the disabled chips, and
  restores the tab's default selection."
  [state tab]
  (assoc-in state [:chip-selections tab] (default-selection-for-tab tab)))

(deftest test-selection-is-empty-by-default
  (testing "an unknown tab has an empty selection"
    (is (= #{}
           (tag-ids {} :group-layout)
           (namespaces {} :group-layout)
           (disabled-tag-ids {} :filters)
           (disabled-namespaces {} :filters)))))

(deftest test-tests-are-hidden-by-default-on-the-filter-tab
  (is (= #{"deftest"} (disabled-defining-forms {} :filters)))
  (is (= #{} (disabled-defining-forms {} :group-layout)))
  (testing "updating another filter keeps tests hidden"
    (let [state (with-selected-defining-forms {} :filters #{"defn"})]
      (is (= #{"deftest"} (disabled-defining-forms state :filters)))))
  (testing "clearing the filter tab restores tests hidden by default"
    (let [state (-> {}
                    (with-disabled-defining-forms :filters #{"deftest" "defn"})
                    (clear :filters))]
      (is (= #{"deftest"} (disabled-defining-forms state :filters)))))
  (testing "selecting deftest enables tests"
    (let [state (with-selected-defining-forms {} :filters #{"deftest"})]
      (is (= #{"deftest"} (defining-forms state :filters)))
      (is (= #{} (disabled-defining-forms state :filters))))))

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

(deftest test-defining-form-selections
  (let [state (-> {}
                  (with-selected-defining-forms :filters #{"defn" "def"})
                  (with-disabled-defining-forms :filters #{"def"}))]
    (is (= #{"defn"} (defining-forms state :filters)))
    (is (= #{"def"} (disabled-defining-forms state :filters)))
    (testing "selecting a disabled form enables it"
      (let [state (with-selected-defining-forms state :filters #{"def"})]
        (is (= #{"def"} (defining-forms state :filters)))
        (is (= #{} (disabled-defining-forms state :filters)))))))

(deftest test-visibility-selections
  (let [state (-> {}
                  (with-selected-visibilities :group-layout #{"public"})
                  (with-disabled-visibilities :filters #{"private"}))]
    (is (= #{"public"} (visibilities state :group-layout)))
    (is (= #{} (visibilities state :filters)))
    (is (= #{"private"} (disabled-visibilities state :filters)))))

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
