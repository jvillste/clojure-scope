(ns clojure-scope.tag
  "Tags for the vars of the dependency graph. A tag has a unique numeric id and
  a label. The vars associated with a tag are stored in the :tag-associations
  map of the application state, from a var to the set of its tag ids."
  (:require
   [clojure-scope.chip :as chip]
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
(def ^:private default-label "new tag")
(def ^:private fallback-color [0.5 0.5 0.5])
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
                                    0.35)]))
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

(defn- child-tags-by-id
  "Returns a map from a tag id to the tags that have it as a parent."
  [tags]
  (reduce (fn [children-by-id tag]
            (reduce (fn [children-by-id parent-tag-id]
                      (update children-by-id parent-tag-id (fnil conj []) tag))
                    children-by-id
                    (:parent-tag-ids tag)))
          {}
          tags))

(defn child-tags
  "Returns the tags that have the given tag as a parent."
  [tags tag-id]
  (get (child-tags-by-id tags) tag-id []))

(deftest test-child-tags
  (let [tags [{:id 0 :label "parent"}
              {:id 1 :label "child" :parent-tag-ids #{0}}
              {:id 2 :label "other"}]]
    (is (= [{:id 1 :label "child" :parent-tag-ids #{0}}]
           (child-tags tags 0)))
    (is (= [] (child-tags tags 2)))))

(defn with-descendant-tag-ids
  "Returns the given tag ids together with the ids of all the tags that are
  tagged with them transitively."
  [tags tag-ids]
  (let [children-by-id (child-tags-by-id tags)]
    (loop [pending (seq tag-ids)
           found (set tag-ids)]
      (if-let [tag-id (first pending)]
        (let [new-child-ids (remove found (map :id (get children-by-id tag-id)))]
          (recur (concat (rest pending) new-child-ids)
                 (into found new-child-ids)))
        found))))

(deftest test-with-descendant-tag-ids
  (let [tags [{:id 0 :label "feature"}
              {:id 1 :label "graph" :parent-tag-ids #{0}}
              {:id 2 :label "layout" :parent-tag-ids #{1}}
              {:id 3 :label "tagging" :parent-tag-ids #{0}}
              {:id 4 :label "other"}]]
    (is (= #{0 1 2 3} (with-descendant-tag-ids tags #{0})))
    (is (= #{1 2} (with-descendant-tag-ids tags #{1})))
    (is (= #{2} (with-descendant-tag-ids tags #{2})))
    (is (= #{0 1 2 3 4} (with-descendant-tag-ids tags #{0 4})))
    (is (= #{} (with-descendant-tag-ids tags #{}))))
  (testing "a cycle does not loop forever"
    (let [tags [{:id 0 :label "first" :parent-tag-ids #{1}}
                {:id 1 :label "second" :parent-tag-ids #{0}}]]
      (is (= #{0 1} (with-descendant-tag-ids tags #{0}))))))

(defn- tags-with-parent-tag-ids
  [tags tag-id parent-tag-ids]
  (mapv (fn [tag]
          (if (= (:id tag) tag-id)
            (if (empty? parent-tag-ids)
              (dissoc tag :parent-tag-ids)
              (assoc tag :parent-tag-ids parent-tag-ids))
            tag))
        tags))

(defn toggle-parent-tag
  "Adds the parent tag to the tag or removes it when the tag already has the
  parent. A relation that would make a cycle in the tag hierarchy is not
  added."
  [tags parent-tag-id child-tag-id]
  (let [child-tag (some (fn [tag]
                          (when (= (:id tag) child-tag-id)
                            tag))
                        tags)
        parent-tag-ids (set (:parent-tag-ids child-tag))]
    (cond
      (nil? child-tag)
      tags

      (contains? parent-tag-ids parent-tag-id)
      (tags-with-parent-tag-ids tags child-tag-id (disj parent-tag-ids parent-tag-id))

      (or (= parent-tag-id child-tag-id)
          (contains? (with-descendant-tag-ids tags #{child-tag-id}) parent-tag-id))
      tags

      :else
      (tags-with-parent-tag-ids tags child-tag-id (conj parent-tag-ids parent-tag-id)))))

(deftest test-toggle-parent-tag
  (let [tags [{:id 0 :label "parent"}
              {:id 1 :label "child"}
              {:id 2 :label "grand child"}]]
    (testing "adds and removes a parent"
      (let [tags-with-parent (toggle-parent-tag tags 0 1)]
        (is (= [{:id 0 :label "parent"}
                {:id 1 :label "child" :parent-tag-ids #{0}}
                {:id 2 :label "grand child"}]
               tags-with-parent))
        (is (= tags (toggle-parent-tag tags-with-parent 0 1)))))
    (testing "does not make a tag its own parent"
      (is (= tags (toggle-parent-tag tags 1 1))))
    (testing "does not add a cycle"
      (let [tags-with-parent (toggle-parent-tag tags 0 1)
            tags-with-grand-parent (toggle-parent-tag tags-with-parent 1 2)]
        (is (= tags-with-grand-parent
               (toggle-parent-tag tags-with-grand-parent 2 0)))))
    (testing "ignores an unknown tag"
      (is (= tags (toggle-parent-tag tags 0 7))))))

(defn- root-tags
  "Returns the tags that do not have an existing parent tag."
  [tags]
  (let [tag-ids (set (map :id tags))]
    (filterv (fn [tag]
               (not-any? tag-ids (:parent-tag-ids tag)))
             tags)))

(defn- tag-subtree
  [children-by-id path tag]
  {:tag tag
   :children (into []
                   (mapcat (fn [child]
                             (when-not (contains? (conj path (:id tag)) (:id child))
                               [(tag-subtree children-by-id
                                             (conj path (:id tag))
                                             child)])))
                   (get children-by-id (:id tag)))})

(defn- unlisted-tags
  "Returns the tags that are not in the forest, which happens when the parent
  relations of the tags form a cycle without a root tag."
  [trees tags]
  (let [listed-tag-ids (into #{}
                             (mapcat (fn [tree]
                                       (map (comp :id :tag)
                                            (tree-seq (comp seq :children)
                                                      :children
                                                      tree))))
                             trees)]
    (remove (fn [tag] (contains? listed-tag-ids (:id tag))) tags)))

(defn tag-forest
  "Returns the tags as a forest of nested tag maps. The children of a tag are
  under its :children key. A tag that has many parents shows up under every
  parent tag."
  [tags]
  (let [children-by-id (child-tags-by-id tags)
        trees (mapv (fn [tag]
                      (tag-subtree children-by-id #{} tag))
                    (root-tags tags))]
    (into trees
          (map (fn [tag] {:tag tag :children []}))
          (unlisted-tags trees tags))))

(deftest test-tag-forest
  (let [entries-of (fn [trees]
                     (letfn [(entries [depth tree]
                               (cons [depth (:id (:tag tree))]
                                     (mapcat (fn [child]
                                               (entries (inc depth) child))
                                             (:children tree))))]
                       (mapcat (fn [tree]
                                 (entries 0 tree))
                               trees)))]
    (is (= [] (tag-forest [])))
    (let [tags [{:id 0 :label "feature"}
                {:id 1 :label "graph" :parent-tag-ids #{0}}
                {:id 2 :label "layout" :parent-tag-ids #{1}}
                {:id 3 :label "tagging" :parent-tag-ids #{0}}
                {:id 4 :label "other"}]]
      (is (= [[0 0] [1 1] [2 2] [1 3] [0 4]]
             (entries-of (tag-forest tags)))))
    (testing "a tag with many parents shows up under every parent"
      (let [tags [{:id 0 :label "first"}
                  {:id 1 :label "second"}
                  {:id 2 :label "shared" :parent-tag-ids #{0 1}}]]
        (is (= [[0 0] [1 2] [0 1] [1 2]]
               (entries-of (tag-forest tags))))))
    (testing "tags in a cycle are shown at the root level"
      (let [tags [{:id 0 :label "first" :parent-tag-ids #{1}}
                  {:id 1 :label "second" :parent-tag-ids #{0}}]]
        (is (= [[0 0] [0 1]]
               (entries-of (tag-forest tags))))))))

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
  "Returns the indices of the vars that are associated with any of the given
  tags. A var matches a tag when it is associated with the tag or with any tag
  that is tagged with the tag transitively. With no tag ids, returns every
  var."
  ([vars tag-associations tag-ids]
   (tag-var-indices-for-tag-ids vars tag-associations [] tag-ids))
  ([vars tag-associations tags tag-ids]
   (let [tag-groups (mapv (fn [tag-id]
                            (with-descendant-tag-ids tags #{tag-id}))
                          tag-ids)]
     (into #{}
           (keep-indexed (fn [index var]
                           (let [var-tag-ids (get tag-associations var #{})]
                             (when (or (empty? tag-groups)
                                       (some (fn [tag-group]
                                               (some var-tag-ids tag-group))
                                             tag-groups))
                               index))))
           vars))))

(deftest test-tag-var-indices-for-tag-ids
  (let [vars [["example.a" "x"] ["example.a" "y"] ["example.b" "z"]]
        associations {["example.a" "x"] #{1 2}
                      ["example.a" "y"] #{1}
                      ["example.b" "z"] #{2}}]
    (is (= #{0 1} (tag-var-indices-for-tag-ids vars associations #{1})))
    (is (= #{0 2} (tag-var-indices-for-tag-ids vars associations #{2})))
    (testing "a var that is associated with any of the tags is included"
      (is (= #{0 1 2} (tag-var-indices-for-tag-ids vars associations #{1 2}))))
    (is (= #{0 1 2} (tag-var-indices-for-tag-ids vars associations #{})))
    (is (= #{} (tag-var-indices-for-tag-ids vars associations #{3})))))

(deftest test-tag-var-indices-for-tag-ids-with-parent-tags
  (let [vars [["example.a" "x"] ["example.a" "y"] ["example.b" "z"]]
        tags [{:id 0 :label "feature"}
              {:id 1 :label "graph" :parent-tag-ids #{0}}
              {:id 2 :label "layout" :parent-tag-ids #{1}}]
        associations {["example.a" "x"] #{2}
                      ["example.a" "y"] #{1}
                      ["example.b" "z"] #{3}}]
    (testing "a parent tag matches the vars tagged with its descendants"
      (is (= #{0 1}
             (tag-var-indices-for-tag-ids vars associations tags #{0})))
      (is (= #{0 1}
             (tag-var-indices-for-tag-ids vars associations tags #{1})))
      (is (= #{0}
             (tag-var-indices-for-tag-ids vars associations tags #{2}))))
    (testing "a var that matches any selected tag is included"
      (is (= #{0 1}
             (tag-var-indices-for-tag-ids vars associations tags #{0 1})))
      (is (= #{0 1 2}
             (tag-var-indices-for-tag-ids vars associations tags #{0 3}))))
    (testing "a tag without descendants matches only itself"
      (is (= #{2}
             (tag-var-indices-for-tag-ids vars associations tags #{3}))))))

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
  "Selects only the given tag and deselects all the other tags and the
  namespaces. A selected tag is deselected instead. Clears the selected var."
  [state-atom tag-id]
  (if (contains? (selected-tag-ids @state-atom) tag-id)
    (update-selected-tag-ids! state-atom
                              (fn [tag-ids]
                                (disj tag-ids tag-id)))
    (swap! state-atom
           (fn [state]
             (-> state
                 (assoc :selected-index nil
                        :selected-var nil
                        :selection-depth 0
                        :selected-tag-ids #{tag-id}
                        :selected-tag-id tag-id
                        :selected-namespace nil
                        :selected-namespaces #{})
                 (update :version inc))))))

(deftest test-select-tag
  (let [state-atom (dependable-atom/atom {:selected-index 2
                                          :selected-var ["example" "var"]
                                          :selected-tag-id nil
                                          :selected-tag-ids #{}
                                          :selected-namespace "example.a"
                                          :selected-namespaces #{"example.a"}
                                          :selection-depth 1
                                          :version 0})]
    (select-tag! state-atom 4)
    (is (= {:selected-index nil
            :selected-var nil
            :selected-tag-id 4
            :selected-tag-ids #{4}
            :selected-namespace nil
            :selected-namespaces #{}
            :selection-depth 0}
           (select-keys @state-atom [:selected-index
                                     :selected-var
                                     :selected-tag-id
                                     :selected-tag-ids
                                     :selected-namespace
                                     :selected-namespaces
                                     :selection-depth])))
    (testing "a selected tag is deselected"
      (select-tag! state-atom 4)
      (is (= #{}
             (selected-tag-ids @state-atom)))
      (is (nil? (:selected-tag-id @state-atom))))))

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

(defn- toggle-tag-tree-filter!
  "Selects the tag and all its transitive child tags. When they are all
  selected already, deselects them all."
  [state-atom tag-id]
  (let [tree-tag-ids (with-descendant-tag-ids (:tags @state-atom) #{tag-id})]
    (update-selected-tag-ids!
     state-atom
     (fn [selected-tag-ids]
       (if (every? selected-tag-ids tree-tag-ids)
         (apply disj selected-tag-ids tree-tag-ids)
         (into selected-tag-ids tree-tag-ids))))))

(deftest test-toggle-tag-tree-filter
  (let [state-atom (dependable-atom/atom
                    {:tags [{:id 0 :label "parent"}
                            {:id 1 :label "child" :parent-tag-ids #{0}}
                            {:id 2 :label "grand child" :parent-tag-ids #{1}}
                            {:id 3 :label "other"}]
                     :selected-tag-ids #{3}
                     :version 0})]
    (testing "selects the tag and all its transitive children"
      (toggle-tag-tree-filter! state-atom 0)
      (is (= #{0 1 2 3} (selected-tag-ids @state-atom)))
      (is (nil? (:selected-tag-id @state-atom))))
    (testing "deselects the subtree when it is selected already"
      (toggle-tag-tree-filter! state-atom 1)
      (is (= #{0 3} (selected-tag-ids @state-atom))))
    (testing "selects the subtree again when only a part of it is selected"
      (toggle-tag-tree-filter! state-atom 0)
      (is (= #{0 1 2 3} (selected-tag-ids @state-atom))))
    (testing "deselects the whole subtree when it is selected"
      (toggle-tag-tree-filter! state-atom 0)
      (is (= #{3} (selected-tag-ids @state-atom))))))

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

(defn- toggle-parent-tag!
  "Makes the parent tag a parent of the tag or removes the parent relation
  when it already exists."
  [state-atom parent-tag-id child-tag-id]
  (swap-tag-state! state-atom
                   (fn [state]
                     (-> state
                         (update :tags toggle-parent-tag parent-tag-id child-tag-id)
                         (update :version inc)))))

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

(defn- filter-chip-mouse-event-handler
  [state-atom tag _node event]
  (let [clicked? (and (= :mouse-clicked (:type event))
                      (not= :going-down (:handling-phase event)))
        parent-tag-id (:selected-tag-id @state-atom)]
    (when clicked?
      (cond
        (and (:shift event) (chip/command-click? event))
        (toggle-tag-tree-filter! state-atom (:id tag))

        (and (:shift event) parent-tag-id)
        (toggle-parent-tag! state-atom parent-tag-id (:id tag))

        (chip/command-click? event)
        (toggle-tag-filter! state-atom (:id tag))

        :else
        (select-tag! state-atom (:id tag))))
    (if clicked?
      :stop
      event)))

(deftest test-shift-command-click-filter-chip-selects-the-tag-tree
  (let [state-atom (dependable-atom/atom {:tags [{:id 0 :label "parent"}
                                                 {:id 1 :label "child" :parent-tag-ids #{0}}
                                                 {:id 2 :label "other"}]
                                          :selected-tag-ids #{2}
                                          :version 0})
        event {:type :mouse-clicked
               :shift true
               :meta true
               :handling-phase :on-target}]
    (is (= :stop (filter-chip-mouse-event-handler state-atom
                                                  {:id 0 :label "parent"}
                                                  nil
                                                  event)))
    (is (= #{0 1 2} (selected-tag-ids @state-atom)))
    (testing "a second shift command click deselects the tag tree"
      (filter-chip-mouse-event-handler state-atom
                                       {:id 0 :label "parent"}
                                       nil
                                       event)
      (is (= #{2} (selected-tag-ids @state-atom))))))

(deftest test-shift-click-filter-chip-makes-the-tag-a-child-of-the-selected-tag
  (let [state-atom (dependable-atom/atom {:tags [{:id 0 :label "parent"}
                                                 {:id 1 :label "child"}]
                                          :selected-tag-id 0
                                          :selected-tag-ids #{0}
                                          :version 0})
        event {:type :mouse-clicked
               :shift true
               :handling-phase :on-target}]
    (is (= :stop (filter-chip-mouse-event-handler state-atom
                                                  {:id 1 :label "child"}
                                                  nil
                                                  event)))
    (is (= [{:id 0 :label "parent"}
            {:id 1 :label "child" :parent-tag-ids #{0}}]
           (:tags @state-atom)))
    (testing "a second shift click removes the parent relation"
      (filter-chip-mouse-event-handler state-atom
                                       {:id 1 :label "child"}
                                       nil
                                       event)
      (is (= [{:id 0 :label "parent"}
              {:id 1 :label "child"}]
             (:tags @state-atom))))))

(defn- graph-chip-mouse-event-handler
  [state-atom tag _node event]
  ;; The click is handled only when the chip is the target of the click, so
  ;; that a panel drawn on top of the graph gets the click instead.
  (let [clicked? (and (= :mouse-clicked (:type event))
                      (not= :going-down (:handling-phase event)))]
    (when clicked?
      (cond
        (and (:shift event) (chip/command-click? event))
        (toggle-tag-tree-filter! state-atom (:id tag))

        (chip/command-click? event)
        (toggle-tag-filter! state-atom (:id tag))

        :else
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
                                          :selected-namespaces #{"example.a"}
                                          :version 0})]
    (is (= :stop
           (graph-chip-mouse-event-handler state-atom
                                           {:id 2 :label "tag"}
                                           nil
                                           {:type :mouse-clicked
                                            :meta true
                                            :handling-phase :on-target})))
    (is (= #{1 2} (selected-tag-ids @state-atom)))
    (is (= #{"example.a"} (:selected-namespaces @state-atom)))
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
  (chip/node [:tag (:id tag)]
             color
             true
             (chip/text (:label tag) chip/text-color font)
             (fn [node event]
               (graph-chip-mouse-event-handler state-atom tag node event))))

(defn- create-filter-chip
  [state-atom tag color selected? font]
  (chip/node [:tag (:id tag)]
             color
             selected?
             (chip/text (:label tag) chip/text-color font)
             (fn [node event]
               (filter-chip-mouse-event-handler state-atom tag node event))))

(defn- create-list-chip
  [state-atom tag color selected? font]
  (let [editing? (= (:id tag) (:editing-tag-id @state-atom))]
    (chip/node [:tag (:id tag)]
               color
               selected?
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
        editor (-> chip :children first :children second)]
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
        editor (-> chip :children first :children second)]
    (is (true? (:editing? (nth editor 3))))))

(defn- create-add-tag-button
  [state-atom font]
  (assoc (layouts/with-margin chip/outer-margin
           (layouts/box add-button-margin
                        (visuals/rectangle-2 :fill-color add-button-color
                                             :corner-arc-radius chip/corner-arc-radius)
                        (chip/text "+" chip/text-color font)))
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

(def ^:private tag-hierarchy-indent 16)

(defn- tag-tree-node
  "Returns the chip of the tag and the chips of its children indented under
  it."
  [chip-for-tag tree]
  (layouts/vertically-2 {}
                        (chip-for-tag (:tag tree))
                        (when (seq (:children tree))
                          (layouts/with-margins 0 0 0 tag-hierarchy-indent
                            (apply layouts/vertically-2 {}
                                   (map (partial tag-tree-node chip-for-tag)
                                        (:children tree)))))))

(defn- tag-hierarchy
  "Returns the tags laid out as a forest of trees. The children of a tag are
  indented under the tag and a tag that has many parents shows up under every
  parent."
  [trees chip-for-tag]
  (map (partial tag-tree-node chip-for-tag) trees))

(defn tag-list
  "Returns the chips of the tags and the button that adds a tag. The tags are
  shown hierarchically. The chips of the tags associated with the selected
  var are highlighted."
  [state-atom font]
  (let [{:keys [tags tag-associations selected-var]} @state-atom
        colors (tag-colors tags)
        associated-tag-ids (get tag-associations selected-var #{})]
    (layouts/with-margins 0 0 8 0
      (apply layouts/flow
             (concat
              (tag-hierarchy
               (tag-forest tags)
               (fn [tag]
                 [create-list-chip state-atom tag
                  (get colors (:id tag) fallback-color)
                  (contains? associated-tag-ids (:id tag))
                  font]))
              [[create-add-tag-button state-atom font]])))))

(defn tag-filter-list
  "Returns the chips of all tags for filtering the graph. The tags are shown
  hierarchically. A plain click selects only the tag, a command click adds the
  tag to the selection, a shift click makes the tag a child of the selected tag
  and a shift command click toggles the tag and all its transitive child tags."
  [state-atom font]
  (let [{:keys [tags]} @state-atom
        colors (tag-colors tags)
        selected-ids (selected-tag-ids @state-atom)]
    (layouts/with-margins 0 0 8 0
      (apply layouts/flow
             (tag-hierarchy
              (tag-forest tags)
              (fn [tag]
                [create-filter-chip state-atom tag
                 (get colors (:id tag) fallback-color)
                 (contains? selected-ids (:id tag))
                 font]))))))

(deftest test-tag-filter-list-contains-a-chip-for-each-tag
  (let [state-atom (dependable-atom/atom {:tags [{:id 0 :label "first"}
                                                 {:id 1 :label "second"}]
                                          :selected-tag-ids #{1}})
        tree-nodes (-> (tag-filter-list state-atom (visuals/default-font))
                       :children
                       first
                       :children)
        view-calls (map (comp first :children) tree-nodes)]
    (is (= [create-filter-chip create-filter-chip]
           (map first view-calls)))
    (is (= [false true]
           (map #(nth % 4) view-calls)))))

(deftest test-tag-filter-list-shows-tags-hierarchically
  (let [state-atom (dependable-atom/atom {:tags [{:id 0 :label "feature"}
                                                 {:id 1 :label "child" :parent-tag-ids #{0}}]
                                          :selected-tag-ids #{}})
        tree-nodes (-> (tag-filter-list state-atom (visuals/default-font))
                       :children
                       first
                       :children)
        root-node (first tree-nodes)
        child-block (second (:children root-node))
        child-node (-> child-block :children first :children first)]
    (is (= 1 (count tree-nodes)))
    (is (= create-filter-chip (first (first (:children root-node)))))
    (is (= tag-hierarchy-indent (:left-margin child-block)))
    (is (= create-filter-chip (first (first (:children child-node)))))))

(deftest test-tag-list-contains-a-chip-for-each-tag-and-the-add-button
  (let [var ["example.namespace" "name"]
        state-atom (dependable-atom/atom {:tags [{:id 0 :label "first"}
                                                 {:id 1 :label "second"}]
                                          :tag-associations {var #{1}}
                                          :selected-var var
                                          :editing-tag-id nil})
        flow-children (-> (tag-list state-atom (visuals/default-font))
                          :children
                          first
                          :children)
        view-calls (mapv (fn [flow-child]
                           (if (vector? flow-child)
                             flow-child
                             (first (:children flow-child))))
                         flow-children)]
    (is (= [create-list-chip create-list-chip create-add-tag-button]
           (map first view-calls)))))
