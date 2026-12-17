(ns clojure-scope.state
  "The part of the application state that is saved on disk. The state is saved
  as EDN into the file named by file-name."
  (:require
   [clojure.edn :as edn]
   [clojure.java.io :as io]
   [clojure.test :refer [deftest is testing use-fixtures]]
   [fungl.dependable-atom :as dependable-atom]))

(defn initial-state
  []
  {:tags []
   :next-tag-id 0
   :tag-associations {}})

(def state-atom
  (dependable-atom/atom "state-atom" (initial-state)))

(def file-name
  (atom "state.edn"))

(defn save-state!
  "Writes the contents of the state atom into the file named by file-name."
  []
  (spit @file-name (pr-str @state-atom)))

(defn swap-and-save!
  "Swaps the state atom with the given function and arguments and writes the new
  state into the file."
  [function & arguments]
  (let [new-state (apply swap! state-atom function arguments)]
    (save-state!)
    new-state))

(defn load-state!
  "Replaces the state atom with the state in the file named by file-name.
  Uses the initial state when the file does not exist."
  []
  (let [file (io/file @file-name)]
    (reset! state-atom
            (merge (initial-state)
                   (when (.exists file)
                     (edn/read-string (slurp file)))))))

(defn- with-temporary-state-file
  [test-function]
  (let [file (java.io.File/createTempFile "clojure-scope-state" ".edn")
        previous-file-name @file-name
        previous-state @state-atom]
    (try
      (reset! file-name (.getPath file))
      (reset! state-atom (initial-state))
      (test-function)
      (finally
        (reset! file-name previous-file-name)
        (reset! state-atom previous-state)
        (.delete file)))))

(use-fixtures :each with-temporary-state-file)

(deftest test-save-state!
  (reset! state-atom {:tags [{:id 0 :label "first"}]
                      :next-tag-id 1
                      :tag-associations {["example" "var"] #{0}}})
  (save-state!)
  (is (= @state-atom
         (edn/read-string (slurp @file-name)))))

(deftest test-swap-and-save!
  (reset! state-atom (initial-state))
  (let [new-state (swap-and-save! update :next-tag-id inc)]
    (testing "returns and stores the new state"
      (is (= 1 (:next-tag-id new-state)))
      (is (= 1 (:next-tag-id @state-atom))))
    (testing "writes the new state into the file"
      (is (= 1 (:next-tag-id (edn/read-string (slurp @file-name))))))))

(deftest test-load-state!
  (spit @file-name (pr-str {:tags [{:id 3 :label "loaded"}]
                            :next-tag-id 4
                            :tag-associations {}}))
  (reset! state-atom {:tags [{:id 9 :label "stale"}]
                      :next-tag-id 9
                      :tag-associations {}})
  (load-state!)
  (is (= [{:id 3 :label "loaded"}] (:tags @state-atom)))
  (is (= 4 (:next-tag-id @state-atom))))

(deftest test-load-state!-resets-the-state-when-there-is-no-file
  (.delete (io/file @file-name))
  (reset! state-atom {:tags [{:id 0 :label "stale"}]
                      :next-tag-id 7
                      :tag-associations {["example" "var"] #{0}}})
  (load-state!)
  (is (= (initial-state) @state-atom)))
