(ns clojure-scope.var-metadata
  "Metadata about the vars that clj-kondo analysed: the form that defines the
  var, its visibility and the number of source code lines of its definition."
  (:require
   [clojure.string :as string]
   [clojure.test :refer [deftest is testing]]))

(defn defining-form
  "Returns the name of the form that defines the var, for example defn, def or
  defmacro. Returns nil when the definition does not tell the form."
  [var-definition]
  (when-let [defined-by (:defined-by var-definition)]
    (let [defined-by (str defined-by)]
      (last (string/split defined-by #"/")))))

(deftest test-defining-form
  (is (= "defn" (defining-form {:defined-by "clojure.core/defn"})))
  (is (= "defmacro" (defining-form {:defined-by "clojure.core/defmacro"})))
  (is (= "deftest" (defining-form {:defined-by "clojure.test/deftest"})))
  (is (nil? (defining-form {}))))

(defn visibility
  "Returns public or private according to the privacy of the var definition."
  [var-definition]
  (if (:private var-definition)
    "private"
    "public"))

(deftest test-visibility
  (is (= "public" (visibility {})))
  (is (= "public" (visibility {:private false})))
  (is (= "private" (visibility {:private true}))))

(defn line-count
  "Returns the number of source code lines in the var definition."
  [{:keys [start-line end-line]}]
  (when (and start-line end-line)
    (inc (- (long end-line) (long start-line)))))

(deftest test-line-count
  (is (= 1 (line-count {:start-line 10 :end-line 10})))
  (is (= 5 (line-count {:start-line 10 :end-line 14})))
  (is (nil? (line-count {:start-line 10}))))

(defn metadata-for-definition
  "Returns the metadata that the graph shows about a var."
  [var-definition]
  {:defining-form (defining-form var-definition)
   :visibility (visibility var-definition)
   :line-count (line-count var-definition)})

(deftest test-metadata-for-definition
  (is (= {:defining-form "defn"
          :visibility "private"
          :line-count 3}
         (metadata-for-definition {:defined-by "clojure.core/defn-"
                                   :private true
                                   :start-line 4
                                   :end-line 6}))))

(defn metadata-by-var
  "Returns a map from a var to its metadata."
  [var-definitions]
  (into {}
        (map (fn [var-definition]
               [[(str (:namespace var-definition))
                 (str (:name var-definition))]
                (metadata-for-definition var-definition)]))
        var-definitions))

(deftest test-metadata-by-var
  (is (= {["example.a" "x"] {:defining-form "defn"
                             :visibility "public"
                             :line-count 2}
          ["example.a" "y"] {:defining-form "def"
                             :visibility "private"
                             :line-count 1}}
         (metadata-by-var [{:namespace "example.a"
                            :name "x"
                            :defined-by "clojure.core/defn"
                            :start-line 1
                            :end-line 2}
                           {:namespace "example.a"
                            :name "y"
                            :defined-by "clojure.core/def"
                            :private true
                            :start-line 4
                            :end-line 4}]))))

(defn namespace-var-counts
  "Returns the number of vars in every namespace."
  [vars]
  (frequencies (map first vars)))

(deftest test-namespace-var-counts
  (is (= {"example.a" 2 "example.b" 1}
         (namespace-var-counts [["example.a" "x"]
                                ["example.a" "y"]
                                ["example.b" "z"]])))
  (is (= {} (namespace-var-counts []))))
