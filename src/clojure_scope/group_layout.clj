(ns clojure-scope.group-layout
  "Layout of the dependency graph in groups. Every var belongs to a group. The
  vars of each group are laid out with the spring layout, and the groups are
  then laid out so that groups whose vars depend on each other end up near each
  other."
  (:require
   [clojure-scope.clodin-spring-layout :as clodin-spring-layout]
   [clojure-scope.tag :as tag]
   [clojure.test :refer [deftest is testing]])
  (:import
   (java.util Random)))

(def ^:private layout-iterations 2000)

(defn namespace-groups
  "Returns the namespace of every var."
  [vars]
  (mapv first vars))

(deftest test-namespace-groups
  (is (= ["example.a" "example.b" "example.a"]
         (namespace-groups [["example.a" "x"]
                            ["example.b" "y"]
                            ["example.a" "z"]])))
  (is (= [] (namespace-groups []))))

(defn leaf-tags-below
  "Returns the tags below the parent tag that do not have child tags. Returns
  the parent tag itself when it has no tags below it."
  [tags parent-tag-id]
  (let [descendant-tag-ids (disj (tag/with-descendant-tag-ids tags #{parent-tag-id})
                                 parent-tag-id)
        leaf-tags (filterv (fn [tag-definition]
                             (and (contains? descendant-tag-ids (:id tag-definition))
                                  (empty? (tag/child-tags tags (:id tag-definition)))))
                           tags)]
    (if (seq leaf-tags)
      leaf-tags
      (filterv (fn [tag-definition]
                 (= (:id tag-definition) parent-tag-id))
               tags))))

(deftest test-leaf-tags-below
  (let [tags [{:id 0 :label "parent"}
              {:id 1 :label "intermediate" :parent-tag-ids #{0}}
              {:id 2 :label "leaf" :parent-tag-ids #{1}}
              {:id 3 :label "other leaf" :parent-tag-ids #{0}}
              {:id 4 :label "unrelated"}]]
    (testing "returns the leaves of the subtree"
      (is (= [{:id 2 :label "leaf" :parent-tag-ids #{1}}
              {:id 3 :label "other leaf" :parent-tag-ids #{0}}]
             (leaf-tags-below tags 0))))
    (testing "returns a leaf parent tag itself"
      (is (= [{:id 3 :label "other leaf" :parent-tag-ids #{0}}]
             (leaf-tags-below tags 3))))
    (testing "returns nothing for an unknown tag"
      (is (= [] (leaf-tags-below tags 9))))))

(defn- leaf-tag-ids-below
  "Returns the ids of the leaf tags below any of the parent tags."
  [tags parent-tag-ids]
  (into #{}
        (map :id)
        (mapcat (fn [parent-tag-id]
                  (leaf-tags-below tags parent-tag-id))
                parent-tag-ids)))

(defn tag-groups-for-tag-ids
  "Returns the group of every var. The groups are the leaf tags below the
  parent tags and the parent tags themselves for the vars tagged directly with
  them. A var that belongs to many groups is put in the one with the smallest
  id. A var that does not belong to any group is put in the :ungrouped group."
  [vars tag-associations tags parent-tag-ids]
  (let [leaf-tag-ids (leaf-tag-ids-below tags parent-tag-ids)
        parent-tag-id-set (set parent-tag-ids)]
    (mapv (fn [var]
            (let [tag-ids (get tag-associations var #{})]
              (or (first (sort (filter leaf-tag-ids tag-ids)))
                  (first (sort (filter parent-tag-id-set tag-ids)))
                  :ungrouped)))
          vars)))

(defn tag-groups
  "Returns the group of every var. The groups are the leaf tags below the
  parent tag and the parent tag itself for the vars tagged directly with it. A
  var that belongs to many groups is put in the one with the smallest id. A var
  that does not belong to any group is put in the :ungrouped group."
  [vars tag-associations tags parent-tag-id]
  (tag-groups-for-tag-ids vars tag-associations tags [parent-tag-id]))

(deftest test-tag-groups
  (let [vars [["example.a" "x"] ["example.a" "y"] ["example.b" "z"] ["example.b" "w"]]
        tags [{:id 0 :label "parent"}
              {:id 1 :label "first leaf" :parent-tag-ids #{0}}
              {:id 2 :label "second leaf" :parent-tag-ids #{0}}]
        tag-associations {["example.a" "x"] #{1}
                          ["example.a" "y"] #{1 2}
                          ["example.b" "z"] #{0}
                          ["example.b" "w"] #{}}]
    (is (= [1 1 0 :ungrouped]
           (tag-groups vars tag-associations tags 0)))))

(deftest test-tag-groups-for-tag-ids
  (let [vars [["example.a" "x"] ["example.a" "y"] ["example.b" "z"]]
        tags [{:id 0 :label "first parent"}
              {:id 1 :label "first leaf" :parent-tag-ids #{0}}
              {:id 2 :label "second parent"}
              {:id 3 :label "second leaf" :parent-tag-ids #{2}}]
        tag-associations {["example.a" "x"] #{1}
                          ["example.a" "y"] #{3}
                          ["example.b" "z"] #{}}]
    (testing "groups the leaves below every parent tag"
      (is (= [1 3 :ungrouped]
             (tag-groups-for-tag-ids vars tag-associations tags [0 2]))))
    (testing "a var tagged directly with a parent tag is grouped under the parent tag"
      (is (= [1 3 0]
             (tag-groups-for-tag-ids
              vars
              (assoc tag-associations ["example.b" "z"] #{0})
              tags
              [0 2]))))
    (testing "a var is in the group with the smallest id"
      (is (= [1 1 :ungrouped]
             (tag-groups-for-tag-ids
              vars
              (assoc tag-associations ["example.a" "y"] #{1 3})
              tags
              [0 2]))))
    (testing "has no groups without parent tags"
      (is (= [:ungrouped :ungrouped :ungrouped]
             (tag-groups-for-tag-ids vars tag-associations tags []))))))

(defn- neighbours
  [node-count edges]
  (reduce (fn [neighbours [from-index to-index]]
            (-> neighbours
                (update from-index (fnil conj []) to-index)
                (update to-index (fnil conj []) from-index)))
          (vec (repeat node-count []))
          edges))

(defn- local-layout-positions
  "Lays a small graph out with the native spring layout and returns its
  positions."
  [node-count edges node-distance ^Random random]
  (let [layout (clodin-spring-layout/layout-buffers (neighbours node-count edges))]
    (try
      (clodin-spring-layout/write-positions!
       layout
       (clodin-spring-layout/random-initial-positions node-count node-distance random))
      (clodin-spring-layout/run-simulation! layout node-distance layout-iterations)
      (finally
        (.close (:arena layout))))))

(defn- centered-positions
  [positions]
  (if (empty? positions)
    []
    (let [node-count (count positions)
          centroid-x (/ (reduce + (map first positions)) node-count)
          centroid-y (/ (reduce + (map second positions)) node-count)]
      (mapv (fn [[x y]]
              [(- (double x) centroid-x)
               (- (double y) centroid-y)])
            positions))))

(defn- median-radius
  "Returns the median distance of the positions from the origin."
  [positions]
  (if (empty? positions)
    0.0
    (let [radii (vec (sort (map (fn [[x y]]
                                  (Math/hypot (double x) (double y)))
                                positions)))
          middle (quot (count radii) 2)]
      (if (odd? (count radii))
        (double (nth radii middle))
        (/ (+ (double (nth radii (dec middle)))
              (double (nth radii middle)))
           2.0)))))

(defn- scaled-to-radius
  "Returns the positions scaled so that their median distance from the
  origin is the given radius."
  [positions radius]
  (let [current-radius (median-radius positions)]
    (if (pos? current-radius)
      (let [scale (/ (double radius) current-radius)]
        (mapv (fn [[x y]]
                [(* scale (double x))
                 (* scale (double y))])
              positions))
      positions)))

(defn- position-distance
  [[first-x first-y] [second-x second-y]]
  (Math/hypot (- (double first-x) (double second-x))
              (- (double first-y) (double second-y))))

(defn- median-nearest-neighbor-distance
  "Returns the median distance from a position to its nearest other
  position."
  [positions]
  (if (< (count positions) 2)
    0.0
    (let [distances (vec (sort (map-indexed
                                (fn [index position]
                                  (apply min
                                         (keep (fn [[other-index other-position]]
                                                 (when (not= index other-index)
                                                   (position-distance position other-position)))
                                               (map-indexed vector positions))))
                                positions)))]
      (double (nth distances (quot (count distances) 2))))))

(defn group-layout-positions
  "Returns a vector of [x y] positions for node-count nodes. The groups vector
  gives the group of every node. Every group is laid out on its own, and the
  groups are then laid out so that groups with edges between them end up near
  each other."
  ([node-count edges groups node-distance]
   (group-layout-positions node-count edges groups node-distance (Random.)))
  ([node-count edges groups node-distance ^Random random]
   (if (zero? (long node-count))
     []
     (let [group-keys (sort-by str (distinct groups))
           group-index-by-key (zipmap group-keys (range))
           node-indices-by-group (group-by (fn [node-index]
                                             (group-index-by-key (nth groups node-index)))
                                           (range node-count))
           groups-data (mapv (fn [group-index]
                               (let [node-indices (vec (node-indices-by-group group-index))
                                     index-in-group (zipmap node-indices (range))
                                     local-edges (->> edges
                                                      (keep (fn [[from-index to-index]]
                                                              (when (and (index-in-group from-index)
                                                                         (index-in-group to-index))
                                                                [(index-in-group from-index)
                                                                 (index-in-group to-index)])))
                                                      distinct
                                                      vec)
                                     local-positions (centered-positions
                                                      (local-layout-positions (count node-indices)
                                                                              local-edges
                                                                              node-distance
                                                                              random))
                                     target-radius (* 0.5
                                                      (double node-distance)
                                                      (Math/sqrt (double (count node-indices))))
                                     positions (scaled-to-radius local-positions
                                                                 target-radius)]
                                 {:node-indices node-indices
                                  :positions positions
                                  :radius target-radius}))
                             (range (count group-keys)))
           group-edges (->> edges
                            (keep (fn [[from-index to-index]]
                                    (let [from-group (group-index-by-key (nth groups from-index))
                                          to-group (group-index-by-key (nth groups to-index))]
                                      (when (not= from-group to-group)
                                        [from-group to-group]))))
                            distinct
                            vec)
           maximum-radius (reduce max
                                  (double node-distance)
                                  (map :radius groups-data))
           spacing (+ (* 3.0 maximum-radius)
                      (double node-distance))
           raw-group-centers (centered-positions
                              (local-layout-positions (count groups-data)
                                                      group-edges
                                                      spacing
                                                      random))
           desired-center-distance (* 4.0 maximum-radius)
           nearest-neighbor-distance (median-nearest-neighbor-distance raw-group-centers)
           center-scale (if (pos? nearest-neighbor-distance)
                          (/ desired-center-distance nearest-neighbor-distance)
                          1.0)
           group-centers (mapv (fn [[x y]]
                                 [(* center-scale (double x))
                                  (* center-scale (double y))])
                               raw-group-centers)
           positions (vec (repeat node-count [0.0 0.0]))]
       (reduce (fn [positions [{:keys [node-indices] :as group} center]]
                 (reduce (fn [positions [node-index [x y]]]
                           (assoc positions
                                  node-index
                                  [(+ (double (first center)) (double x))
                                   (+ (double (second center)) (double y))]))
                         positions
                         (map vector node-indices (:positions group))))
               positions
               (map vector groups-data group-centers))))))

(defn- positions-centroid
  "Returns the middle point of the positions."
  [positions]
  (if (empty? positions)
    [0.0 0.0]
    (let [node-count (count positions)]
      [(/ (reduce + (map first positions)) node-count)
       (/ (reduce + (map second positions)) node-count)])))

(defn- group-centres
  "Returns the middle point of the positions of every group."
  [positions groups]
  (->> (map-indexed vector positions)
       (group-by (fn [[node-index _position]]
                   (nth groups node-index)))
       (into {}
             (map (fn [[group-key entries]]
                    [group-key
                     (positions-centroid (map second entries))])))))

(defn scale-group-distances
  "Moves the group centres closer to or further from each other around the
  middle point of all positions. The positions inside a group keep their
  offsets from the group centre."
  [positions groups factor]
  (if (or (empty? positions)
          (= 1.0 (double factor)))
    positions
    (let [centres (group-centres positions groups)
          [origin-x origin-y] (positions-centroid positions)]
      (mapv (fn [node-index [x y]]
              (let [[centre-x centre-y] (get centres (nth groups node-index))
                    scaled-centre-x (+ (double origin-x)
                                       (* (double factor)
                                          (- (double centre-x) (double origin-x))))
                    scaled-centre-y (+ (double origin-y)
                                       (* (double factor)
                                          (- (double centre-y) (double origin-y))))]
                [(+ scaled-centre-x (- (double x) (double centre-x)))
                 (+ scaled-centre-y (- (double y) (double centre-y)))]))
            (range)
            positions))))

(deftest test-scale-group-distances
  (let [positions [[90.0 0.0] [110.0 0.0] [190.0 0.0] [210.0 0.0]]
        groups [:first :first :second :second]]
    (testing "moves the group centres further apart"
      (is (= [[40.0 0.0] [60.0 0.0] [240.0 0.0] [260.0 0.0]]
             (scale-group-distances positions groups 2.0))))
    (testing "moves the group centres closer together"
      (is (= [[115.0 0.0] [135.0 0.0] [165.0 0.0] [185.0 0.0]]
             (scale-group-distances positions groups 0.5))))
    (testing "does not move the positions with a factor of one"
      (is (= positions (scale-group-distances positions groups 1.0))))
    (testing "an empty layout stays empty"
      (is (= [] (scale-group-distances [] [] 2.0))))))

(deftest test-group-layout-positions
  (let [distance (fn [[first-x first-y] [second-x second-y]]
                   (Math/hypot (- first-x second-x)
                               (- first-y second-y)))
        positions (group-layout-positions 4
                                          [[0 1] [2 3] [1 2]]
                                          [:first :first :second :second]
                                          10
                                          (Random. 1))
        nearest-group (fn [node-index]
                        (let [other-indices (remove #{node-index} (range 4))
                              nearest-index (apply min-key (fn [other-index]
                                                             (distance (nth positions node-index)
                                                                       (nth positions other-index)))
                                                   other-indices)]
                          (nth [:first :first :second :second] nearest-index)))]
    (is (= 4 (count positions)))
    (is (every? (fn [[x y]]
                  (and (Double/isFinite (double x))
                       (Double/isFinite (double y))))
                positions))
    (testing "the nearest node of every node is in the same group"
      (is (= [:first :first :second :second]
             (mapv nearest-group (range 4)))))))
