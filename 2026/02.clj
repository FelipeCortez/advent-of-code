(require '[clojure.string :as str])

(def waypoints "roygbv")

(def cycles
  (->> (cycle waypoints)
       (iterate rest)
       (take (count waypoints))
       (map (partial take (inc (count waypoints))))))

(def distances
  (->> cycles
       (mapcat (fn [[waypoint-a & waypoints]]
                 (map-indexed (fn [idx waypoint-b]
                                [[waypoint-a waypoint-b] (inc idx)])
                              waypoints)))
       (into {})))

(defn distance [program]
  (->> program
       (into [\r])
       (partitionv 2 1)
       (transduce (map distances) +)))

;; part 1
(->> (slurp "2026/02.in")
     (str/trim)
     (distance))

(def lookup-order
  (->> cycles
       (map (fn [[fst & rest]] [fst (reverse rest)]))
       (into {})))

(defn first-in-bag [waypoints bag]
  (reduce (fn [_ waypoint] (when (contains? bag waypoint) (reduced waypoint)))
          nil
          waypoints))

(defn rearrange [program]
  (loop [current \r
         bag (frequencies program)
         rearranged []]
    (if (empty? bag)
      rearranged
      (let [best (first-in-bag (lookup-order current) bag)]
        (recur best
               (if (= 1 (get bag best))
                 (dissoc bag best)
                 (update bag best dec))
               (conj rearranged best))))))

;; part 2
(map (comp distance rearrange)
     ["rybryb"
      "vrvbvg"
      "groovyyoyo"
      "roygbvroygbvroygbv"
      (str/trim (slurp "2026/02.in"))])
