(require '[clojure.string :as str])

(def sample (slurp "2026/03.in"))

(def grid (mapv vec (str/split-lines sample)))

(def squares
  (for [i (range (count grid)), j (range (count grid))
        :when (= \# (get-in grid [i j]))]
    [i j]))

(count (for [[i j] squares
             size (range 1 (count grid))
             :when (every? #(= \# (get-in grid %))
                           [[i          j]
                            [(+ i size) j]
                            [i          (+ j size)]
                            [(+ i size) (+ j size)]])]
         [i j]))

(defn v+ [v1 v2] (mapv + v1 v2))

(count
 (set
  (for [[i j] squares
        r1 (range (count grid))
        r2 (range (count grid))
        :let [square [[i j]
                      (-> [i j] (v+ [r1 r2]))
                      (-> [i j] (v+ [r1 r2]) (v+ [r2 (- r1)]))
                      (-> [i j] (v+ [r1 r2]) (v+ [r2 (- r1)]) (v+ [(- r1) (- r2)]))]]
        :when (and (not= [0 0] [r1 r2])
                   (every? #(= \# (get-in grid %)) square))]
    (set square))))
