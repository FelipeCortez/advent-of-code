(require '[clojure.string :as str])

(def ids (slurp "2026/01.in"))

(defn top-3 [comparator]
  (->> ids
       (str/split-lines)
       (map parse-long)
       (frequencies)
       (sort-by second comparator)
       (take 3)
       (map first)
       (reduce *)))

(top-3 compare)
(top-3 #(compare %2 %1))
