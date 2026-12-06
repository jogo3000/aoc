(ns day1
  (:require [clojure.string :as str]))

(def ids [57
57
55
57
76
78
57
45
43
78
43
76
43
78
57
45
57
76
43
43
76])

(defn solve [ids]
  (->> (frequencies ids)
       (sort-by second)
       #_reverse
       (take 3)
       (map first)
       #_(reduce *)))


(->> (slurp "aoc2026/1/input")
     (str/split-lines)
     (map parse-double)
     solve
     (reduce *)
     (format "%f"))
