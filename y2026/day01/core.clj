(ns y2026.day01.core
  (:require [clojure.string :refer [split-lines]]))


(defn solve-x [f path]
  (apply * (map (comp parse-long first)
                (f 3 (sort-by second
                              (into [] (frequencies (split-lines
                                                     (slurp path)))))))))

(def solve-1 (partial solve-x take-last))

(def solve-2 (partial solve-x take))


(solve-1 "y2026/day01/example.txt")
(solve-1 "y2026/day01/input.txt")

(solve-2 "y2026/day01/example.txt")
(solve-2 "y2026/day01/input.txt")
