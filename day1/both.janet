(defn solve [input part]
  (->>
    input
    string/trim
    (string/split "\n")
    (map scan-number)
    frequencies
    pairs
    (sorted-by last)
    ((case part 1 reverse identity))
    (take 3)
    (map first)
    product))

(def input (file/read stdin :all))
(print "Part 1: " (solve input 1))
(print "Part 2: " (solve input 2))
