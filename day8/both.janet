(defn which-step [n]
  (math/ceil (/ (- (math/sqrt (+ (* n 8) 1)) 1) 2)))

(defn source [seed-length n]
  (if (<= n seed-length) n
    (let [step (which-step (- n seed-length))]
      (def start (/ (+ (* step step) step) 2))
      (def diff (- (+ seed-length (/ (+ (* step step) step) 2)) n))
      (source seed-length (+ diff step)))))

(defn get-password [seed start len]
  (->>
    (range start (+ start len))
    (map (partial source (length seed)))
    (map |(get seed (- $ 1)))
    (apply string/from-bytes)))

(defn main [&]
  (def [seed start len]
    (peg/match ~(* "Seed: " (capture :a+) "\nPassword start: " (number :d+) "\nPassword length: " (number :d+))
               (string/trim (file/read stdin :all))))
  (def seed-length (length seed))

  (print "Part 1: " (get-password seed start len))
  (print "Part 2: " (get-password seed (+ 100000000000000 start) len)))
