(defn step [s n]
  (string s (reverse (slice s n (+ 1 (* 2 n))))))

(defn main [&]
  (def [seed start1 len]
    (peg/match ~(* "Seed: " (capture :a+) "\nPassword start: " (number :d+) "\nPassword length: " (number :d+))
               (string/trim (file/read stdin :all))))
  (def start (- start1 1))

  (var [s i] [seed 0])
  (while (< (length s) (+ start len))
    (set s (step s i))
    (++ i))
  (print (slice s start (+ start len))))
