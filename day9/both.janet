(defn main [&]
  (def input (->> (file/read stdin :all) string/trim (string/split "\n")))

  (def dim (length input))

  (def edge-count (* dim (- dim 1)))

  (def edges (seq [_ :range [0 (* edge-count 2)]] nil))

  (defn ri [y x]
    (+ (* y (- dim 1)) x))

  (defn di [y x]
    (+ edge-count (+ (* y dim) x)))

  (defn all-edges [edges y x]
    [(if (= y 0) false (edges (di (- y 1) x)))
     (if (= x (- dim 1)) false (edges (ri y x)))
     (if (= y (- dim 1)) false (edges (di y x)))
     (if (= x 0) false (edges (ri y (- x 1))))])

  (defn put-edges [edges y x [u r d l]]
    (when (> y 0)
      (put edges (di (- y 1) x) u))
    (when (< y (- dim 1))
      (put edges (di y x) d))
    (when (> x 0)
      (put edges (ri y (- x 1)) l))
    (when (< x (- dim 1))
      (put edges (ri y x) r)))

  (defn to-char [edges y x]
    (case (all-edges edges y x)
      [true true false false] "L"
      [true false true false] "|"
      [true false false true] "J"
      [false true true false] "F"
      [false true false true] "-"
      [false false true true] "7"
      [false false false false] "#"
      "."))

  (each y (range dim)
    (each x (range dim)
      (when (< x (- dim 1))
        (put edges (ri y x)
             (cond
               (or
                 (has-value? "7J|#" (get-in input [y x]))
                 (has-value? "FL|#" (get-in input [y (+ x 1)])))
               false
               (or
                 (has-value? "FL-" (get-in input [y x]))
                 (has-value? "7J-" (get-in input [y (+ x 1)])))
               true
               nil)))
      (when (< y (- dim 1))
        (put edges (di y x)
             (cond
               (or
                 (has-value? "JL-#" (get-in input [y x]))
                 (has-value? "F7-#" (get-in input [(+ y 1) x])))
               false
               (or
                 (has-value? "7F|" (get-in input [y x]))
                 (has-value? "JL|" (get-in input [(+ y 1) x])))
               true
               nil)))))

  (defn part1 [edges]
    (var prev nil)
    (loop [nil-count :iterate (count nil? edges) :until (= nil-count prev)]
      (set prev nil-count)
      (each y (range dim)
        (each x (range dim)
          (def es (all-edges edges y x))
          (when (= (count (partial = false) es) 2)
            (put-edges edges y x (map |(if (nil? $) true $) es)))
          (when (= (count (partial = true) es) 2)
            (put-edges edges y x (map |(if (nil? $) false $) es)))))))

  (defn print-grid [edges]
    (for y 0 dim
      (print (string/join (map |(to-char edges y $) (range dim)))))
    (print))

  (defn cost-grid [edges]
    (var total 0)
    (for y 0 dim
      (for x 0 dim
        (def pos-factor (+ 1 y (* x 1000)))
        (def base (case (all-edges edges y x)
                    [true true false false] 11
                    [true false true false] 2
                    [true false false true] 13
                    [false true true false] 5
                    [false true false true] 3
                    [false false true true] 7
                    0))

        (+= total (* pos-factor base))))
    total)

  (defn edge-neighbors [i]
    (if (< i edge-count)
      (let [y (div i (dec dim))
            x (mod i (dec dim))]
        [[y x] [y (inc x)]])

      (let [y (div (- i edge-count) dim)
            x (mod (- i edge-count) dim)]
        [[y x] [(inc y) x]])))

  (defn find-segments [edges]
    (def ends @{})
    (for y 0 dim
      (for x 0 dim
        (put ends [y x] [y x])))
    (eachp [i e] edges
      (when e
        (def [a b] (edge-neighbors i))
        (def ea (get ends a))
        (def eb (get ends b))
        (put ends a nil)
        (put ends b nil)
        (put ends ea eb)
        (put ends eb ea)))
    ends)

  (defn part2 [edges segments]
    (loop [[i e] :pairs edges :when (nil? e)]
      (def [a b] (edge-neighbors i))
      (when (= (get segments a) b)
        (put edges i false))))

  (var segments (find-segments edges))

  (var prev nil)
  (loop [nil-count :iterate (count nil? edges) :until (= nil-count prev)]
    (part1 edges)
    (when (nil? prev) (print "Part 1: " (cost-grid edges)))
    (set segments (find-segments edges))
    (part2 edges segments)
    (set prev nil-count))

  (print "Part 2: " (cost-grid edges)))
