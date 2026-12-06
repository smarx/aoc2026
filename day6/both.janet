(defn main [&]
  (def nodes @{})
  (each line (->>
               (file/read stdin :all)
               string/trim
               (string/split "\n"))
    (def [id & others]
      (peg/match ~(some (+ (number :d+) 1)) line))
    (each other others
      (put-in nodes [id other] true)
      (put-in nodes [other id] true)))

  (def dim (math/sqrt (length nodes)))
  (def grid (seq [_ :range [0 dim]] @[]))

  (def pos @{})
  (for y 0 dim
    (for x 0 dim
      (def neighbors (filter identity [(get-in grid [(- y 1) x])
                                       (get-in grid [y (- x 1)])]))

      (def max-degree (+ 2 (length neighbors)))

      (def candidates (if (empty? neighbors)
                        (keys nodes)
                        (filter (fn [c] (all |(get-in nodes [$ c]) neighbors))
                                (keys (nodes (first neighbors))))))

      (def n (find |(and (not (pos $)) (<= (length (nodes $)) max-degree)) candidates))
      (put-in grid [y x] n)
      (put pos n [x y])))

  (print "Part 1: " (get-in grid [(div dim 2) (div dim 2)]))

  (defn swap [[x y]] [y x])
  (defn invert-x [[x y]] [(- dim 1 x) y])
  (defn invert-y [[x y]] [x (- dim 1 y)])

  (defn orient [pts]
    (as-> pts p
          (if (not= 18 (math/abs (- ((p 0) 0) ((p 1) 0)))) (map swap p) p)
          (if (< ((p 0) 0) ((p 1) 0)) (map invert-x p) p)
          (if (> ((p 0) 1) ((p 1) 1)) (map invert-y p) p)))

  (def [a _ target] (orient (map pos [1 2 2026])))

  (let [dx (- 47 (a 0))
        dy (- 30 (a 1))]
    (print "Part 2: " (+ dx (target 0)) "," (+ dy (target 1)))))
