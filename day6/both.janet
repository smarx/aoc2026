(defn main [&]
  (def nodes @{})
  (each line (->>
               (file/read stdin :all)
               string/trim
               (string/split "\n"))
    (def [id others]
      (peg/match
        ~(* (number :d+) "-" (group (* (number :d+) (any (* "," (number :d+))))))
        line))
    (each other others
      (update nodes id |(put (or $ @{}) other true))
      (update nodes other |(put (or $ @{}) id true))))
  (def dim (math/sqrt (length nodes)))
  (def grid @[])

  (def used @{})
  (for y 0 dim
    (array/push grid @[])
    (for x 0 dim
      (def neighbors (filter identity [(get-in grid [(- y 1) x])
                                       (get-in grid [y (- x 1)])]))

      (def max-degree (+ 2 (length neighbors)))

      (def candidates (if (empty? neighbors)
                        (keys nodes)
                        (distinct (array/concat @[] ;(map |(keys (nodes $)) neighbors)))))

      (def n (find |(and (not (used $)) (<= (length (nodes $)) max-degree)) candidates))
      (put-in grid [y x] n)
      (put used n true)))

  (defn find-id [id]
    (first (seq [x :range [0 dim]
                 y :range [0 dim]
                 :when (= (get-in grid [y x]) id)] [x y])))

  (print "Part 1: " (get-in grid [(div dim 2) (div dim 2)]))

  (defn swap [[x y]] [y x])
  (defn invert-x [[x y]] [(- dim x) y])
  (defn invert-y [[x y]] [x (- dim y)])

  (var coords (map find-id [1 2 3 2026]))

  (when (not= (math/abs (- (get-in coords [0 0]) (get-in coords [1 0]))) 18)
    (set coords (map swap coords)))

  (when (< (get-in coords [0 0]) (get-in coords [1 0]))
    (set coords (map invert-x coords)))

  (when (> (get-in coords [0 1]) (get-in coords [1 1]))
    (set coords (map invert-y coords)))

  (let [dx (- 47 (get-in coords [0 0]))
        dy (- 30 (get-in coords [0 1]))]
    (print "Part 2: " (+ dx (get-in coords [3 0])) "," (+ dy (get-in coords [3 1])))))
