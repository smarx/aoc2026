(defn costs-from [grid s]
  (def dim (length grid))
  (def center (div dim 2))

  (def q @[s])
  (var head 0)
  (def min-costs @{s 0})
  (while (< head (length q))
    (def [y x] (q head))
    (++ head)

    (def c (min-costs [y x]))

    (each n
      (filter |(and (= (chr ".") (get-in grid $)) (nil? (get min-costs $))) [[(dec y) x]
                                                                             [y (inc x)]
                                                                             [(inc y) x]
                                                                             [y (dec x)]])
      (put min-costs n (inc c))
      (array/push q n)))

  (map |(get min-costs $) [[0 center] [center (dec dim)] [(dec dim) center] [center 0]]))

(defn find-paths [grid costs visited s g path]
  (prompt :exit
    (array/push path s)
    (when (= s g) (return :exit path))

    (def [y x f] s)

    (each [dir [ny nx]] (pairs [[(dec y) x] [y (inc x)] [(inc y) x] [y (dec x)]])
      (def opposite (% (+ dir 2) 4))
      (when (and
              (not (nil? (get costs [(get-in grid [y x]) f dir])))
              (not (get visited [ny nx opposite])))
        (put visited [ny nx opposite] true)
        (when (find-paths grid costs visited [ny nx opposite] g path) (return :exit path))
        (array/pop path)))))

(defn main [&]
  (def input
    (->>
      (file/read stdin :all)
      (peg/match ~{:label (* "Room \"" (capture :w) "\":" (any "\n"))
                   :grid (* (group (some :row)) (any "\n"))
                   :row (* (capture (some (+ :w "." "#"))) "\n")
                   :room (group (* :label :grid :grid (any "\n")))
                   :main (* (some :room) -1)})))

  (def rooms @{})
  (each [l rg mg] input
    (put rooms (first l) [rg mg]))

  (def dim (length (get-in rooms [(chr "T") 1])))
  (def center (div dim 2))

  (def mcosts @{})
  (each [l [rg mg]] (sort (pairs rooms))
    (def from-top (costs-from mg [0 center]))
    (def from-left (costs-from mg [center 0]))
    (def from-bottom (costs-from mg [(dec dim) center]))

    (def tr (from-top 1))
    (def tb (from-top 2))
    (def tl (from-top 3))
    (def lr (from-left 1))
    (def lb (from-left 2))
    (def br (from-bottom 1))

    (def [rt bt lt rl bl rb] [tr tb tl lr lb br])

    (put mcosts [l 0 1] tr)
    (put mcosts [l 0 2] tb)
    (put mcosts [l 0 3] tl)
    (put mcosts [l 1 0] rt)
    (put mcosts [l 1 2] rb)
    (put mcosts [l 1 3] rl)
    (put mcosts [l 2 0] bt)
    (put mcosts [l 2 1] br)
    (put mcosts [l 2 3] bl)
    (put mcosts [l 3 0] lt)
    (put mcosts [l 3 1] lr)
    (put mcosts [l 3 2] lb))

  (def rcos @{})
  (each [l [rg mg]] (sort (pairs rooms))
    (each sp [[0 center 0]
              [center (dec dim) 1]
              [(dec dim) center 2]
              [center 0 3]]
      (each gp [[-1 center 2]
                [center dim 3]
                [dim center 0]
                [center -1 1]]
        (def path (find-paths rg mcosts @{sp true} sp gp @[]))
        (when (not (nil? path))
          (var cur (first path))
          (var coefficients @{})

          (each [ny nx nd] (slice path 1)
            (def [fy fx fd] cur)
            (def fr (get-in rg [fy fx]))
            (def opposite (% (+ nd 2) 4))

            (update coefficients [fr fd opposite] |(inc (or $ 0)))

            (set cur [ny nx nd]))

          (put rcos [l (sp 2) (% (+ (gp 2) 2) 4)] coefficients)))))

  (var costs (table/clone mcosts))

  (for _ 0 9
    (def new-costs @{})
    (eachp [k cos] rcos
      (var total 0)
      (eachp [k2 c] cos
        (+= total (* c (inc (get costs k2)))))
      (put new-costs k (dec total)))
    (set costs new-costs))

  (print (get costs [(chr "T") 3 1])))
