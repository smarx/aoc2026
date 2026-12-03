(def input (string/trim (file/read stdin :all)))

(def trees
  (tabseq [
      [y line] :pairs (string/split "\n" input)
      [x c] :pairs line
      :when (= c (chr "#"))]
    [x y] true))

(defn box? [x1 y1 x2 y2]
  (def dx (- x2 x1))
  (def dy (- y2 y1))
  (and
    (> x2 x1)
    (>= y2 y1)
    # x y
    # x+dx y+dy
    # x+dx-dy y+dy+dx
    # x-dy y+dx
    (trees [
      x1
      y1
    ])
    (trees [
      (+ x1 dx)
      (+ y1 dy)
    ])
    (trees [
      (+ x1 dx (- dy))
      (+ y1 dy dx)
    ])
    (trees [
      (- x1 dy)
      (+ y1 dx)
    ])))

(def count
  (sum
    (generate [
        [x1 y1] :keys trees
        [x2 y2] :keys trees
        :when (box? x1 y1 x2 y2)]
      1)))

(print count)
