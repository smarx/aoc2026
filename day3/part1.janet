(def input (string/trim (file/read stdin :all)))

(def grid
  (seq [line :in (string/split "\n" input)]
    (seq [c :in line] (= c (chr "#")))))

(defn box? [x y s]
  (and
    ((grid y) x)
    ((grid y) (+ x s))
    ((grid (+ y s)) x)
    ((grid (+ y s)) (+ x s))))

(def n (length (grid 0)))
(var count 0)
(for y 0 n
  (for x 0 n
    (for s 1 (min (- n y) (- n x))
      (if (box? x y s) (++ count)))))

(print count)
