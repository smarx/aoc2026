(defn main [&]
  (def facts @[])
  (each line (->>
               (file/read stdin :all)
               string/trim
               (string/split "\n"))
    (let [fact (peg/match ~{:id (capture (some (range "AZ")))
                            :absolute (* (constant ,:absolute) "at " (number :d+) "," (number :d+))
                            :between (* (constant ,:between) "between " :id " and " :id)
                            :relative (* (constant ,:relative) (number (* (set "+-") :d+)) "," (number (* (set "+-") :d+)) " from " :id)
                            :predicate (+ :absolute :between :relative)
                            :main (* :id " is " :predicate)} line)]
      (array/push facts fact)))

  (def buf @"")

  (defn vx [p] (string "p_" p "_x"))
  (defn vy [p] (string "p_" p "_y"))

  (defn emit [fmt & args]
    (buffer/format buf fmt ;args)
    (buffer/push buf "\n"))

  (def points @{})
  (defn declare [& pts]
    (each p pts
      (unless (points p)
        (emit "(declare-const %s Real) (declare-const %s Real)" (vx p) (vy p)))
      (put points p true)))

  (defn relative [a dx dy b]
    (declare a b)
    (emit "(assert (= %s (%s %s %d)))" (vx a) (if (>= dx 0) "+" "-") (vx b) (math/abs dx))
    (emit "(assert (= %s (%s %s %d)))" (vy a) (if (>= dy 0) "+" "-") (vy b) (math/abs dy)))

  (defn between [s a b]
    (declare s a b)
    (emit "(assert (= (* 2 %s) (+ %s %s)))" (vx s) (vx a) (vx b))
    (emit "(assert (= (* 2 %s) (+ %s %s)))" (vy s) (vy a) (vy b)))

  (defn absolute [s x y]
    (declare s)
    (emit "(assert (= %s (%s %d)))" (vx s) (if (>= x 0) "+" "-") (math/abs x))
    (emit "(assert (= %s (%s %d)))" (vy s) (if (>= y 0) "+" "-") (math/abs y)))

  (each [subject typ & params] facts
    (case typ
      :absolute (let [[x y] params]
                  (absolute subject x y))
      :relative (let [[dx dy other] params]
                  (relative subject dx dy other))
      :between (let [[a b] params]
                 (between subject a b))))

  (emit "(check-sat)")
  (emit "(get-value (p_X_x p_X_y))")

  (spit "part2.smt2" buf)

  (print "Wrote 'part2.smt2'. Run 'z3 part2.smt2' to get the coordinates of the X."))
