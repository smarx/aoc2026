(defn main [&]
  (var acc nil)
  (defn get-acc [] acc)
  (defn ex [f] (if (function? f) (f) f))

  (def instructions (->>
                      (file/read stdin :all)
                      string/trim
                      (peg/match ~{:operator
                                   (+
                                     (* (constant ,:+) "+")
                                     (* (constant ,:-) "-")
                                     (* (constant ,:<) "<")
                                     (* (constant ,:>) ">"))
                                   :operand (+
                                              (* (constant ,:acc) "acc")
                                              (number (* (? "-") :d+)))
                                   :main (*
                                           (some (group
                                                   (* "acc = " :operand " " :operator " " :operand
                                                      (? (* " if " :operand " " :operator " " :operand))
                                                      (? "\n"))))
                                           -1)})))

  (defn combine [rs]
    (def new-ranges @[])
    (def ranges (sorted (map tuple/slice rs)))
    (var [start end] (first ranges))
    (each [s e] (slice ranges 1)
      (if (> s (inc end))
        (do
          (array/push new-ranges [start end])
          (set start s)
          (set end e))
        (set end e)))
    (array/push new-ranges [start end]))

  (defn filter-range [[r1 r2] b v]
    (case b
      :upper [r1 (min r2 v)]
      :lower [(max r1 v) r2]
      :lt [r1 (min r2 (dec v))]
      :gt [(max r1 (inc v)) r2]))

  (var ranges [[2026 2026]])
  (each [op1 op op2 c1 c c2] (reverse instructions)
    (var new-ranges (if (= op1 :acc)
                      (map |(sorted (map (partial + (if (= op :+) (- op2) op2)) $)) ranges)
                      (map |(sorted (map (partial - op1) $)) ranges)))
    (when (not (nil? c))
      (set new-ranges (filter |(apply <= $) (array/concat (map |(filter-range $ (if (= c :<) :lt :gt) c2) new-ranges)
                                                          (map |(filter-range $ (if (= c :<) :lower :upper) c2) ranges)))))
    (set ranges (combine new-ranges)))

  (print (sum (map (fn [[s e]] (inc (- e s))) ranges))))
