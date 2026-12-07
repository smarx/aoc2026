(defn main [&]
  (def facts @{})
  (each line (->>
               (file/read stdin :all)
               string/trim
               (string/split "\n"))
    (let [fact (peg/match ~{:id (capture (some (range "AZ")))
                            :absolute (* (constant ,:absolute) "at " (number :d+) "," (number :d+))
                            :between (* (constant ,:between) "between " :id " and " :id)
                            :relative (* (constant ,:relative) (number (* (set "+-") :d+)) "," (number (* (set "+-") :d+)) " from " :id)
                            :predicate (+ :absolute :between :relative)
                            :main (* :id " is " :predicate)} line)
          [subject & predicate] fact]

      (unless (facts subject) (put facts subject @[]))
      (array/push (facts subject) predicate)))

  (def locs @{})

  (var locate nil)
  (defn resolve [[typ & params]]
    (case typ
      :absolute params
      :relative (let [[dx dy target] params
                      [tx ty] (locate target)]
                  [(+ tx dx) (+ ty dy)])
      :between (let [[a b] params
                     [ax ay] (locate a)
                     [bx by] (locate b)]
                 [(/ (+ ax bx) 2) (/ (+ ay by) 2)])))

  (set locate (fn [target]
                (or (locs target)
                    (let [loc (some resolve (facts target))]
                      (put locs target loc)
                      loc))))

  (print (string/join (map string (locate "SHOVEL")) ",")))
