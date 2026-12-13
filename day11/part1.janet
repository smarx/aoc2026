(defn main [&]
  (var acc 2026)
  (defn get-acc [] acc)
  (defn ex [f] (if (function? f) (f) f))
  (each i (->>
            (file/read stdin :all)
            string/trim
            (peg/match ~{:operator (+
                                     (* (constant ,+) "+")
                                     (* (constant ,-) "-")
                                     (* (constant ,<) "<")
                                     (* (constant ,>) ">"))
                         :operand (+ (* (constant ,get-acc) "acc") (number (* (? "-") :d+)))
                         :main (*
                                 (some (group
                                         (* "acc = " :operand " " :operator " " :operand
                                            (? (* " if " :operand " " :operator " " :operand))
                                            (? "\n"))))
                                 -1)}))

    (def [op1 op op2 c1 c c2] i)

    (when (or (nil? c) (c (ex c1) (ex c2)))
      (set acc (op (ex op1) (ex op2)))))

  (print acc))
