(defn solve [region y x]
  (prompt :exit
    (def visited @{})
    (def q @[[0 y x]])
    (var head 0)

    (while (< head (length q))
      (def [cost y x] (get q head))
      (++ head)

      (put visited [y x] true)

      (each [ny nx] [[(dec y) x]
                     [y (inc x)]
                     [(inc y) x]
                     [y (dec x)]]
        (when (not (visited [ny nx]))
          (case (get-in region [ny nx])
            (chr ".") (array/push q [(inc cost) ny nx])
            (chr "S") (return :exit (inc cost))))))))

(defn main [&]
  (def regions (->>
                 (file/read stdin :all)
                 string/trim
                 (string/split "\n\n")
                 (map (partial string/split "\n"))))

  (var answer 1)
  (each region regions
    (var part 0)
    (eachp [y row] region
      (eachp [x c] row
        (when (= c (chr "@"))
          (+= part (solve region y x)))))
    (*= answer part))

  (print answer))
