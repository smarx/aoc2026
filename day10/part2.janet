(defn swap [h a b]
  (let [tmp (h a)]
    (put h a (h b))
    (put h b tmp)))

(defn heap/push [h item]
  (var i (length h))
  (array/push h item)

  (while (pos? i)
    (def p (div (dec i) 2))
    (if (< (first (h i)) (first (h p)))
      (do (swap h i p) (set i p))
      (break))))

(defn heap/pop [h]
  (def top (first h))
  (def x (array/pop h))

  (when (pos? (length h))
    (put h 0 x)

    (def n (length h))
    (var i 0)
    (forever
      (def l (+ 1 (* 2 i)))
      (def r (+ 2 (* 2 i)))
      (var m i)

      (when (and (< l n) (< (first (h l)) (first (h m)))) (set m l))
      (when (and (< r n) (< (first (h r)) (first (h m)))) (set m r))
      (when (= m i) (break))
      (swap h i m)
      (set i m)))

  top)

(defn compute-distances [region w goals]
  (def distances @[])
  (each g goals
    (put distances g 0)
    (def q @[g])
    (var head 0)
    (while (< head (length q))
      (def p (q head))
      (++ head)

      (def nc (inc (distances p)))

      (def ns (filter |(and (nil? (get distances $)) (not= (region $) (chr "#"))) [(- p w)
                                                                                   (inc p)
                                                                                   (+ p w)
                                                                                   (dec p)]))

      (each n ns
        (put distances n nc)
        (array/push q n))))
  distances)

(defn solve [region w]
  (def robots (apply tuple (string/find-all "@" region)))
  (def goals (string/find-all "S" region))

  (def distances (compute-distances region w goals))

  (defn move [p d]
    (if (not= (get region (+ p d)) (chr "#")) (+ p d) p))

  (prompt :exit
    (def best @{robots 0})
    (def q (array/new 10000000))
    (put q 0 [0 0 robots])

    (while (not (empty? q))
      (def [_ cost robots] (heap/pop q))
      (when (= cost (best robots))
        (def nc (inc cost))

        (each dir [(- w) 1 w (- 1)]
          (def new-robots (apply tuple (map |(move $ dir) robots)))
          (when (< nc (get best new-robots math/inf))
            (def h (max-of (map distances new-robots)))
            (when (zero? h) (return :exit nc))
            (put best new-robots nc)
            (heap/push q [(+ h nc) nc new-robots])))))))

(defn main [&]
  (def regions (->>
                 (file/read stdin :all)
                 string/trim
                 (string/split "\n\n")
                 (map (partial string/split "\n"))))

  (var total 1)
  (each region regions
    (def w (length (first region)))
    (def r (apply string region))
    (def cost (solve r w))
    (pp cost)
    (*= total cost))

  (print total))
