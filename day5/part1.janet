(defn append [d n]
  (+ (* 10 n) d))

(defn replace [from to n]
  (scan-number (string/replace-all (string from) (string to) (string n))))

(defn oct [n]
  (scan-number (string/format "%o" n)))

(def buttons-grammar
  ~{
    :append (/ (number :d) ,|(partial append d))
    :mul (/ (* "*" (number :d)) ,|(partial * d))
    :div (/ (* "/" (number :d)) ,(fn [d] |(div $ d)))
    :replace (/ (* (number :d) "->" (number :d))
                ,(fn [from to] (partial replace from to)))
    :oct (* "oct" (constant ,oct))
    :bksp (* "bksp" (constant ,|(div $ 10)))
    :instruction (+ :replace :append :mul :div :oct :bksp)
    :button (* "[" :instruction "]")
    :main (split " " (some :button))
   })

(defn main [&]
  (def input (string/trim (file/read stdin :all)))
  (def buttons (peg/match buttons-grammar input))

  (print "Part 1: "
    (sum (distinct (seq
      [a :in buttons b :in buttons c :in buttons]
      (->> 0 a b c)))))

  (def seen @{0 true})
  (def stack @[0])
  (while (not (empty? stack))
    (def v (array/pop stack))
    (each b buttons
      (def new (b v))
      (when (and (< new 10000) (not (seen new)))
        (put seen new true)
        (array/push stack new)))
  (print "Part 2: " (sum (keys seen))))
