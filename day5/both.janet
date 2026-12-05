(defn append [d n]
  (+ (* 10 n) d))

(defn divide [d n]
  (math/trunc (/ n d)))

(defn bksp [n]
  (divide 10 n))

(defn replace [from to n]
  (scan-number (string/replace-all (string from) (string to) (string n))))

(defn oct [n]
  (scan-number (string/format "%o" n)))

(def buttons-grammar
  ~{
    :append (/ (number :d) ,(fn [d] (partial append d)))
    :mul (/ (* "*" (number :d)) ,(fn [d] (partial * d)))
    :div (/ (* "/" (number :d)) ,(fn [d] (partial divide d)))
    :replace (/ (* (number :d) "->" (number :d)) ,(fn [from to] (partial replace from to)))
    :oct (* "oct" (constant ,oct))
    :bksp (* "bksp" (constant ,bksp))
    :instruction (+ :replace :append :mul :div :oct :bksp)
    :button (* "[" :instruction "]")
    :main (* :button (any (* " " :button)) -1)
   })

(defn main [&]
  (def input (string/trim (file/read stdin :all)))
  (def buttons (assert (peg/match buttons-grammar input) "parse failed"))

  (def found @{})
  (each a buttons
    (each b buttons
      (each c buttons
        (set (found (->> 0 a b c)) true))))
  (print "Part 1: " (sum (keys found)))

  (table/clear found)
  (def open @{0 true})
  (while (not (empty? open))
    (def todo (keys open))
    (table/clear open)
    (loop [v :in todo
           b :in buttons]
      (def new (b v))
      (if (and (< new 10000) (not (found new)))
        (do
          (set (found new) true)
          (set (open new) true)))))
  (print "Part 2: " (sum (keys found))))
