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
    :main (split " " (some :button))
   })

(defn main [&]
  (def input (string/trim (file/read stdin :all)))
  (def buttons (peg/match buttons-grammar input))

  (def found @{})
  (each a buttons
    (each b buttons
      (each c buttons
        (set (found (->> 0 a b c)) true))))
  (print "Part 1: " (sum (keys found)))

  (table/clear found)
  (var open @{0 true})
  (while (not (empty? open))
    (def new-open @{})
    (loop [v :keys open
           b :in buttons]
      (def new (b v))
      (if (and (< new 10000) (not (found new)))
        (do
          (set (found new) true)
          (set (new-open new) true))))
    (set open new-open))
  (print "Part 2: " (sum (keys found))))
