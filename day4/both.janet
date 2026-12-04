(defn take-every [start n seq]
  (map seq (range start (length seq) n)))

(defn works? [barcode len]
  (all |(= ;(filter |(not= $ (chr "?")) (take-every $ len barcode))) (range 0 len)))

(defn shortest [barcode]
  (some |(and (works? barcode $) $) (range 1 (+ 1 (length barcode)))))

(defn main [& args]
  (def input (string/trim (file/read stdin :all)))
  (print "Part 1: " (sum (map shortest (string/split "\n" input))))
  (print "Part 2: " (shortest (string/replace-all "\n" "" input))))
