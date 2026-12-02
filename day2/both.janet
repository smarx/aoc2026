(def colors "roygbv")
(def len (length colors))

(defn to-next-waypoint [cur nxt]
  (def distance (- nxt cur))
  (if (> distance 0) distance (+ distance len)))

(defn solve [input part]
  (def waypoints
    (map |(string/find (string/from-bytes $) colors) (string/trim input)))

  (def ordered
    (if (= part 2) (sorted-by |(mod (- len $) len) waypoints) waypoints))

  (var pos 0)
  (var total 0)
  (each waypoint ordered
    (+= total (to-next-waypoint pos waypoint))
    (set pos waypoint))
  total)

(def input (file/read stdin :all))
(print "Part 1: " (solve input 1))
(print "Part 2: " (solve input 2))
