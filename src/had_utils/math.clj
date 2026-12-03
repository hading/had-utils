(ns had-utils.math)

(defn gcd
  "Find the greatest common denominator of `a` and `b`.
   Always return a non-negative number."
  [a b]
  (loop [a (abs a)
         b (abs b)]
    (if (zero? b)
      a
      (recur b (mod a b)))))

(defn lcm
  "Find the least common multiple of `a` and `b`, both positive."
  [a b]
  (/ (* a b) (gcd a b)))

(defn l1-distance
  "Find the l1 distance between points `p1` and `p2`"
  [p1 p2]
  (->> (map - p1 p2)
       (map abs)
       (apply +)))

(defn linf-distance
  "Find the l-infinity distance between points `p1` and `p2`"
  [p1 p2]
  (->> (map - p1 p2)
       (map abs)
       (apply max)))

(defn add-vectors
  "Add two or more vectors of numbers of the same dimension"
  [v1 & vs]
  (reduce (partial mapv +) v1 vs))

(defn invert-vector
  "Multiply vector by -1"
  [v]
  (mapv (partial -) v))

(defn subtract-vectors
  "Subtract two vectors of numbers of the same dimension"
  [v1 v2]
  (add-vectors v1 (invert-vector v2)))

(defn scale-vector
  "Scale the vector `v` by a factor of `x`"
  [v x]
  (map (partial * x) v))

(defn average-vectors
  "Average vectors `v1` and `v2`. If `w` is supplied then
  make a weighted average where `v1` has weight `w` and
  `v2` weight `1-w`. One can also think of this as the midpoint
  of two points."
  ([v1 v2] (average-vectors v1 v2 1/2))
  ([v1 v2 w] (add-vectors (scale-vector v1 w)
                          (scale-vector v2 (- 1 w)))))

(defn ray
  "Starting at and including `point` a collection of points
  moving in steps given by `dir`."
  [point dir]
  (iterate (partial add-vectors dir) point))

(defn ray-segment
  "the first `n` points on the ray defined by `point` and `dir`"
  [n point dir]
  (take n (ray point dir)))

(defn put-into-range
  "Find the number in range `lb` to `ub` (inclusive) to which `n` is equivalent mod `ub`-`lb`+1.
   Assumes `lb` < `ub` and everything is an integer."
  [lb ub n]
  (let [modulus (inc (- ub lb))]
    (+ lb (mod (- n lb) modulus))))

(defn mod-op
  "Find `(op arg1 arg2)` and use `put-into-range` to make the result between `lb` and `ub` inclusive."
  [lb ub op arg1 arg2]
  (put-into-range lb ub (op arg1 arg2)))

(defn digits->num
  "Convert the sequence of `digits` into a number. Can specify `base` (default 10)."
  ([digits base] (reduce (fn [acc x] (+ x (* base acc))) 0 digits))
  ([digits] (digits->num digits 10)))

(defn num->digits
  "convert a number `n` into a sequence of digits. Can specify `base` (default 10)."
  ([n] (num->digits n 10))
  ([num base]
   (loop [n num
          acc (list)]
     (if (zero? n)
       acc
       (recur (quot n base)
              (conj acc (mod n base)))))))

(defn combine-ranges
  "Take a finite sequence of ranges each of the form
[xn yn] (inclusive, xn <= yn) and combine them to give a
sequence of non-overlapping ranges containing the
same numbers."
  [ranges]
  (let [sorted-ranges (sort-by first ranges)
        merge-ranges (fn [[l1 h1] [l2 h2]]
                       [l1 (max h1 h2)])]
    (loop [active-range (first sorted-ranges)
           new-range (second sorted-ranges)
           ranges (drop 2 sorted-ranges)
           acc []]
      (cond
        (nil? active-range) []
        (nil? new-range) (conj acc active-range)
        (> (first new-range) (second active-range)) (recur new-range (first ranges) (rest ranges) (conj acc active-range))
        :otherwise (recur (merge-ranges active-range new-range) (first ranges) (rest ranges) acc)))))

(defn range-count
  "Take an integer range [x y]
  and return the number of integers it contains."
  [[x y]]
  (inc (abs (- x y))))

(defn origin?
  "Determine whether `vector` is the origin, i.e. all zeros."
  [vector]
  (every? zero? vector))

(defn negate-coordinate
  "Negate the `n`th coordinate of `vector`."
  [n vector]
  (update vector n -))
