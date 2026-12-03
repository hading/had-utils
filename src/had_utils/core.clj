(ns had-utils.core)

;;;I don't remember why I made this function in the
;;;first place, and it's not obvious why it would be
;;;useful.
(defn update-vec-state
  "Take the initial vector `initial-v` and the function
`f` of vec and index, and successively update state by
applying `f` to the current state and indexes.
Basically a reduce over the state where you can use the
index."
  [f initial-v]
  (reduce f initial-v (range (count initial-v))))

(defn iterate-until
  "Iterate one argument function `f` on starting value `x`
  and return the first iterate that makes `pred` true."
  [f x pred]
  (->> (iterate f x)
       (filter pred)
       first))

(defn iterates-while
  "Iterate one argument function `f` on starting value `x`
  and return the sequence until the predicate `pred` returns false.
  Just (take-while pred (iterate f x))."
  [f x pred]
  (take-while pred (iterate f x)))

(defn fixed-point-n
  "Iterate one argument function `f` on starting value `x`
  unil a fixed point is reached, returning `[fixed-point n]`
  where `n` is the number of iterations needed to reach the fixed point.
  If `max-iterations` is provided then will return nil after applying
  `f` that many times instead of running forever.
  If `test-fn` is provided then compares `test-fn` applied to the iterates
  to determine when to stop.
  Note that if you want to use a `test-fn` you need to supply `max-iterations`,
  though it can be `nil` to have unlimited."
  ([f x]
   (fixed-point-n f x nil))
  ([f x max-iterations]
   (fixed-point-n f x max-iterations identity))
  ([f x max-iterations test-fn]
   (loop [x x
          n 0
          max-iterations max-iterations]
     (let [fx (f x)]
       (cond (= (test-fn x) (test-fn fx)) [x n]
             (= max-iterations 0) nil
             :otherwise (recur fx
                               (inc n)
                               (when max-iterations (dec max-iterations))))))))

(defn reverse-args
  "Given a function `f` returns a new function that takes its
arguments in the reverse order."
  [f]
  (fn [& args] (apply f (reverse args))))

(defn flip-args
  "Given a function `f` that takes at least two arguments
returns a new function that reverses the order of
the first two arguments"
  [f]
  (fn [x y & rest]
    (apply f y x rest)))

(defn find-cycle
  "Apply `update-fn` to `input` iteratively until a cycle is found.
  Return [`start` `end`] of the cycle, so applying `start` times is the
  same as `end` times. An optional `hash-fn` may be provided - in this
  case when two results have the same hash the cycle is reported."
  ([input update-fn] (find-cycle input update-fn identity))
  ([input update-fn hash-fn]
   (loop [seen {(hash-fn input) 0}
          n 1
          input input]
     (let [new-input (update-fn input)
           new-key (hash-fn new-input)]
       (if-let [n-found (get seen new-key)]
         [n-found n]
         (recur (assoc seen new-key n)
                (inc n)
                new-input))))))

(defn find-cyclic-equivalent
  "See also `find-cycle`. Assuming applying `update-fn` repeatedly to `input` produces a cycle
  (or repeats a hash if the optional `hash-fn` is provided), finds an equivalent number of
  applications of `update-fn` to the provided `n` but less than the number needed to reach the
  end of the first cycle."
  ([input n update-fn] (find-cyclic-equivalent input n update-fn identity))
  ([input n update-fn hash-fn]
   (let [[s e] (find-cycle input update-fn hash-fn)
         cycle-length (- e s)]
     (if (<= n s)
       n
       (+ s (mod (- n s) cycle-length))))))

(defn find-cyclic
  "See also `find-cycle`. Finds the result of applying `update-fn` to `input` `n`
  times by first detecting a cycle in the iteration using `find-cyclic-equivalent`
  and then computing based on that. Note that there is an inherent inefficiency
  because we compute first to find the cycle and then again to find the answer.
  This is necessary to support non-identity `hash-fn`."
  ([input n update-fn] (find-cyclic input n update-fn identity))
  ([input n update-fn hash-fn]
   (let [n (find-cyclic-equivalent input n update-fn hash-fn)]
     (first (drop n (iterate update-fn input))))))

(defn sleep [msecs]
  "Simple call to Java because this doesn't seem to be in Clojure."
  (Thread/sleep msecs))

(defn irange
  "Equivalents for the standard range function where the `end` parameter is inclusive."
  ([end] (range (inc end)))
  ([start end] (range start (inc end)))
  ([start end step] (range start (inc end) step)))

(defn partial-last
  "Like partial, but you specify the last arguments.
  E.g. if f is a function of four arguments and
  g is (partial-last f a b) then (g c d) is
  (f c d a b)."
  [f & args]
  (reverse-args
   (apply partial (reverse-args f) (reverse args))))

(defn conj-when
  "If `item` is truthy return the result of conj-ing it
  on to `collection`. Otherwise just return `collection`"
  [collection item]
  (if item
    (conj collection item)
    collection))
