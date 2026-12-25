# Numbers in C variables, and loops that start with numbers and go on with something else
(def Vec @{:+ (fn [a b] (table/setproto @{:x (+ (a :x) (if (number? b) b (b :x)))} (table/getproto a)))
           :r+ (fn [b a] (+ b a))
           :* (fn [a b] (table/setproto @{:x (* (a :x) (if (number? b) b (b :x)))} (table/getproto a)))
           :length (fn [self] (self :x))
           :< (fn [a b] (< (a :x) b)) :compare (fn [a b] (compare (a :x) (if (number? b) b (b :x))))})
(defn vec [x] (table/setproto @{:x x} Vec))
(defn show [x] (if (table? x) [:vec (x :x)] x))

(defn total [items start]
  (var sum start)
  (var product 1)
  (var count 0)
  (each item items
    (+= sum item)
    (*= product 2)
    (++ count)
    (when (= count 3) (+= product 0.5)))
  [(show sum) product count])

(defn attempt [f & args]
  (try (f ;args) ([err fib] [:error err (get (first (debug/stack fib)) :pc)])))

# Swaps, copies and values that are only read much later
(defn swaps [n]
  (var a 1) (var b 2) (var c :none) (var late 0)
  (for i 0 n
    (def t a)
    (set a (+ b i))
    (set b t)
    (when (= i 1) (set late (* a 100)))
    (set c (if (even? i) a :odd)))
  [a b c late])

# A slot that is a number in one branch only
(defn mixed [items]
  (var last nil) (var sum 0)
  (each item items
    (def x (if (string? item) (length item) item))
    (when (number? x) (+= sum x))
    (set last x)
    (if (nil? last) (-- sum)))
  [last sum])

(defn nested [n text]
  (var sum 0)
  (for i 0 n
    (for j i (length text)
      (+= sum (* (text j) (- j i))))
    (if (> sum 100000) (set sum (% sum 1000))))
  sum)

(defn yields [n]
  (var sum 0)
  (for i 0 n
    (def got (yield sum))
    (+= sum got)
    (+= sum (* i 0.5)))
  sum)

(defn bits [n]
  (var h 5381)
  (for i 0 n
    (set h (band (bxor (blshift (band h 0xFFFFFF) 5) (+ h i)) 0x7FFFFFF))
    (set h (bor h (brshift h 3))))
  (def before h)
  [before (attempt (fn [] (var x 0.5) (for i 0 3 (set x (band x i))) x))])

(defn captures [n]
  (var x 0) (var y 0)
  (def add (fn [z] (+= x z)))
  (for i 0 n (add i) (+= x 1) (+= y x))
  [x y])

# A function written in C calls a closure
(defn captured-by-callback []
  (var x 0) (var y 1)
  (string/replace "a" (fn [_] (+= x 10) (set y :none) "") "a")
  (def before [x y])
  (set x 5)
  (string/replace "a" (fn [_] (+= x 1) "") "a")
  [before (* x 2)])

# Results of comparisons that more than a branch needs
(defn comparisons [n limit]
  (def seen @[])
  (for i 0 n
    (def less (< i limit))
    (if less (array/push seen i))
    (array/push seen less (or (= i 2) i) (and (> i 1) (not= i 3))))
  seen)

# Bytecode that the compiler of Janet does not make
(def less (asm '{:arity 2 :slotcount 3 :bytecode [(lt 2 0 1) (jmpno 2 :no) (ret 2) :no (ret 2)]}))
(def negative-zero
  (asm ~{:arity 0 :slotcount 1 :constants [,(* -1 0)] :bytecode [(ldc 0 0) (ret 0)]}))

# Numbers from before a lookup, where another path joins right after it
(defn joins [items n]
  (def seen @[])
  (for i 0 n
    (var c (if (= i 1) "one" (+ i 0.5)))
    (var d nil)
    (if (< i 2)
      (do (set c (* i 3)) (set d (items i))))
    (array/push seen c d))
  seen)

(defn until-over [limit]
  (var i 0) (var steps 0)
  (while (and (< steps 50) (< i limit)) (+= i 3) (++ steps))
  [i steps])

(defn main [&]
  (pp (total [1 2 3 4] 0))
  (pp (total [1 2 (vec 10) 4 5] 0))
  (pp (total [1 (vec 1) 2 (vec 2)] (vec 7)))
  (pp (attempt total [1 2 "three"] 0))
  (pp (attempt total [1 nil] 0))
  (pp (total [0.1 -0.0 math/inf] -0.0))
  (for i 0 6 (pp (swaps i)))
  (pp (mixed [1 "four" 2.5 nil :x 3]))
  (pp (nested 40 (string/repeat "abc" 20)))
  (pp (nested 40 (buffer (string/repeat "abc" 20))))
  (pp (nested 5 [3 1 4 1 5 9 2 6]))
  (pp (attempt nested 5 [3 1 :four]))
  (def f (fiber/new yields))
  (pp (seq [x :in [5 1 2.5 3 4]] (resume f x)))
  (pp (fiber/status f))
  (def g (fiber/new yields :ye))
  (resume g 3)
  (resume g 1)
  (pp (protect (resume g "one")))
  (def h (fiber/new yields))
  (resume h 3)
  (pp (show (do (resume h (vec 5)) (resume h 1) (resume h 1))))
  (pp (bits 1000))
  (pp (captures 10))
  (pp (captured-by-callback))
  (pp (comparisons 5 3))
  (pp [(less 1 2) (less 2 1) (/ 1 (negative-zero))])
  (pp (joins @[7 8 9] 4))
  (pp (until-over 10))
  (pp (until-over (vec 20)))
  (pp (length (vec 12)))
  (pp (do (var s 0) (for i 0 (length (vec 4)) (+= s i)) s))
  (pp (do (var s 0) (for i 0 (length @{:a 1 :b 2 :c 3}) (+= s (length {:a s}))) s)))
