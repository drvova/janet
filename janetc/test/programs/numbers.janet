# All operators, with numbers, other types, and errors

(defn attempt [f & args]
  (try (f ;args) ([e] (string "error: " e))))

(def binary
  [(fn add [a b] (+ a b)) (fn subtract [a b] (- a b)) (fn multiply [a b] (* a b))
   (fn divide [a b] (/ a b)) (fn floor-divide [a b] (div a b)) (fn modulo [a b] (mod a b))
   (fn remainder [a b] (% a b)) (fn less [a b] (< a b)) (fn less-equal [a b] (<= a b))
   (fn greater [a b] (> a b)) (fn greater-equal [a b] (>= a b)) (fn equal [a b] (= a b))
   (fn not-equal [a b] (not= a b)) (fn bit-and [a b] (band a b)) (fn bit-or [a b] (bor a b))
   (fn bit-xor [a b] (bxor a b)) (fn shift-left [a b] (blshift a b))
   (fn shift-right [a b] (brshift a b)) (fn shift-right-unsigned [a b] (brushift a b))
   (fn compared [a b] (cmp a b))])

(def unary
  [(fn add-constant [a] (+ a 3)) (fn subtract-constant [a] (- a 100)) (fn multiply-constant [a] (* a -2))
   (fn divide-constant [a] (/ a 7)) (fn negate [a] (- a)) (fn invert [a] (bnot a))
   (fn less-than-constant [a] (< a 2)) (fn greater-than-constant [a] (> a 2)) (fn equals-constant [a] (= a 2))
   (fn differs-from-constant [a] (not= a 2)) (fn shift-left-constant [a] (blshift a 33))
   (fn shift-right-constant [a] (brshift a 3)) (fn shift-unsigned-constant [a] (brushift a 3))
   (fn constant-first [a] (- 10 (* 1.5 a))) (fn large-constant [a] (+ a 1e300))])

(def values
  [0 1 2 -1 -7 3.5 -0.25 7 31 33 2147483647 -2147483648 4294967295 1e10 1e300 math/inf math/-inf math/nan
   (int/s64 5) (int/u64 7) "text" :key nil true [1 2] @{}])

# Does not show the sign of NaN, which C leaves open
(defn show [x]
  (cond
    (and (number? x) (not= x x)) "nan"
    (number? x) (string/format "%.17g" x)
    (string (type x) " " x)))

(defn main [&]
  (each f unary
    (print (disasm f :name) ": " (string/join (map |(show (attempt f $)) values) ", ")))
  (each f binary
    (each a values
      (print (disasm f :name) " " (show a) ": " (string/join (map |(show (attempt f a $)) values) ", ")))))
