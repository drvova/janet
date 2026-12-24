# Copyright (c) 2026 Calvin Rose
#
# Permission is hereby granted, free of charge, to any person obtaining a copy
# of this software and associated documentation files (the "Software"), to
# deal in the Software without restriction, including without limitation the
# rights to use, copy, modify, merge, publish, distribute, sublicense, and/or
# sell copies of the Software, and to permit persons to whom the Software is
# furnished to do so, subject to the following conditions:
#
# The above copyright notice and this permission notice shall be included in
# all copies or substantial portions of the Software.
#
# THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR
# IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,
# FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL THE
# AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER
# LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING
# FROM, OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS
# IN THE SOFTWARE.


(import ./helper :prefix "" :exit true)
(start-suite)

(unless (codegen/supported?)
  (assert-error "unsupported" (codegen/compile (fn [])))
  (assert-error "unsupported auto" (codegen/auto true))
  (end-suite)
  (quit))

# The suite itself might run with automatic compilation
(def old-auto (codegen/auto))
(codegen/auto false)

(defn pair
  "Evaluate the source of a function twice, once to bytecode and once to machine code"
  [form]
  (def bytecode (eval form))
  (def compiled (codegen/compile (eval form)))
  (assert (nil? (codegen/code bytecode)) "bytecode")
  (assert (string? (codegen/code compiled)) "machine code")
  [bytecode compiled])

(defn mask-addresses [text]
  (string (peg/replace-all '(* "0x" :h+) "0x" text)))

(defn outcome
  "Everything observable about a call that has no side effects"
  [f args]
  (def fib (fiber/new (fn [] (f ;args)) :a))
  (def value (resume fib))
  (def result (string/format "%v %n" (fiber/status fib) value))
  # Messages can contain addresses of copied arguments
  (if (= :error (fiber/status fib)) (mask-addresses result) result))

(defn check-with
  [prepare form & arglists]
  (def [bytecode compiled] (pair form))
  (var bad nil)
  (each args arglists
    (def expected (outcome bytecode (map prepare args)))
    (def got (outcome compiled (map prepare args)))
    (unless (= expected got)
      (set bad (string/format "%q with %q: expected %s, got %s" form args expected got))))
  (assert (nil? bad) (or bad (string/format "%q" form))))

(def check-same (partial check-with identity))

(def check-changing
  "For functions that change their arguments"
  (partial check-with (fn [x] (case (type x) :array (array/slice x) :table (table/clone x) :buffer (buffer x) x))))

# All operators with all kinds of operands, including those that use the slow paths
(def method-table
  (table/setproto @{}
                  @{:+ (fn [& _] :add) :r+ (fn [& _] :radd) :- (fn [& _] :sub)
                    :* (fn [& _] :mul) :r/ (fn [& _] :rdiv) :mod (fn [& _] :mod)
                    :& (fn [& _] :band) :r<< (fn [& _] :rshift) :~ (fn [& _] :bnot)}))
(def operands
  [0 -0 1 -1 2 3.5 -7.25 31 32 33 255 2147483647 -2147483648 2147483648 4294967295 4294967296
   1e300 math/inf (- math/inf) math/nan (- math/nan) nil true false "abc" :abc 'abc
   [1 2 3] [] [1 2 3 4] {:a 1} @{:a 1} @[] @"" type (int/s64 "12") (int/u64 "7") method-table])
(def all-pairs (seq [a :in operands b :in operands] [a b]))
(def all-singles (map tuple operands))

(each op '[+ - * / div mod % band bor bxor blshift brshift brushift
           < <= > >= = not= cmp compare in get next]
  (check-same ~(fn [a b] (,op a b)) ;all-pairs)
  # Comparisons as conditions become part of the jump
  (check-same ~(fn [a b] (if (,op a b) :yes :no)) ;all-pairs)
  (check-same ~(fn [a b] (if (not (,op a b)) :yes :no)) ;all-pairs)
  (check-same ~(fn [a b] (def c (,op a b)) (if c [c :yes] [c :no])) ;all-pairs)
  (each constant [0 1 -1 3 31 -128 127 200]
    (check-same ~(fn [a] (,op a ,constant)) ;all-singles)
    (check-same ~(fn [a] (if (,op a ,constant) :yes :no)) ;all-singles)))

(each form '[(bnot a) (length a) (next a) (next a 0) (not a) (nil? a) (if a 1 2) (if (nil? a) 1 2)
             (if (not= nil a) 1 2) (tuple ;a) [a a] @[a] {a 1} @{:k a} (string a) (buffer a) (type a)
             (a) (a 0) (a :a) (:+ a 1) (get a 0) (get a 200) (in a 1) (in a -1) (error a) (- a)]
  (check-same ~(fn [a] ,form) ;all-singles))

(check-changing '(fn [a i x] (put a i x) a)
            [@[] 0 1] [@[1 2] 1 :x] [@[1 2] 5 :x] [@[1] -1 :x] [@[1] 0.5 :x] [@[1] math/nan :x]
            [@{} :k 1] [@"abc" 1 65] [@"abc" 1 :x] [[1] 0 1] [nil 0 1] [{} 0 1])
(check-changing '(fn [a x] (put a 0 x) (put a 1 x) (put a 7 x) a)
            [@[] 1] [@[1 2] :x] [@"a" 1] [@{} 1] [nil 1] [[1 2] 3])
(check-same '(fn [[a b & rest] {:k k}] [a b rest k])
            [[1 2 3 4] {:k 1}] [@[] @{}] [[1] {}] [nil nil] ["abc" "abc"] [1 2])


# Sequences
(def seq-keys [nil 0 1 2 3 4 -1 -2 -0 0.5 math/nan math/inf 2147483646 2147483647 -2147483648 2147483648 :a "a" true])
(check-same '(fn [ds k] (next ds k)) ;(seq [ds :in operands k :in seq-keys] [ds k]))
(check-same '(fn [ds k] (var n nil) (for i 0 3 (set n (next ds k))) n) ;(seq [ds :in operands k :in seq-keys] [ds k]))
(check-same '(fn [ds] (var s 0) (for i 0 3 (+= s (length ds))) s) ;all-singles)
(check-same '(fn [a b] (var s 0) (for i 0 3 (+= s (cmp a b))) s) ;all-pairs)
(check-same '(fn [a b] (var s 0) (for i 0 3 (+= s (cmp (+ a i) (+ b i)))) s) ;all-pairs)
(each k seq-keys
  (check-same ~(fn [n] (def a (array/clear (array/new-filled n :old))) (put a 0 1) (put a 1 2) (def k ,k) (var j k) (put a j :x) [(length a) a]) [0] [2] [3] [8]))
(check-same '(fn [n] (def a @[]) (for i 0 n (put a (length a) (* i i))) a) [0] [1] [100])
(check-changing '(fn [a] (def seen @[]) (each x a (array/push seen x) (if (< (length a) 9) (put a (length a) (length a)))) seen) [@[1 2]])
(check-changing '(fn [a] (def seen @[]) (each x a (array/push seen x) (array/remove a 0)) seen) [@[1 2 3 4 5]])
(check-same '(fn [f] (seq [x :in f] x)) ;(map tuple [[1 nil 3] @[] "ab" @"ab" {:a 1}]))

# Arity
(each form '[(fn f [a b] [a b]) (fn f [a &opt b] [a b]) (fn f [a & b] [a b]) (fn f [&named a b] [a b])
             (fn f [a &keys b] [a b])]
  (check-same form [] [1] [1 2] [1 2 3] [:a 1] [:a 1 :b 2] (range 300)))
(check-same '(fn [& args] (defn takes-one [x] x) (takes-one ;args)) [1] [1 2] [])

# Functions with variable arguments, and arguments from data structures
(def argument-lists
  [[] [1] [1 2] [1 2 3] ["a" "b" :c 'd] [nil] [nil nil nil nil] [1.5 -0 math/nan] [@[] [] {} [1 [2]]] [(int/s64 1) 2 (int/u64 3)]
   [:a 1] [:a 1 :b 2] [1 :a 1 :b 2] ;(map range [16 17 18 19 20 21 22 40 300 5000])])
(each parameters '[[& r] [a & r] [a b & r] [&opt a & r] [a &opt b & r] [a &opt b c d e f g h & r] [&keys r] [a &keys r] [&named a b] [a &] [a &opt b]]
  (def names (filter |(not (index-of $ '[& &opt &keys &named])) parameters))
  (def values ~[,;names])
  (each [callee caller]
    ~[[(defn callee ,parameters ,values) (fn [& xs] (def r (callee ;xs)) r)]
      [(defn callee ,parameters ,values) (fn [& xs] (callee ;xs))]
      [(defn callee ,parameters ,values) (fn [& xs] (def r (callee ;xs ;xs)) [r (callee 1 ;(array ;xs) 2)])]
      # More slots than arguments, all of which start as nil
      [(defn callee ,parameters (def f (fn [] ,values)) (var z nil) (def y [z ;(f)]) (set z 1) [y z (f)]) (fn [& xs] (def r (callee ;xs)) [r r])]
      # Closures keep their variables after calls and tail calls
      [(upscope (def kept @[])
         (defn leaf ,parameters (array/push kept (fn [] ,values)) (length kept))
         (defn callee [& xs] (var t xs) (array/push kept (fn [] (set t [t]) [t xs])) (leaf ;xs)))
       (fn [& xs] (array/clear kept) (def r (callee ;xs)) [r (map |($) kept) (map |($) kept)])]
      [(upscope (defn last-one ,parameters ,values) (defn callee [n & xs] (if (> n 0) (callee (- n 1) ;xs) (last-one ;xs)))) (fn [& xs] (callee 3 ;xs))]]
    # Only functions inside of the outer one are compiled along with it
    (check-same ~(fn [& xs] ,callee (,caller ;xs)) ;argument-lists)
    # Also called from machine code, more than once
    (check-same ~(fn [lists] ,callee (def caller ,caller) (def out @[]) (each xs lists (array/push out (caller ;xs))) out)
                [argument-lists] [(filter |(= 1 (length $)) argument-lists)] [(filter |(even? (length $)) argument-lists)])))
(check-same '(fn [f xs] (def r (f 0 ;xs)) [r (f ;xs 0)])
            ;(seq [f :in [tuple array string type + max (fn [& r] r) (fn [x] x) {0 1} [5 6] :key]
                   xs :in [[] [1] @[1 2] "ab" :ab @"ab" nil 5 {:a 1} @{} (int/s64 1) (range 100)]] [f xs]))
(let [forms '[(fn [xs] (defn callee [a & r] [a r]) (def r (callee ;xs)) r)
              (fn [xs] (defn callee [a & r] [a r]) (callee ;xs))
              (fn [xs] (defn callee [a b c d e f & r] [a r]) (callee ;xs 2 3 4 5 6))
              (fn [xs] (defn callee [a &opt b c d e f g h & r] [a h r]) (def g (fn [] xs)) (callee ;xs))]]
  (each form forms
    (def [f g] (pair form))
    (loop [limit :range [1 60] xs :in [[1] [1 2 3] (range 18) (range 30)]]
      (defn run [f]
        (def fib (fiber/new f :e))
        (fiber/setmaxstack fib limit)
        (def value (resume fib xs))
        (mask-addresses (string/format "%n %n" value (map |[($ :name) ($ :pc) ($ :slots)] (debug/stack fib)))))
      (assert (= (run f) (run g)) (string/format "%n with a stack limit of %d" form limit)))))

# The tuple can be the last thing that fits on the stack, or not fit
(let [form ~(fn [n]
              (defn callee [&opt ,;(map |(symbol "p" $) (range 60)) & r] [p0 p1 p59 r])
              (defn deeper [n] (if (= n 0) (callee 1) [;(deeper (- n 1))]))
              (deeper n))
      [f g] (pair form)]
  (def fibers (seq [depth :range [0 120]] (fiber/new (fn [] (g depth)))))
  (each fib fibers (assert (= [1 nil nil []] (resume fib)) "tuple at the end of the stack"))
  (assert (= (f 1) (g 1)) "tuple after missing arguments"))

# not is a single instruction, also as part of a condition
(let [values [nil false true 0 1 -0 math/nan math/inf "" "a" :a 'a [] @[] {} @{} @"" (int/s64 0) print inc (fiber/current)]]
  (each form
    '[(fn caller [xs] (def out @[]) (each x xs (array/push out (not x))) out)
      (fn caller [xs] (def f (fn [x] (not x))) (def out @[]) (each x xs (array/push out (f x))) out)
      (fn caller [xs] (def f (fn [x] (not (not x)))) (def out @[]) (each x xs (array/push out (f x) (not (not x)))) out)
      (fn caller [xs] (def f (fn [x] (def n (not x)) [n x])) (def out @[]) (each x xs (array/push out (in (f x) 0))) out)
      (fn caller [xs] (def out @[]) (each x xs (array/push out (if (not x) 1 2) (if-not (not x) 1 2) (and (not x) x) (or (not x) x))) out)
      (fn caller [xs] (def out @[]) (each x xs (def n (not x)) (if n (array/push out n) (array/push out [n]))) out)
      (fn caller [xs] (def out @[]) (each x xs (array/push out (= (not x) true) (not= (not x) x) (= x (not x)) (= false (not x)))) out)
      (fn caller [xs] (def out @[]) (each x xs (var y x) (set y (not y)) (while (not y) (set y (not y)) (array/push out :again)) (array/push out y)) out)
      (fn caller [xs] (var i 0) (while (not (= i (length xs))) (++ i)) (var n 0.5) (each x xs (if (not (< n 9)) (-- n) (++ n))) [i n])
      (fn caller [xs] (def out @[]) (each x xs (array/push out (or (type x) 1) (or (not x) 1) (and (type x) 1) (if (type x) 1 2) (if-not (type x) 1 2))) out)
      (fn caller [xs] (def out @[]) (for i 0 9 (array/push out (or (math/floor i) 1) (and (math/floor i) 1) (if-not (math/floor i) 1 2))) out)
      (fn caller [xs] (map not xs))
      (fn caller [xs] (filter not xs))]
    (check-same form [values] [(reverse values)] [[]])))

(each jump '[jmpif jmpno]
  (def make (fn [] (asm ~{:arity 1 :slotcount 3 :constants [,not ,type ,math/abs]
                          :bytecode [(push 0) (ldc 1 0) (call 2 1) (,jump 2 2) (ldi 2 5)
                                     (push 0) (ldc 1 1) (call 0 1) (,jump 0 2) (ldi 0 6)
                                     (ldi 1 -3) (push 1) (ldc 1 2) (call 1 1) (,jump 1 2) (ldi 1 7)
                                     (push3 0 1 2) (mktup 0) (ret 0)]})))
  (def [f g] [(make) (codegen/compile (make))])
  # Also as part of its caller
  (def h (codegen/compile (eval ~(fn [x] (def r (,(make) x)) r))))
  (each x [nil false true 0 "a"]
    (repeat 3 (assert (= (f x) (g x) (h x)) (string/format "%n after C functions with %n" jump x)))))

# Calls of C functions, whose frames are created in machine code
(defn- show-stack [] (map |[($ :name) ($ :c) ($ :tail) ($ :pc)] (debug/stack (fiber/current))))
(each form
  '[(fn caller [f & xs] (def r (f ;xs)) [r r])
    (fn caller [f & xs] (f ;xs))
    (fn caller [f & xs] (var t xs) (def g (fn [] (set t [t]) t)) (def r (f ;xs)) [r (g) (g) t])
    (do (def kept @[]) (defn- tail [f xs] (var t xs) (array/push kept (fn [] (set t [t]) t)) (f ;xs))
      (fn caller [f & xs] (array/clear kept) (def r (tail f xs)) [r (map |($) kept) (map |($) kept)]))
    (do (defn- tail [f xs] (f ;xs)) (fn caller [f & xs] (var r nil) (for i 0 3 (set r [r (tail f xs)])) r))
    (fn caller [f & xs] (def out @[]) (for i 0 3 (array/push out (f ;xs) i)) out)]
  (check-same form
              [string] [string 1 2 3] [string ;(range 200)] [array 1 2] [tuple] [not] [not 1] [not 1 2] [type 1]
              [error 5] [error] [string/slice "abc" 1] [string/slice "abc" 7] [string/slice 5] [scan-number "0x10"]
              [string/replace-all "a" (fn [x] (string x x)) "banana"] [string/replace-all "a" (fn [x] (error x)) "banana"]
              [peg/match ~(cmt (<- 1) ,(fn [x] [x (length (debug/stack (fiber/current)))])) "a"]
              [peg/match ~(cmt (<- 1) ,(fn [x] (error [x]))) "a"]
              [:+ (int/s64 1) 2] [:nothing (int/s64 1)] [:+ (int/s64 1) "a"] [:+] [:foo {:foo string} 1] [:foo {:foo not}] [:foo {:foo not} 1]
              [length nil] [setdyn :codegen-test 5] [dyn :codegen-test] [int/s64 "a"]))
(each form '[(fn caller [show] (def r (show)) r)
             (fn caller [show] (def r (string/replace-all "a" (fn [&] (string/format "%n" (show))) "xax")) r)
             (fn caller [show] (string/replace-all "a" (fn [&] (string/format "%n" (show))) "xax"))
             (do (defn- tail [show] (string/replace-all "a" (fn [&] (string/format "%n" (show))) "xax"))
               (fn caller [show] (def r (tail show)) [r r]))]
  (check-same form [show-stack]))
# Functions that suspend the fiber leave their frame
(each form '[(fn caller [] (def r (ev/sleep 0)) (def s (ev/sleep 0)) [r s 1])
             (fn caller [] (ev/sleep 0))
             (do (defn- tail [c] (def g (fn [] c)) (ev/take c)) (fn caller [] (def c (ev/chan 1)) (ev/spawn (ev/give c 7)) (def r (tail c)) [r (ev/count c)]))]
  (def [f g] (pair form))
  (repeat 3 (assert (= (string/format "%n" (f)) (string/format "%n" (g))) (string/format "%n" form))))
# The stack grows or ends at every possible depth
(each form '[(fn deeper [n] (if (= n 0) (not (string 1 2 3 4 5 6 7 8 9 10)) [n (deeper (- n 1))]))
             (fn deeper [n] (if (= n 0) (string 1 2 3 4 5 6 7 8 9 10) [n (deeper (- n 1))]))
             (fn deeper [n] (if (= n 0) (string/replace-all "a" (fn [x] (string x x)) "banana") [n (deeper (- n 1))]))]
  (def [f g] (pair form))
  (loop [n :range [0 150]]
    (assert (deep= (resume (fiber/new (fn [] (f n)))) (resume (fiber/new (fn [] (g n))))) (string/format "%n at depth %d" form n)))
  (loop [limit :range [1 150]]
    (defn run [f]
      (def fib (fiber/new (fn [] (f 20)) :e))
      (fiber/setmaxstack fib limit)
      (def value (resume fib))
      [(string/format "%n" value) (length (debug/stack fib))])
    (assert (= (run f) (run g)) (string/format "%n with a stack limit of %d" form limit))))
# Garbage of C functions gets collected, without help from other instructions
(each [form f] [['(fn [f n kept] (put kept (f 1000) 1) (for i 0 n (f 1000)) (length kept)) buffer/new]
                ['(fn [f n kept] (put kept (f 1000) 1) (for i 0 n (buffer/new 1000)) (length kept)) buffer/new]
                ['(do (defn- tail [f n] (f n)) (fn [f n kept] (put kept (f 1000) 1) (for i 0 n (tail f 1000)) (length kept))) buffer/new]
                ['(fn [f n kept] (put kept (:make f 1000) 1) (for i 0 n (:make f 1000)) (length kept)) {:make (fn [_ n] (buffer/new n))}]]
  (def g (codegen/compile (eval form)))
  (g f 10 (table/weak-keys 1))
  (assert (= 0 (g f 100000 (table/weak-keys 1))) (string/format "%n collects garbage" form)))

# Captured variables are copied when a function ends, for every size of its frame
(loop [size :range [1 45]]
  (def names (map |(symbol "v" $) (range size)))
  (def definitions (seq [[i name] :pairs names] ~(var ,name [x ,i])))
  (def changes (seq [[i name] :pairs names :when (= 0 (% i 3))] ~(set ,name [,name])))
  (each [prefix end]
    ~[[() (do (def show (fn [] ,(tuple/brackets ;names))) (def change (fn [] ,;changes nil)) [show change])]
      [() (do (def show (fn [] ,(tuple/brackets (first names) (last names)))) (def change (fn [] (set ,(last names) x))) (tuple show change))]
      [(defn- other [& xs] (var x xs) [(fn [] (if (function? (first x)) ((first x)) (length x))) (fn [] (def f (last x)) (if (function? f) (f)) (set x [x]) 1)])
       (do (def show (fn [] ,(tuple/brackets ;names))) (other show (fn [] ,;changes)))]
      [(defn- other [f] (def r (f)) [f (fn [] r)]) (do ,;changes (other (fn [] (++ x) ,(last names))))]
      [() (do (def inner (fn [y] (var z y) (fn [] (++ z) (++ x) [x z ,(last names)]))) [(inner 5) (inner 6)])]]
    (check-same ~(do ,prefix
                   (defn callee [x0] (var x x0) ,;definitions ,end)
                   (defn show-all [fs] (map |(if (function? $) ($) (map |(if (function? $) ($) $) $)) fs))
                   (fn [n] (def out @[]) (for i 0 n (array/push out (callee i)))
                     [(show-all (mapcat tuple ;out)) (show-all (mapcat tuple ;out)) (show-all (first out))]))
                [1] [4])))
# Only captured variables stay alive, the others become nil. Bytecode from asm can
# do without a bitset, and then everything stays alive.
(loop [extra :range [0 40 3] [captured kept] :in [['a 1] ['b 1] ['[a b] 2] ['x 0]] tail? :in [false true]]
  (def unused (map |(symbol "u" $) (range extra)))
  (def weak (table/weak-keys 10))
  (def f (eval ~(do (defn- id [f] f)
                  (fn [x weak] ,;(map |~(def ,$ @"unused") unused) (def a @"a") (def b @"b") (def c @"c")
                    (put weak a 1) (put weak b 1) (put weak c 1) ,;(map |~(put weak ,$ 1) unused)
                    ,(if tail? ~(id (fn [] ,captured)) ~(do (def r (fn [] ,captured)) r))))))
  (codegen/compile f)
  (def closures (seq [i :range [0 5]] (f i weak)))
  (gccollect)
  (assert (= (* 5 kept) (length weak)) (string/format "%d of %d variables stay alive" (length weak) (* 5 (+ 3 extra))))
  (assert (deep= (map |($) closures) (seq [i :range [0 5]] (case captured 'a @"a" 'b @"b" 'x i [@"a" @"b"]))) "captured variables"))
(each slots [3 20 21 22 60]
  (def make (fn [] (asm ~{:arity 1 :slotcount ,slots
                          :closures [{:arity 0 :slotcount 2 :environments [-1]
                                      :bytecode [(ldu 0 0 0) (ldu 1 0 ,(- slots 1)) (push2 0 1) (mktup 0) (ret 0)]}]
                          :bytecode [(movn ,(- slots 1) 0) (clo 1 0) (ret 1)]})))
  (def [f g] [(make) (codegen/compile (make))])
  (def results (seq [i :range [0 100]] [(f [i]) (g [i])]))
  (gccollect)
  (each [i [a b]] (pairs results) (assert (= [[i] [i]] (a) (b)) (string/format "%d variables without a bitset" slots))))

# Tuples as keys. Some different ones have the same hash, such as those with nil and false.
(let [key-tuples ['[] '[1 2] '[1] '[nil] '[false] '[[1 2] [3 4]] [] '() [1] '(1) [nil] [false] [true] [nil nil] [false nil] [nil false] [1 2] [2 1] [1 2 3] [0] [-0] [math/nan] [(- math/nan)] [1 math/nan]
                  ["a" "b"] ["a" (string "b" "")] [:a 'b] [[1 2] [3 4]] [[1 2] [3 5]] [["a"]] [[nil]] [[false]] [{:a 1}] [(int/s64 1)] [(int/u64 1)] [math/inf] [-1.5 0.5]
                  (tuple ;(range 30)) (tuple ;(range 31)) [1 [2 [3 [math/nan]]]]]
      copies (map |(if (= :brackets (tuple/type $)) (tuple/brackets ;$) (tuple ;$)) key-tuples)
      others [nil 1 "a" :a 'a false {:a 1} @[] (int/s64 1)]
      all-keys [;key-tuples ;copies ;others]]
  (def tables [@{} (tabseq [[i k] :pairs key-tuples] k i) (tabseq [[i k] :pairs key-tuples :when (even? i)] k i)
               (table/setproto @{[1 2] :own} (table/setproto @{[1 2] :hidden [2 1] :first} @{[2 1] :hidden [0] :second}))
               (tabseq [i :range [0 100]] [i (% i 7)] i)])
  (each form ['(fn [ds ks] (map (fn [k] [(get ds k) (in ds k) (ds k) (get ds k :default) (has-key? ds k)]) ks))
              '(fn [ds ks] (def out @[]) (each k ks (def t (table/clone ds)) (put t k :new) (array/push out (length t) (in t k) (sorted-by describe (values t)))) out)
              '(fn [ds ks] (def out @[]) (def t (table/clone ds)) (each k ks (put t k nil) (array/push out (length t))) (each k ks (put t k 5) (array/push out (length t))) [out t])
              '(fn [ds ks] (def out @[]) (def t (table/clone ds)) (each k ks (array/push out (if-not (nil? (in t k)) (next t k)))) (eachk k t (array/push out k)) out)
              '(fn [ds ks] (def out @{}) (each k ks (unless (nil? k) (update out k (fn [n] (+ 1 (or n 0)))))) [(length out) (map out ks)])]
    (check-same form ;(seq [t :in tables] [t all-keys]))
    (if (not (string/find "table/clone" (string/format "%q" form)))
      (check-same form ;(seq [t :in tables] [(table/to-struct (if (table/getproto t) (table/setproto (table/clone t) nil) t)) all-keys]))))
  # Brackets matter, also when the search for one comes across the other
  (check-same '(fn [n key other] (def out @[]) (for i 0 n (def t @{key 1}) (for j 0 i (put t j j)) (array/push out (get t key) (get t other)) (put t other 2) (array/push out (in t key) (in t other) (length t))) out)
              ;(mapcat (fn [k] [[60 k (tuple ;k)] [60 (tuple ;k) k]]) (map |(tuple/brackets $ "x") (range 20))))
  # Prototypes of structs
  (check-same '(fn [ds ks] (map (fn [k] [(get ds k) (in ds k)]) ks)) [(struct/with-proto {[1 2] 1} [2 1] 2 [0] 3) all-keys]))

# Tables that grow have the same order as in C, for all types of keys and all sizes. Weak
# tables only keep what is still in use.
(let [keys-of [(range 20) (map |(+ 0.5 $) (range 20)) (map string (range 20)) (map keyword (range 20)) (map symbol (map string (range 20)))
               (map |[$] (range 20)) (map |[$ "x"] (range 20)) (map |{:a $} (range 20)) (map int/s64 (range 20)) (map |(* 8 $) (range 20))
               [0 -0 1 -1 math/nan 2] [-0 0 5 6 7] [true false nil :a "a" 'a [1] {:a 1} 1.5] [nil math/nan 1] [[math/nan] [math/nan] 1 2 3]
               [(int/s64 1) 1 2 3 4 5] [1 (int/s64 1) :a :b] [1 [(int/s64 1)] (int/u64 2) 2 3 4]]]
  (each form ['(fn [make ks n] (def t (make n)) (def out @[]) (each k ks (def kept [k]) (array/push out kept) (put t k kept) (array/push out (length t) (pairs t))) [out t])
              '(fn [make ks n] (def t (make n)) (def out @[]) (each k ks (put t k 1) (array/push out (pairs t)) (def kept [k]) (array/push out kept) (put t k nil) (put t kept 2)) [out t])
              '(fn [make ks n] (def t (make n)) (each k ks (put t k nil)) (each k ks (put t k true)) (each k ks (put t k nil)) (each k ks (put t k 4)) [(pairs t) t])
              '(fn [make ks n] (def t @{}) (each k ks (set (t k) :x)) (table/clear t) (each k ks (set (t k) :y)) [(pairs t) t])
              '(fn [make ks n] (def out @[]) (each k ks (def t @{:up n}) (put t k 1) (put t :other 2) (put t [k] 3) (put t 7 4) (array/push out (pairs t))) out)]
    (check-same form ;(seq [ks :in keys-of n :in [0 1 2 3 5 9] make :in [table/new (fn [n] (table/weak n)) (fn [n] (table/clone @{:a 1 :b 2}))]] [make ks n]))))

# Constant keys that are small integers
(each form ['(fn [make] (def t (make)) (put t 0 :a) (put t 1 :b) (put t 2 [t]) (put t 1 :c) (put t 200 0) (put t 0 nil) [(length t) (in t 1) (in t 200)])
            '(fn [make] (def t (make)) (put t 3 :a) (put t 3 nil) (put t 255 1) (put t 0 5) (put t 1 6) t)
            '(fn [make] (def out @[]) (for i 0 20 (def t (make)) (put t 0 i) (put t 1 i) (put t 2 65) (array/push out t)) out)]
  (check-same form ;(map tuple [(fn [] @{}) (fn [] @{0 1 1 2}) (fn [] (table/new 1)) (fn [] (table/weak 0)) (fn [] @[]) (fn [] @[1 2]) (fn [] (array/new 1)) (fn [] @"")
                                (fn [] @"abc") (fn [] {}) (fn [] [1 2 3]) (fn [] nil) (fn [] "abc") (fn [] (math/rng 1)) (fn [] (array ;(range 10)))])))

# Arrays that grow
(loop [form :in ['(fn [make n x] (def a (make)) (for i 0 n (put a (length a) [x i])) [a (length a)])
            '(fn [make n x] (def a (make)) (for i 0 n (set (a i) i)) (put a (+ 3 (length a)) x) (put a (length a) x) a)
            '(fn [make n x] (def out @[]) (for i 0 n (def a (make)) (put a (length a) i) (put a (length a) x) (array/push a 5) (put a (length a) [i]) (put out i a)) out)
            '(fn [make n x] (def out @[]) (for i 0 n (def a (make)) (put a (length a) i) (array/trim a) (put a (length a) x) (array/clear a) (put a 0 1) (put out (length out) (array/slice a))) out)]
      make :in [(fn [] @[]) (fn [] (array/new 1)) (fn [] (array/new 30)) (fn [] @[1 2 3]) (fn [] (array ;(range 9))) (fn [] (array ;(range 10))) (fn [] (array ;(range 11))) (fn [] (array/weak 2))
            (fn [] (array/slice (range 30) 0 5)) (fn [] (def a (array/new-filled 25 0)) (array/clear a) a)]]
  (check-same form ;(seq [n :in [0 1 2 3 9 10 11 12 25 50]] [make n "x"])))

# The memory of what was replaced is free again
(let [grow (codegen/compile (fn [n] (var last nil) (for i 0 n (def a @[]) (for j 0 12 (put a j i)) (def t @{}) (for j 0 9 (put t j i) (put t [j] a)) (set last [a t])) last))]
  (repeat 5
    (def [a t] (grow 20000))
    (gccollect)
    (assert (deep= (array/new-filled 12 19999) a) "contents of an array")
    (assert (and (= 18 (length t)) (all |(and (= 19999 (t $)) (= a (t [$]))) (range 9))) "contents of a table")))

# Slices of all sizes, with all kinds of arguments, in all places where they can be called
(let [items [1 :b "c" [4 5] 0.5 nil true '[7] @{} math/nan]
      values (mapcat |[(tuple ;$) (array ;$) (tuple/brackets ;$)]
                     [[] [1] [1 :b] (slice items) (range 19) (range 20) (range 21) (range 22) (range 60)])
      others ["abcdef" @"abcdef" :abc 'abc nil 5 {:a 1} @{} print (int/s64 1)]
      ranges [[] [nil] [0] [1] [-1] [-2] [3] [100] [-100] [0.5] [math/nan] [math/inf] [-0] ["1"] [2147483647] [-2147483648] [1e10]
              [nil nil] [nil 2] [1 nil] [0 0] [1 -1] [1 -2] [2 1] [-3 -2] [0 -1] [0 21] [0 100] [0 -100] [1 0.5] [0 :a] [0 2147483647] [19 21] [40 -1]
              [0 1 2] [0 1 nil]]]
  (each name '[slice tuple/slice array/slice]
    (each form [~(fn [x r] (case (length r) 0 (do (def y (,name x)) [y]) 1 (do (def y (,name x (r 0))) [y]) 2 (do (def y (,name x (r 0) (r 1))) [y])))
                ~(fn [x r] (case (length r) 0 (,name x) 1 (,name x (r 0)) 2 (,name x (r 0) (r 1)) (,name x ;r)))
                ~(fn [x r] (def f (fn [x a b] (,name x a b))) [(f x (get r 0) (get r 1)) x])
                ~(fn [x r] (def out @[]) (each f [,name ,name length ,name] (array/push out (if (= f length) (f x) (f x ;r)))) out)
                ~(fn [x r] (def y (,name x ;r)) (if (array? y) (do (array/push y 1) (put y 0 2) (put y 30 3))) [y x (get {y 1} y) (get {(tuple ;x) 1} y) (type y) (length y)])]
      (check-same form ;(seq [x :in [;values ;others] r :in ranges] [x r])))))

# Slices without much space on the stack
(check-same '(fn [n] (defn deep [i] (if (= i 0) (length (slice [1 2 3] 1)) (+ 1 (deep (- i 1)))))
               (def f (fiber/new (fn [] (deep n)) :e)) (fiber/setmaxstack f 200) (def r (resume f)) [(fiber/status f) r])
            ;(map tuple (range 40)))

# The order of all types of values, also in tuples
(let [forms (seq [op :in '[< <= > >=]] ~(fn [xs] (def out @[]) (each x xs (each y xs (array/push out (,op x y) (if (,op x y) 1 2)))) out))
      strings ["" "a" "b" "ab" "abc" "\0" "a\0" "a\0b" "\x7f" "\x80" "\xff" "\xffa" "abcdefgh" "abcdefg" "abcdefghi" "abcdefgi" "bbcdefgh" "abcdefgh\xff"
               "0123456789abcdef" "0123456789abcdeg" "0123456789abcdef0" (string "abc" "") (string "abcdefg" "h") (string/repeat "x" 1000) (string (string/repeat "x" 999) "y")]
      table-key @{} buffer @"a"
      simple [nil true false 0 -0 1 -1 0.5 math/inf (- math/inf) math/nan (- math/nan) "a" :a 'a "b" :b 'b :abcdefghi 'abcdefghi table-key @{} @[] @[1] buffer @"a"
              print describe (fn []) {:a 1} {:a 1} {:b 1} (int/s64 1) (int/s64 2) (int/s64 1) (int/u64 1) (math/rng 1)]
      tuples [[] [1] [1 2] [2] [2 1] [nil] ["a"] ["b"] ["a" 1] [math/nan] [(- math/nan)] [math/nan 1] [[]] [[1]] [[1] 2] [[1] 1] [[1 2] 1] [[1 [2 "a"]] 3] [[1 [2 "b"]] 3]
              [[1 [2 "b"]] 2] '[] '[1] ['[1]] ['[1] 0] [{:a 1}] [{:a 2}] [(int/s64 1)] [(int/s64 2)] [table-key] [print] [true] [false] [[[[[] 1] 2] 3] 4] [[[[[] 1] 2] 3] 5]]]
  (each form forms (check-same form [strings] [simple] [tuples] [(map tuple simple)] [(map |[1 "same" $ 2] strings)] [[;simple ;(take 10 strings) ;tuples]])))

# What is in memory after the end of a string does not matter
(let [compare-all '(fn [xs ys] (def out @[]) (each x xs (each y ys (array/push out (< x y) (> x y) (<= y x)))) out)]
  (repeat 2000 (string/repeat "\xff" 7))
  (gccollect)
  (def short (seq [i :range [0 1000]] (string "a" "")))
  (check-same compare-all [["a\0a" "a\0" "a\0\0\0" "a"] short] [short ["a\0a" "a\0" "a\0\0\0" "a"]]))

# Tuples in each other, up to and beyond the depth that machine code compares
(check-same '(fn [depth wrap] (def out @[]) (each [a b] [[1 1] [1 2] ["b" "a"] [math/nan math/nan]]
               (var x a) (var y b) (for i 0 depth (set x (wrap x)) (set y (wrap y)))
               (array/push out (< x y) (<= x y) (> x y) (>= x y) (< y x) (< x x) (>= [x 1] [y 2]))) out)
            ;(seq [d :in [0 1 2 3 10 61 62 63 64 65 66 200] wrap :in [|[$] |[$ 1] |[1 $ 2]]] [d wrap]))

# Other types in loops that have numbers in registers, and when the types change
(check-same '(fn [xs n] (var sum 0.5) (var less 0) (for i 0 n (def x (in xs (% i (length xs)))) (def y (in xs (% (* i 7) (length xs))))
               (set sum (+ sum (* i 1.5))) (if (< x y) (++ less) (set sum (- sum less))) (if (>= x y) (+= sum 0.25))) [sum less])
            [[1 2 3 4 5] 2000] [["a" "b" "c" "d"] 2000] [[1 "a" [1 2] [1 3] :b nil 2] 5000] [[[1 math/nan] [1 2] math/nan 3 {:a 1}] 5000])
(check-same '(fn [xs] [(sort (array/slice xs)) (sort (array/slice xs) >) (sorted-by |[(length $) $] xs)])
            [(seq [i :range [0 300]] (string (% (* i 7919) 1009)))]
            [(seq [i :range [0 300]] [(% (* i 31) 17) (string (% (* i 7919) 1009))])])

# Patterns
(defn check-peg
  "Compare all functions for patterns with and without machine code, from every position"
  [grammar & texts]
  (def bytecode (peg/compile grammar))
  (def compiled (codegen/compile (peg/compile grammar)))
  (assert (nil? (codegen/code bytecode)) "bytecode of pattern")
  (assert (string? (codegen/code compiled)) "machine code of pattern")
  (var bad nil)
  (each text texts
    # Rules must not see what is behind the end
    (def longer (buffer text "ab1 \n"))
    (buffer/popn longer 5)
    (each [f & args] [[peg/match text] [peg/match longer] [peg/find text] [peg/find-all text]
                      [peg/replace-all "<>" text] [peg/replace-all (fn [& xs] (string/format "%n" xs)) text]]
      (def starts (if (and (= f peg/match) (< (length text) 20)) (range (inc (length text))) [0]))
      (each start starts
        (defn call [pattern] # Also returns what (??) prints
          (def printed @"")
          (def result (outcome (fn [] (with-dyns [:err printed] (f pattern ;args start "first" 2))) []))
          (string/format "%s, printed %n" result printed))
        (def expected (call bytecode))
        (def got (call compiled))
        # Accumulated text can contain addresses of arrays
        (unless (or (= expected got) (= (mask-addresses expected) (mask-addresses got)))
          (set bad (string/format "%n on %n from %d: expected %s, got %s" grammar text start expected got))))))
  (assert (nil? bad) (or bad (string/format "%n" grammar))))

(defn pair-peg [grammar]
  [(peg/compile grammar) (codegen/compile (peg/compile grammar))])

(def peg-texts ["" "a" "b" "ab" "ba" "aab" "abab" "1" "a1" "12 ab" " \n" "a\nb\n" "\0" "\xff" "aaaaa" "9\x80" "qJ"])

# Bytes and sets of them
(each rule ["" "a" "ab" "aba" "abab" 0 1 2 3 -1 -2 0x7fffffff -0x7fffffff
            '(range "ab") '(range "\0\xff") '(range "\x80\xff") '(range "\0a") '(range "09" "az") '(range "aa")
            '(set "") '(set "a") '(set "ab") '(set "b1") '(set " \n1") '(set "\xffa") '(set "\0\xff") '(set "\xf0\xff")
            '(set "a\xe0") '(set " _") '(set " `") '(range "\0`" "b\xff") :d :a :w :s :S :h '(??)]
  (check-peg rule ;peg-texts)
  (check-peg ~(any ,rule) ;peg-texts)
  (check-peg ~(some ,rule) ;peg-texts)
  (check-peg ~(<- (some (* ,rule 1))) ;peg-texts)
  (check-peg ~(* (if ,rule 1) (<- (if-not ,rule 1))) ;peg-texts)
  (check-peg ~(* (not ,rule) (<- 1)) ;peg-texts)
  (check-peg ~(* (<- (to ,rule)) ($)) ;peg-texts)
  (check-peg ~(* (<- (thru ,rule)) ($)) ;peg-texts)
  (check-peg ~(* (look 1 ,rule) (<- 1)) ;peg-texts)
  (check-peg ~(* 1 (look -1 ,rule) ($)) ;peg-texts))
(each n [;(range 1 18) 23 24 31 63 64 65 72]
  (def text (string/slice (string/repeat "0123456789abcdef" 6) 0 n))
  (check-peg text text (string text "x") (string/slice text 0 -2))
  (loop [i :in [0 (div n 2) (dec n)]]
    (def other (buffer text))
    (put other i 0xff)
    (check-peg text (string other))))

# Rules made of others, with captures that have to go away again
(def peg-parts ['(* (<- "a") "b") '(<- 1) '(+ (* (<- "a") (<- "a")) (<- "b")) '(any (* (<- "a") (? "b"))) '(* ($) "a" ($)) '(constant 7)])
(each a peg-parts
  (loop [form :in ['(* A (<- 1)) '(+ A (<- 1)) '(+ (* A "1") (* A "b") ($)) '(any A) '(some A) '(? A) '(between 2 3 A) '(between 1 1 A)
                   '(between 0 0 A) '(between 1 0 A) '(between 3 2 A) '(at-least 2 A) '(at-most 2 A) '(any (+ (* A "b") A 1))
                   '(* (if A (<- 1)) ($)) '(* (if-not A (<- 1)) ($)) '(+ (if A 1) ($)) '(+ (if-not A 1) ($)) '(+ (not A) ($)) '(* (not A) ($)) '(* (not (not A)) ($)) '(* (look 1 A) ($)) '(* (look 9 A) ($))
                   '(* 1 (look -1 A) ($)) '(* 1 (look -2 A) ($))
                   '(* (to A) ($)) '(* (thru A) ($)) '(* (to (* A -1)) ($)) '(* (thru (* A -1)) ($)) '(* A (drop A) ($)) '(* A (only-tags A) ($))
                   '(<- A) '(% A) '(* "a" (% (any (+ A (<- 1))))) '(% (* (<- "a") (% A) (group A) (<- (% A :t)))) '(group A) '(group (any A))
                   '(% (* (<- 1) (/ A "x") (/ A 5))) '(+ (% (* A "1")) (* A ($))) '(% (+ (* (<- 1) (group (* A "1"))) (<- 1)))
                   '(nth 0 A) '(nth 1 A) '(nth 1 (any A)) '(+ (nth 1 A) ($)) '(/ A 3) '(/ A {"a" 1}) '(/ A @{"b" 1}) '(/ A type)
                   '(cmt A nil?) '(+ (cmt (* A 1) nil?) ($)) '(cms A array) '(cmt A type) '(number A) '(* (number (some (+ A 1)) 16) ($)) '(+ (number (* A 1)) ($))
                   '(error A) '(* (<- 1) (error (* A "b"))) '(+ (error (* A "1")) ($)) '(error (drop A))
                   '(sub A (* A -1)) '(sub (to -1) (any (+ A 1))) '(til "b" A) '(til A (any 1)) '(split "b" (any A)) '(split A (<- (any 1)))
                   '(lenprefix (/ A 2) A) '(lenprefix ($) A)]]
    (def prepared (postwalk |(case $ 'A a 'type type 'array array 'nil? nil? $) form))
    (check-peg prepared ;peg-texts)))
(check-peg ~(any (/ (<- 1) ,(fn [x] (string x x)))) ;peg-texts)
(check-peg ~(any (cmt (<- 1) ,(fn [x] (if (= x "b") nil [x])))) ;peg-texts)
(check-peg ~(any (cms (<- 1) ,(fn [x] [x x]))) ;peg-texts)
(check-peg ~(any (/ (<- 1) ,(fn [x] (if (= x "b") (error "b is not allowed") x)))) ;peg-texts)
(check-peg ~(* (argument 0) (argument 1) (argument 2) (any (* (line) (column) 1))) ;peg-texts)
(check-peg ~(* (int 1) (uint-be 2) (? (int-be 7))) "abcdefghijkl" "a" "ab" "\xff\xff\xff\xff")

# Tags
(each grammar ['(* (<- 1 :x) (any (+ (backmatch :x) (* (<- 1 :x) (backref :x)))))
               '(+ (* (<- 1 :x) (<- 1 :y) "b") (* (<- 1 :y) (? (backref :x)) (backref :y)))
               '(any (+ (* (<- "a" :x) "1") (* (<- 1 :y) (? (backref :x)))))
               '(* (<- 1 :x) (unref (* (<- 1 :x) (<- (? 1) :y)) :x) (? (backref :x)) (? (backref :y)))
               '(* (<- 1 :x) (unref (<- 1 :x)) (backref :x))
               '(* (only-tags (<- 1 :x)) (drop (<- 1 :x)) (backref :x))
               '(% (* (<- 1 :x) (any (+ (backmatch :x) (<- 1))) (backref :x)))
               '(* (% (* (<- 1) (constant "-")) :x) (? (backref :x :y)) (backref :y))
               '(* (not (<- "b" :x)) (if (<- 1 :y) 1) (to (* (<- 1 :x) -1)) (? (backref :x)) (backref :y))]
  (check-peg grammar ;peg-texts))

# Rules that use each other
(check-peg '{:main (* "(" (any (+ :main "x")) ")")} "()" "(x(x)x)" "((x)" "(((())))x")
(check-peg '{:main (+ (* :pair -1) (* 1 :main)) :pair (* :item (? :item)) :item (<- (+ "a" (* "b" :item)))} ;peg-texts "11bbab")
(check-peg '{:main (% :item) :item (* (<- 1) (? (% :item)))} ;peg-texts)
(check-peg '{:main (split "b" :part) :part (* (<- (any "a")) (? (sub 1 :main)))} ;peg-texts)
(def nested (reduce (fn [rule i] (case (% i 3) 0 ~(* ,rule (any "1")) 1 ~(+ (* ,rule "b") (<- ,rule)) ~(group ,rule))) '(<- 1) (range 24)))
(check-peg nested "a" "ab" "abb" "a1b1b" "")

# Depth, which rules at the end of others do not use
(def parens '{:main (* "(" (any :main) ")")})
(each n [100 340 341 342 343 509 510 511 512 513 1000 1100]
  (check-peg parens (string (string/repeat "(" n) (string/repeat ")" n)))
  (check-peg '{:main (+ (* "a" :main "b") "")} (string (string/repeat "a" n) (string/repeat "b" n))))
(check-peg '{:main (+ -1 (* 1 :main))} (string/repeat "x" 30000))
# More often than the depth, so that it has to be the same again after each rule
(check-peg '(any (* (sub "a" 1) "b")) (string/repeat "ab" 1100))
(check-peg '(split "b" (* (sub "a" 1) (? 1))) (string (string/repeat "ab" 1100) "a"))
(check-peg '{:main (% (+ -1 (* (<- 1) :main)))} (string/repeat "x" 1000) (string/repeat "x" 1030))
(check-peg '{:main (% (% (+ -1 (* (<- 1) :other)))) :other (% :main)} (string/repeat "x" 100))

# Captures of all lengths, which have the hash and the final 0 of other strings
(def peg-long (string/from-bytes ;(seq [i :range [0 1200]] (+ 128 (% (* i 37) 101)))))
(each [name grammar] (pairs {"capture" ~(* (constant 1) (<- (to "|")) "|")
                             "tag" ~(* (constant 1 :a) (<- (to "|") :b) "|" (drop (backref :a)))
                             "accumulate" ~(* (constant 1) (% (* "" (<- (to "|")) (constant "+") (/ 0 "/") (/ 0 ,-) ($) "|")))})
  (def pattern (codegen/compile (peg/compile grammar)))
  (for n 0 600
    (def expected (string/slice peg-long n (+ n (% (* n 7) 600))))
    (each start [0 1 5]
      (def wanted (string/slice expected (min start (length expected))))
      (def got (last (peg/match pattern (string expected "|") (min start (length expected)))))
      (def end (length expected))
      (assert (= got (if (= name "accumulate") (string wanted "+/0" end) wanted)) (string/format "%s of length %d" name (length wanted)))
      (assert (= 1 (get {wanted 1} (if (= name "accumulate") (string/slice got 0 (length wanted)) got))) "hash of capture")
      # Fails for strings without the 0
      (when (get root-env 'os/getenv) (assert (nil? (os/getenv got)) "end of capture")))))
(check-peg '(% (any (+ (* "a" (constant :key)) (* "b" (constant symbol)) (* "1" (constant 2.5)) (* " " (constant nil)) (* "\n" (constant @"buffer")) (<- 1)))) ;peg-texts)
(check-peg ~(any (+ (cmt (<- "a") ,(fn [x] nil)) (cmt (<- "a") ,(fn [x] false)) (cmt (* (<- 1) ($)) ,(fn [& xs] (tuple/slice xs))) (<- 1))) ;peg-texts)
(check-peg ~(any (+ (* "a" (/ "" ,(fn [& xs] (length xs)))) (/ (* (<- 1) (<- 1)) ,(fn [& xs] (length xs))) (/ (<- 1) ,error))) ;peg-texts)
(check-peg ~(any (* (cmt (<- 1) ,string? :a) (backref :a) (? (/ (<- "b") ,length :a)) (backref :a) ($ :a) (constant 5 :b) (backref :b) (backref :a))) ;peg-texts)
(check-peg ~(any (% (* (<- 1 :a) (% (<- 1 :b)) (backref :a) (backref :b) ($) (constant "x" :b)))) ;peg-texts)
(check-peg ~(% (any (+ (/ (* (<- "a") (<- 1)) ,(fn [x y] (string y x))) (/ (<- 1) ,(fn [x] @[x]))))) ;peg-texts)

(check-peg ~(* (/ (* (<- 1 :a) (<- (? 1) :b)) ,(fn [& xs] (length xs)) :c) (backref :a) (backref :b) (backref :c)) ;peg-texts)
(check-peg ~(* (cmt (* (<- 1 :a) (<- (? 1) :b)) ,(fn [& xs] (length xs))) (backref :a) (backref :b)) ;peg-texts)
(check-peg ~(* (/ (<- 1 :a) "x" :b) (backref :a) (backref :b)) ;peg-texts)
(for n 0 40
  (check-peg ~(* (between ,n ,n (<- 1 :b)) (<- "|" :a) (any (<- 1 :b)) (backref :a)) (string (string/repeat "x" n) "|" (string/repeat "y" 100))))
(each [grammar text]
  [['(* (any (<- 1 :a)) (backref :a)) (string/repeat "ab" 5000)]
   ['(any (+ (* "a" ($ :a)) (<- 1))) (string/repeat "ab" 5000)]
   ['(% (any (<- 1))) (string/repeat "ab" 50000)]
   ['(% (any (<- (between 1 100 1)))) (string/repeat "abcdefghijk" 9000)]
   ['(any (+ (* "|" (% (any (if-not "|" (<- 1)))) "|") 1)) (string "|" (string/repeat "ab" 50000) "|abc|" (string/repeat "xyz" 40000) "|")]]
  (assert (deep= ;(map |(peg/match $ text) (pair-peg grammar))) (string/format "%n on long text" grammar)))
(let [matches (seq [p :in (pair-peg '(any (<- 1)))]
                (gccollect)
                (def before (gcinterval))
                (gcsetinterval 100000)
                (def weak (table/weak-values 1))
                ((fn [] (put weak 1 @[1 2 3])))
                ((fn [& xs] (length xs)) 1 2 3 4 5 6 7 8 9 10 11 12 13 14 15 16)
                (var i 0)
                (while (and (< i 100000) (pos? (length weak))) (peg/match p "abcdefghijklmnopqrst") (++ i))
                (gcsetinterval before)
                i)]
  (assert (< 10 (matches 0) 10000) "captures were collected")
  (assert (= ;matches) (string/format "captures collected after %n" matches)))

# Strings from captures are garbage like all others
(def capture-all (codegen/compile (peg/compile '(any (<- 1)))))
(def before-captures (gcinterval))
(gcsetinterval 5000)
(repeat 200 (assert (deep= @["x" "yz"] (peg/match (codegen/compile (peg/compile '(* (<- 1) (<- 2)))) "xyz")) "captures with garbage")
  (assert (= 300 (length (peg/match capture-all (string/repeat "ab1" 100)))) "many captures"))
(gcsetinterval before-captures)

# Many patterns, whose code is freed
(repeat 200 (codegen/compile (peg/compile '(<- (some :d)))))
(gccollect)

# A pattern can be in use while its functions match with it
(var reentrant nil)
(defn match-inside [x] (peg/match reentrant (string/slice x 1 -2)))
(set reentrant (codegen/compile (peg/compile ~(any (+ (/ (<- (* "(" (to ")") ")")) ,match-inside) (<- 1))))))
(assert (deep= @["a" @["b" "c"] "d"] (peg/match reentrant "a(bc)d")) "reentrant pattern")

# Automatic compilation
(codegen/auto true)
(def seldom (peg/compile '(* (<- "ab") "c")))
(peg/match seldom "abc")
(assert (nil? (codegen/code seldom)) "pattern used once")
(def often (peg/compile '(* (<- "ab") "c")))
(repeat 1000 (assert (deep= @["ab"] (peg/match often "abc")) "pattern used often"))
(assert (string? (codegen/code often)) "code of pattern used often")
(assert (deep= @[10000] (peg/match '(* (any "a") ($)) (string/repeat "a" 10000))) "long text")
(codegen/auto false)

# Recursion, tail calls and loops
(check-same '(fn fib [n] (if (< n 2) n (+ (fib (- n 1)) (fib (- n 2))))) [20])
(check-same '(fn count-down [n] (if (pos? n) (count-down (- n 1)) :done)) [100000])
(each f (pair '(fn nested [n] (+ 1 (nested n))))
  (def fib (fiber/new f :e))
  (fiber/setmaxstack fib 10000)
  (assert (= "stack overflow" (resume fib 1)) "stack overflow"))
(check-same '(fn [n] (var s 0) (loop [i :range [0 n] :when (odd? i) x :in [1 2 3]] (+= s (* x i))) s) [1000])
(check-same '(fn [xs] (def out @[]) (eachp [k v] xs (array/push out [k v])) (sort out))
            [[1 2 3]] [@{:a 1 :b 2}] ["abc"])
(check-same '(fn [] (seq [x :in (coro (yield 1) (yield 2))] x)) [])

(assert (= [false "rhs must be valid 32-bit signed integer, got 2147483648.000000"]
           (protect ((fn [a b] (band a b)) 1 2147483648))) "bitwise operand in error message")

# Loops are specialized for numbers, and must notice when something is not one
(def sum-until '(fn [n x] (var s 0) (for i 0 n (when (= i 5) (set s x)) (+= s i)) s))
(check-same sum-until ;(map (fn [x] [10 x]) operands))
(check-same '(fn [n x] (var last nil) (for i 0 n (set last (if last (+ last x) i))) last)
            ;(map (fn [x] [4 x]) operands))
(check-same '(fn [xs] (var s 0) (each x xs (+= s x)) s)
            [[1 2 3]] [[1 (int/s64 2) 3]] [[1 math/nan 3]] [[1 "a"]] [[]] [@{:a 1}])
(check-same '(fn [n] (var a 0) (for i 0 n (def c (fn [] (set a (string a)))) (if (= i 3) (c)) (set a (if (string? a) 7 (+ a 1)))) a)
            [3] [4] [10])
(check-same ~(fn [n] ,;(seq [i :range [0 30]] ~(var ,(symbol "v" i) ,i))
               (for i 0 n ,;(seq [i :range [0 30]] ~(+= ,(symbol "v" i) (* i ,(symbol "v" (% (+ i 7) 30))))))
               [,;(seq [i :range [0 30]] (symbol "v" i))])
            [0] [1] [5])

# Compare random loops that mix types, control flow, closures and calls
(defn random-loop
  [rng]
  (defn pick [xs] (in xs (math/rng-int rng (length xs))))
  (def vars '[a b c d])
  (var depth 0)
  (defn expr [n]
    (def leaf (or (= n 0) (< (math/rng-uniform rng) 0.25)))
    (if leaf
      (if (< (math/rng-uniform rng) 0.03)
        (pick [nil "s" :k])
        (pick [;vars ;vars 'i 'i 0 1 -1 3 0.5 100 200]))
      (case (pick [:num :num :num :num :bit :cmp :if :call :get :len :yield :next :order])
        :num [(pick '[+ - * / + - * mod % div]) (expr (- n 1)) (expr (- n 1))]
        :bit [(pick '[band bor bxor blshift brshift brushift]) (pick '[i i 5 c]) (pick [0 1 3 'i])]
        :cmp [(pick '[< > <= >= = not=]) (expr (- n 1)) (expr (- n 1))]
        :if ['if (expr (- n 1)) (expr (- n 1)) (expr (- n 1))]
        :call ['h (expr (- n 1))]
        :get [(pick '[get get in]) 'xs (pick '[i i 0 1 (% i 2) a])]
        :len ['length (pick '[xs xs a])]
        :next ['next 'xs (pick '[nil i a c (% i 3)])]
        :order ['cmp (expr (- n 1)) (expr (- n 1))]
        :yield ['yield (expr (- n 1))])))
  (defn statement []
    (case (pick [:set :set :set :set :when :put :loop :closure :break])
      :set ['set (pick vars) (expr 2)]
      :when ['if (expr 1) (statement) (statement)]
      :put ['put 'xs (pick '[i i 0 (length xs)]) (expr 1)]
      :closure ['g (expr 1)]
      :break ['if ['= 'i 7] ['break]]
      :loop (if (>= depth 2)
              ['set (pick vars) (expr 1)]
              (do
                (++ depth)
                (def body (seq [_ :range [0 2]] (statement)))
                (-- depth)
                ~(for i 0 ,(pick [3 9]) ,;body)))))
  # d is captured by a closure in half of all functions
  ~(fn [a b h xs]
     (var a a) (var b b) (var c 0) (var d 1)
     (defn g [x] ,(pick '[(set d x) x]))
     (for i 0 9 ,;(seq [_ :range [0 (+ 1 (math/rng-int rng 5))]] (statement)))
     [a b c d xs]))

(defn trace-outcome
  "Like outcome, but with yielded values, and answers for some of them"
  [f a b]
  (def log @"")
  (def fib (fiber/new (fn [] (f a b (fn [x] (if (number? x) (+ x 1) x)) @[1 2.5 3 -4 5 6 7 8 9 10])) :yei))
  (var answer nil)
  (var steps 0)
  (while (and (fiber/can-resume? fib) (< (++ steps) 100))
    (def value (resume fib answer))
    (set answer (if (= 0 (% steps 5)) :other steps))
    (buffer/format log "%v %n\n" (fiber/status fib) value))
  (string log))

(defn fuzz-loops [seed n]
  (def rng (math/rng seed))
  (def inputs [[1 2] [0.5 -3] [nil 1] ["s" 2] [math/nan 1] [(int/s64 5) 3] [1e10 -0] [2147483647 [1 2]]])
  (var failure nil)
  (for i 0 n
    (def form (random-loop rng))
    (def bytecode (eval form))
    (def compiled (codegen/compile (eval form)))
    (each [a b] inputs
      (def expected (trace-outcome bytecode a b))
      (def got (trace-outcome compiled a b))
      (unless (= expected got)
        (set failure (string/format "%q with %q %q\nexpected:\n%sgot:\n%s" form a b expected got))
        (break)))
    (if failure (break)))
  failure)
(if-let [failure (fuzz-loops (scan-number (os/getenv "JANET_FUZZ_SEED" "1"))
                             (scan-number (os/getenv "JANET_FUZZ_COUNT" "300")))]
  (assert false failure)
  (assert true "random loops"))

# Known callees, which can change their minds
(check-same '(do (defn callee [a b] (def c (+ a b)) (if (> c 10) :big [c (type nil)])) (fn [x] [(callee x 1) (callee 1 x)]))
            [1] [20] ["a"])
(check-same '(do (defn callee [a] a) (fn [& args] (callee ;args))) [] [1] [1 2])
(check-same '(fn self [n] (if (= n 0) [] [n ;(self (- n 1))])) [5])
(check-same '(fn self [n a b c] (def d (+ a b)) (if (= n 0) [a b c d] (self (- n 1) b c d))) [0 1 2 3] [9 1 2 3])
(check-same '(fn self [n a b] (def f (fn [] [n a])) (if (= n 0) (f) (self (- n 1) (f) a))) [5 1 2])
(check-same '(fn self [n] (var f self) (if (= n 0) :end (do (if (= n 2) (set f (fn [x] [:other x]))) (f (- n 1))))) [1] [5])
(check-same '(fn self [n & more] (if (= n 0) more (self (- n 1) n ;more))) [4])
(check-same '(do (defn ev? [n self other] (if (= n 0) true (other (- n 1) other self)))
                 (defn od? [n self other] (if (= n 0) false (other (- n 1) other self)))
                 (fn [n] (ev? n ev? od?)))
            [10] [11] [1000])
(check-same '(do (defn wide [a b c d e f g h] (def x (+ a h)) [a b c d e f g h x]) (defn small [x] (wide x 2 3 4 5 6 7 8)) (fn [x] [(small x) x])) [1])
(def callee-b (codegen/compile (eval '(fn callee-b [x] (* x 2)))))
(def caller-b (codegen/compile (eval ~(fn [x] (+ 1 (,callee-b x))))))
(assert (= 7 (caller-b 3)) "known callee")
(def negate-b (codegen/compile (eval '(fn negate-b [x] (- x)))))
(def first-of-2 (codegen/compile (eval '(fn first-of-2 [x y] x))))
(def fail-b (codegen/compile (eval '(fn fail-b [x] (error x)))))
(check-same ~(fn [x] ((if (> x 0) ,callee-b ,negate-b) x)) [1] [-1])
(check-same ~(fn [x] ((if (> x 0) ,negate-b ,callee-b) x)) [1] [-1])
# The compiler checks the arity of constants, unless there is a splice
(check-same ~(fn [x] (def y (,callee-b ;[x x])) y) [1])
(check-same ~(fn [x] (def y (,first-of-2 ;[x])) y) [1])
(check-same ~(fn [x] (,callee-b ;[])) [1])
(check-same ~(fn [x] (,first-of-2 ;[x 1 2])) [1])
(check-same '(fn self [x y] (def z (self x)) z) [1 2])
(check-same '(fn self [x y] (self x)) [1 2])

# Reused frames are marked as such
(each form [~(fn [x] (,fail-b x)) '(fn self [x] (if (= x 0) (error :end) (self (- x 1))))]
  (def f (codegen/compile (eval form)))
  (def failing (fiber/new (fn [] (def y (f 3)) y) :e))
  (resume failing)
  (assert (= :error (fiber/status failing)) "error after tail call")
  (assert (get (first (debug/stack failing)) :tail) "tail call flag"))

# Inlined functions
(def small-functions
  (map eval '[(fn [x] x) (fn [x] nil) (fn [x] (+ x 1)) (fn [x] (* 2 (- x 1.5))) (fn [x] (= x nil)) (fn [x] (= x :a)) (fn [x] (not= x "a"))
              (fn [x] (if x 1 :no)) (fn [x] (if (< x 2) (error [:small x]) x)) (fn [x] (def y (+ x 1)) (def z (* y 2)) (in [1 2 3] z))
              (fn [x] (var y nil) (if (= x 1) (set y 5)) (+ y x)) (fn [x] (get x 0)) (fn [x] (length x)) (fn [x] (put x :new 1))
              (fn [x] (def [a b] x) (+ a b)) (fn [x] (if (= x 1) (do (def a 7) (+ a x)) (do (def b x) (in b :k)))) (fn [x] (% x 3))
              (fn [x] (error x)) (fn [x] (band x 3)) (fn [x] (next x)) (fn [x] "constant") (fn [x] (if-let [a (get x 0)] (if (> a 1) a 0) -1))]))
(def small-arguments (seq [x :in [0 1 2 -1 1.5 math/nan nil true false :a 'a "a" "text" [1 2] [2] [] {:k 5} [:a] (int/s64 3) print]] [x]))
(each f small-functions
  (check-same ~(fn [x] (def y (,f x)) y) ;small-arguments)
  (check-same ~(fn [x] [(,f x) x (,f x)]) ;small-arguments)
  (check-same ~(fn [x] (var s 0) (for i 0 20 (def r (,f i)) (if (number? r) (+= s r) (++ s))) (def r (,f x)) [s r]) ;small-arguments)
  (check-changing ~(fn [x] (def y (,f x)) (def z (,f x)) [y z]) [@{}] [@[]] [@[1 2]] [@"ab"]))
(each f (map eval '[(fn [x y] (- x y)) (fn [x y] (if (< x y) x y)) (fn [x y] (in x y)) (fn [x y] (= x y)) (fn [x y] (put x y 1))])
  (check-same ~(fn [x y] (def z (,f x y)) [x z (,f y x)]) ;(seq [[x] :in small-arguments [y] :in small-arguments] [x y])))
(check-same ~(fn [n] (def f ,(fn [] 5)) (def g ,(fn [a b c d e] (- a b c d e))) (var s 0) (for i 0 n (+= s (f) (g 1 i 2 s 3))) s) [0] [50])

# Slots, position and source of all frames are the same after an error, and so are values that were changed before
(def root-trace trace)
(defn failure [f & args]
  (def fib (fiber/new (fn [] (def r (f ;args)) r) :e))
  [(resume fib) (fiber/status fib)
   (map (fn [{:name name :pc pc :slots slots :tail tail :source-line line}] [name pc tail line (freeze slots)]) (debug/stack fib))])
(def failing-functions
  (map eval '[(fn small-a [x y] (def a (+ x 1)) (def b (if (> a 5) (do (def c a) (* c y)) a)) (+ b y))
              (fn small-b [x y] (var a nil) (if (= x 1) (set a [x])) (def b (in y 0)) (if a (error b) (+ a b)))
              (fn small-c [x y] (put y :x x) (def z (in y :x)) (+ z :a))]))
(each f failing-functions
  (each caller [~(fn caller [x y] (def a [x]) (def b (,f x y)) [a b]) ~(fn caller [x y] (var r nil) (for i 0 9 (set r (,f (+ x i) y))) r)]
    (def [bytecode compiled] (pair caller))
    (each args [[1 2] [1 :a] [9 :a] [nil 1] [1 [1]] [2 [1]] [1 @{0 1}] [1 @{}] [2 @[4]] [1 (int/s64 2)]]
      (def copy |(map (fn [x] (if (table? x) (table/clone x) (if (array? x) (array/slice x) x))) args))
      (def [want got] (map |(string/format "%n" (failure $ ;(copy))) [bytecode compiled]))
      (assert (= ;(map mask-addresses [want got])) (string/format "%n with %n:\n%s\n%s" caller args want got)))))

# Inlined functions that call each other, both with regular and with tail calls
# Only definitions at the top level are constants, which is what inlining needs
(def nested-functions
  (let [env (make-env)]
    (map |(eval $ env)
         '[(defn leaf [x y] (def a (+ x 1)) (if (= x 5) (error [:leaf x]) (- a y)))
           (defn regular [x y] (var kept nil) (if (> y 1) (set kept y)) (def z (leaf x y)) (def [p] [kept]) (+ z (if kept kept 0)))
           (defn plain [x y] (var kept nil) (if (> y 1) (set kept y)) (def z (leaf x y)) (+ z (leaf z x) (if kept kept 0)))
           (defn swapped [x y] (leaf y x))
           (defn wrapper [x y] (def t (* x 2)) (swapped t y))
           (defn deep [x y] (def u (wrapper x y)) (def v (plain u y)) (wrapper v u))
           (defn partial [x y] (if (= y 3) (string x y) (swapped x y)))
           (defn sometimes [x y] (var z 0) (if (= y 1) (set z (leaf x y))) (+ z (leaf x y)))
           (defn late [x y] (if (= x 5) (error x)) (def a (+ x 1)) (def b (* a y)) (- b a))
           (defn twice [x y] (def z (late 1 2)) (+ z (late x y)))
           (defn many [x y] (deep (deep x y) (deep y x)))])))
(each f (filter |(not (index-of ($ :name) ["leaf" "late"])) (map disasm nested-functions))
  (assert (find |(= (first $) 'ldc) (f :bytecode)) "calls a constant function"))
(def nested-arguments (seq [x :in [0 1 2 4 5 6 nil :a] y :in [0 1 2 3 5 6 nil "s"]] [x y]))
(each f nested-functions
  (check-same ~(fn [x y] (def z (,f x y)) [x z y]) ;nested-arguments)
  (check-same ~(fn [n y] (var s 0) (for i 0 n (def r (,f (% i 4) y)) (if (number? r) (+= s r))) s) [0 0] [30 0] [30 1] [30 3])
  (def [bytecode compiled] (pair ~(fn caller [x y] (def a [x]) (def b (,f x y)) [a b])))
  (each args nested-arguments
    (def [want got] (map |(mask-addresses (string/format "%n" (failure $ ;args))) [bytecode compiled]))
    (assert (= want got) (string/format "%n with %n:\n%s\n%s" f args want got)))
  (def traces
    (map (fn [g] (seq [limit :range [0 120 3]]
                   (def fib (fiber/new (fn [] (def r (g 1 2)) r) :e))
                   (fiber/setmaxstack fib limit)
                   (def result (resume fib))
                   (string/format "%n %n" result (map |[($ :name) ($ :pc) ($ :tail)] (debug/stack fib))))) [bytecode compiled]))
  (assert (deep= ;(map |(map mask-addresses $) traces)) "stack limit in nested calls"))
# Functions that call each other, and chains that are longer than the limits
(let [ping-pong '(do
                   (var pong nil)
                   (def table-of-functions @[])
                   (defn ping [n] (if (< n 1) :done ((in table-of-functions 0) (- n 1))))
                   (array/push table-of-functions (fn pong [n] (if (< n 1) :pong (ping (- n 1)))))
                   (fn [n] (def r (ping n)) r))]
  (check-same ping-pong [0] [1] [10] [11]))
(def cyclic-source
  {:arity 1 :min-arity 1 :max-arity 1 :slotcount 4
   :bytecode '@[(ltim 1 0 1) (jmpno 1 2) (ret 0) (subim 2 0 1) (push 2) (ldc 3 0) (tcall 3)]})
(defn cycle []
  # The constants of a function can only refer to an earlier one, so go through an array
  (def link @[nil])
  (def first-function (asm (merge cyclic-source {:constants [(fn [n] (if-let [f (in link 0)] (f n) n))]})))
  (def second-function (asm (merge cyclic-source {:constants [first-function]})))
  (put link 0 second-function)
  second-function)
(check-same ~(fn [n] (def r (,(cycle) n)) r) [0] [1] [2] [50])
(var chain (eval '(fn link [x] (+ x 1))))
(for i 0 60 (set chain (eval (if (even? i) ~(fn link [x] (,chain x)) ~(fn link [x] (def y (,chain x)) (+ y 1))))))
(check-same ~(fn [x] (def y (,chain x)) y) [1] [:a])
(let [inner (eval '(fn inner [x] (+ x 1)))
      outer (eval ~(fn outer [x] (def y (,inner x)) (* y 2)))
      caller (codegen/compile (eval ~(fn [x] (def y (,outer x)) y)))
      out @""]
  (assert (= 6 (caller 2)) "nested")
  (with-dyns [:err out :out out] (root-trace inner) (caller 2) (untrace inner))
  (assert (string/find "inner" out) "traced nested function")
  (def fib (fiber/new (fn [] (caller 2)) :d))
  (debug/fbreak inner 0)
  (resume fib)
  (assert (deep= ["inner" "outer"] (tuple ;(map |($ :name) (take 2 (debug/stack fib))))) "breakpoint in nested function")
  (debug/unfbreak inner 0)
  (assert (= 6 (resume fib)) "continue after nested breakpoint"))

# Functions that are not known when compiling a call are inlined after some time
(def callers
  (let [env (make-env)]
    (def functions
      (map |(eval $ env)
           '[(var changing (fn [x y] (+ x y)))
             (defn loop1 [f n y] (var s 0) (for i 0 n (def r (f i y)) (if (number? r) (+= s r))) [s y])
             (defn loop2 [f n y] (var s 0) (for i 0 n (set s (f (f s i) y))) s)
             (defn loop-captured [f n y] (def g (fn [x] (f x y))) (var s 0) (for i 0 n (def r (g i)) (if (number? r) (+= s r))) s)
             (defn loop-swapped [f n y] (def g (fn [a b] (f b a))) (var s 0) (for i 0 n (def r (g i y)) (if (number? r) (+= s r))) s)
             (defn loop-argument [f n y] (def g (fn [h a] (def r (h a y)) r)) (var s 0) (for i 0 n (def r (g f i)) (if (number? r) (+= s r))) s)
             (defn loop-global [f n y] (set changing f) (var s 0) (for i 0 n (def r (changing i y)) (if (number? r) (+= s r))) s)]))
    (drop 1 functions)))
(defn callees []
  (var total 0)
  (def limit 700)
  (map eval
       [~(fn add [a b] (+ a b))
        ~(fn choose [a b] (if (> a b) a (do (def c (* a 2)) (- c b))))
        ~(fn fails [a b] (def c (+ a 1)) (if (= a 2990) (error [:fails a c])) (- c b))
        ~(fn no-number [a b] (if (= (% a 100) 7) nil b))
        ~(fn too-many [a] a)
        ~(let [limit ,limit] (fn captured [a b] (if (< a limit) a b)))
        ~(let [f (fn inner [a] (* a 3))] (fn calls [a b] (def c (f a)) (- c b)))
        ~(do (var last 0) (fn changes [a b] (def old last) (set last a) (- old b)))
        max "text" {1 2} :key nil]))
(defn run-callees [caller functions]
  (def results @[])
  (each arguments [[3000 1] [2000 1.5] [3000 nil] [3000 "a"]]
    (each f functions
      (array/push results (mask-addresses (string/format "%n" (failure caller f ;arguments))))))
  results)
(each caller callers
  (def interpreted (run-callees caller (callees)))
  (def before (length (codegen/code (codegen/compile caller))))
  (def results (run-callees caller (callees)))
  (assert (deep= interpreted results)
          (string/format "%v: %n" caller (find |(not= ;$) (map tuple interpreted results))))
  (assert (or (find |(not (empty? $)) ((disasm caller) :defs)) (> (length (codegen/code caller)) before)) "inlined functions"))

# Operators and data structures as functions
(def operator-callers
  '[(fn caller [f n b] (var s 0) (for i 0 n (set s (f i b))) s)
    (fn caller [f n b] (def g (fn [x y] (f x y))) (var s nil) (for i 0 n (set s [(g i b) (f b i)])) s)
    (fn caller [f n b] (var s b) (for i 0 n (set s (f s i))) s)])
(def operators [+ - * / div mod % band bor bxor blshift brshift brushift < > <= >= = not= get in compare max min])
(def lookup-callers
  '[(fn caller [f n] (var s 0) (for i 0 n (set s (f (% i 3)))) s)
    (fn caller [f n] (def g (fn [x] (f x))) (var s 0) (for i 0 n (set s [(g 1) (g 0)])) s)
    (fn caller [f n] (def g (fn [k] (k 1))) (var s 0) (for i 0 n (set s (g f))) s)
    (fn caller [f n] (def g (fn [k] (def r (k 1)) [r])) (var s 0) (for i 0 n (set s (g f))) s)])
(defn check-warm [form arguments & warm-ups]
  (def results
    (map (fn [caller]
           (each arguments warm-ups (protect (caller ;arguments)))
           (seq [a :in arguments] (map mask-addresses (map |(string/format "%n" $) (failure caller ;a)))))
         (pair form)))
  (each [want got a] (map tuple ;results arguments)
    (assert (deep= want got) (string/format "%n with %n: %n %n" form a want got))))
(each form operator-callers
  (each f operators
    (check-warm form (seq [other :in [f + :key] b :in [1 0 2.5 math/nan nil "a" (int/u64 3) [1 2]]] [other 3 b]) [f 3000 1])))
(def data [[4 5 6] @[4 5 6] {0 1 1 2 2 3} @{0 1 1 2} (table/setproto @{0 1} @{1 :proto 2 3})])
(each form lookup-callers
  (each f data
    (check-warm form (seq [other :in [;data f [] @[1] @{} "text" @"buffer" :key 'symbol nil 1 (int/s64 1) inc length type]] [other 3]) [f 3000]))
  (check-warm form (seq [other :in data] [other 3]) [inc 3000] [first 3000] [[4 5 6] 3000]))
(let [caller (pair '(fn caller [f n] (var s 0) (for i 0 n (set s (f i 1))) s))
      results (map (fn [caller]
                     (caller + 3000)
                     (seq [limit :range [5 60]]
                       (def fib (fiber/new (fn [] (caller + 3)) :e))
                       (fiber/setmaxstack fib limit)
                       (def result (resume fib))
                       [(fiber/status fib) result (map |($ :pc) (debug/stack fib))])) caller)]
  (assert (deep= ;results) "stack limit with operators"))
(let [caller (pair '(fn caller [f n] (def g (fn [k] (k 0))) (var s 0) (for i 0 n (set s (g f))) s))
      results (map (fn [caller]
                     (caller [1] 3000) (caller [1] 3000)
                     (seq [limit :range [5 60]]
                       (def fib (fiber/new (fn [] (caller [1] 3)) :e))
                       (fiber/setmaxstack fib limit)
                       (def result (resume fib))
                       [(fiber/status fib) result (map |($ :pc) (debug/stack fib))])) caller)]
  (assert (deep= ;results) "stack limit with data"))

# Data structures that are constants are looked up in from the start
(def constant-data
  [[4 5 6] '[4 [5] nil] @[4 5 6] [] @[] {0 1 1 2 2.5 3 :a 4} @{0 1 1 2 "b" 3} {} @{} (table/setproto @{0 1} @{1 :proto 2 3})
   (struct/with-proto {1 :proto} 0 1)])
(def constant-keys [0 1 2 3 -1 2.5 math/nan math/inf nil true :a "b" [1] @[] @{}])
(def constant-callers
  '[(fn caller [k] (data k))
    (fn caller [k] (def v (data k)) [v k])
    (fn caller [k] (var v k) (for i 0 3 (set v (data k))) [v k])
    (fn caller [k] (var s 0) (for i 0 3 (def v (data i)) (if (number? v) (+= s v))) [s (data k)])
    (fn caller [k] (var s 0.5) (for i 0 3 (+= s (or (data i) 1) (data k))) s)
    (fn caller [k] (def g (fn [k] (data k))) (var s nil) (for i 0 3 (set s [(g k) (g 0)])) s)
    (fn caller [k] (def g (fn [k] (def v (data k)) (if v [v] k))) (def h (fn [k] [(g k) k])) (var s nil) (for i 0 3 (set s (h k))) s)
    (fn caller [k] [(data ;[k]) k])
    (fn caller [k] [(data ;[k] 0) k])
    (fn caller [k] (def f (fn [] (data k))) [(f) (f)])])
(each form constant-callers
  (each data constant-data
    (def [bytecode compiled]
      (map (fn [compile?]
             (def f (eval form (table/setproto @{'data @{:value data}} (curenv))))
             (if compile? (codegen/compile f) f))
           [false true]))
    (def frames |(seq [{:pc pc :slots slots} :in (debug/stack $)] [pc slots]))
    (each k constant-keys
      (def [want got]
        (map (fn [f]
               (def fib (fiber/new (fn [] (def r (f k)) r) :e))
               (def value (resume fib))
               (mask-addresses (string/format "%n" [(fiber/status fib) value (frames fib)])))
             [bytecode compiled]))
      (assert (= want got) (string/format "%n for %n with %n: %n %n" form data k want got)))))
(let [table @{:a 1}
      f (codegen/compile (eval '(fn [k] (var s nil) (for i 0 3 (set s [(data k) s])) s) (table/setproto @{'data @{:value table}} (curenv))))]
  (f :a)
  (put table :a 2)
  (assert (deep= [2 [2 [2 nil]]] (f :a)) "constant table that changes"))
(def constant-calls
  '[@[(push 0) (ldc 1 0) (call 2 1) (ret 2)]
    @[(push 0) (ldc 1 0) (call 1 1) (ret 1)]
    @[(push 0) (ldc 1 0) (call 0 1) (ret 0)]
    @[(push 0) (ldc 0 0) (call 1 0) (ret 1)]       # The callee overwrites the key
    @[(push 0) (ldc 1 0) (tcall 1)]
    @[(push 0) (noop) (push 0) (ldc 1 0) (call 2 1) (ret 2)] # Two arguments
    @[(push 0) (push 0) (ldc 1 0) (call 2 1) (ret 2)]
    @[(ldc 1 0) (jmpno 0 2) (push 0) (ldc 1 0) (call 2 1) (ret 2)] # Jumps into the call
    @[(ldc 1 0) (push 0) (jmpno 0 2) (ldc 1 0) (call 2 1) (ret 2)]
    @[(push 0) (jmpno 0 2) (ldc 1 1) (call 2 1) (ret 2)]
    @[(ldc 1 2) (push 0) (ldc 1 0) (call 1 1) (ret 1)]]) # Something else to look up in is still there
(each bytecode constant-calls
  (each data constant-data
    (def make (fn [] (asm {:arity 1 :slotcount 3 :constants [data 'symbol @{0 :other}] :bytecode bytecode})))
    (defn run [f k limit]
      (def caller (fiber/new (fn [] (def r (f k)) [r]) :e))
      (if limit (fiber/setmaxstack caller limit))
      (def value (resume caller))
      (mask-addresses (string/format "%n %n %n" (fiber/status caller) value (map |[($ :pc) ($ :slots)] (debug/stack caller)))))
    (def f (make))
    (def g (codegen/compile (make)))
    (each k constant-keys
      (assert (= (run f k nil) (run g k nil)) (string/format "%n of %n with %n" bytecode data k)))
    (loop [limit :range [5 25]]
      (assert (= (run f 0 limit) (run g 0 limit)) (string/format "%n with a stack limit of %d" bytecode limit)))))
# Callees that have only been data so far
(each form '[(fn caller [f k n] (var s nil) (for i 0 n (set s [(f k) s 1]) (set s (s 0))) s)
             (fn caller [f k n] (var a 0.5) (for i 0 n (def x (f k)) (if (number? x) (+= a x))) a)
             (fn caller [f k n] (var s nil) (for i 0 n (set s (f (f k)))) s)]
  (each before constant-data
    (check-warm form
                (seq [f :in [;constant-data inc type string "text" @"buffer" :length 'symbol nil 1 (fn [] 1) (fn [x] [x])] k :in [0 1 3 :a]] [f k 3])
                [before 0 2000] [before 1 2000]))
  (check-warm form (seq [f :in [[1 0 1] inc "text"]] [f 1 3000]) [[1 0 1] 1 3000]))

# C functions that are called by inlined functions
(defn describe-frames [stack] (map |(put $ :locals nil) stack)) # Which have generated names
(defn describe-stack [f] (mask-addresses (string/format "%n" (describe-frames (debug/stack f)))))
(def native-functions
  '[(fn callee [x] (math/floor (/ x 2)))
    (fn callee [x] (def y (math/floor (/ x 2))) (+ y x))
    (fn callee [x] (string x ":" 1 "a" [x] nil))
    (fn callee [x] (def a (array x x)) (def b (array/push a [x 1])) [b a])
    (fn callee [x] (if (= x 3) (type x) (do (var y 1) (set y (tuple x y)) y)))
    (fn callee [x] (def y [x]) (if (= 0 (% x 100)) (gccollect)) [y x])
    (fn callee [x] (def y (length (debug/stack (fiber/current)))) (if (< x 5) [y (length (string/format "%n" (debug/stack (fiber/current))))] y))
    (fn callee [x] (def y (string/replace-all "a" (fn [a] (if (= 0 (% x 100)) (gccollect)) (string a x)) "abca")) [y x])
    (fn callee [x] (os/getenv "JANET_NO_SUCH_VARIABLE"))
    # More slots than its callers have, so that these overlap when a tail call moves them
    (fn callee [x] (def [a b c d] [(+ x 1) (+ x 2) (+ x 3) (+ x 4)]) (def e (+ x 5)) (def y (string x a)) [a b c d e y])
    (fn callee [x] (def a (+ x 1)) (def b (+ x 2)) (def c (+ x 3)) (def d (+ x 4)) (def e (+ x 5)) (def f (+ x 6)) (def g (+ x 7)) (def h (+ x 8)) (def y (string x a)) (+ a (* 2 b) (* 3 c) (* 5 d) (* 7 e) (* 11 f) (* 13 g) (* 17 h)))
    (fn callee [x] (string/repeat "a" x))])
(def native-callers
  '[(fn caller [f n] (def out @[]) (for i 0 n (array/push out (f i))) out)
    (fn caller [f n] (def g (fn [y] (def z (f y)) [z y])) (def out @[]) (for i 0 n (array/push out (g i))) out)
    (fn caller [f n] (def g (fn [y] (f y))) (def h (fn [y] (def t [y]) (g y))) (def out @[]) (for i 0 n (array/push out (h i) (g i))) out)
    (fn caller [f n] (var a 0.5) (def out @[]) (for i 0 n (set a (* a 1.5)) (array/push out (f i) a)) out)])
(each callee native-functions
  (each caller native-callers
    (check-warm caller (seq [n :in [0 1 5]] [(eval callee) n]) [(eval callee) 60])
    (def f (eval callee))
    (check-warm caller (seq [n :in [0 1 5]] [f n]) [f 900])))

# Such as those that suspend the fiber, or change functions that are inlined
(defn native-effects [caller-form make]
  (map (fn [is-compiled]
         (def env (make-env))
         (def f (make env))
         (def caller (eval caller-form env))
         (when is-compiled
           (codegen/compile caller)
           (repeat 3 (caller f 2000 nil)))
         [caller f env])
       [false true]))
(def effect-callers
  '[(fn caller [f n g] (var s nil) (for i 0 n (set s [(f i g) i])) s)
    (fn caller [f n g] (def h (fn [i g] (def r (f i g)) [r i])) (var s nil) (for i 0 n (set s (h i g))) s)
    (fn caller [f n g] (def h (fn [i g] (f i g))) (def k (fn [i g] (def r (h i g)) (def q (h r nil)) [r q])) (var s nil) (for i 0 n (set s (k i g))) s)])
(each caller-form effect-callers
  (each f-form '[(fn callee [i g] (if g (ev/sleep 0)) [i])
                 (fn callee [i g] (if g (ev/sleep 0) [i i]))
                 (fn callee [i g] (def r (if g (ev/take g) 5)) [i r])]
    (def results
      (map (fn [[caller f]]
             (def channel (ev/chan 10))
             (for i 0 6 (ev/give channel i))
             (def fib (ev/go (fiber/new (fn [] (def r (caller f 4 channel)) r) :tp) nil (def done (ev/chan 1))))
             (ev/take done)
             [(fiber/status fib) (fiber/last-value fib) (ev/count channel)])
           (native-effects caller-form (fn [env] (eval f-form env)))))
    (assert (deep= ;results) (string/format "suspends: %n" results)))
  # All frames are there
  (def results
    (map (fn [[caller f]]
           (def fib (fiber/new (fn [] (def r (caller f 1 describe-frames)) r)))
           (mask-addresses (string/format "%n" (resume fib))))
         (native-effects caller-form
                         (fn [env] (eval '(fn callee [i g] (if g (g (debug/stack (fiber/current))) (do (def x [i]) (def y (type x)) [x y]))) env)))))
  (assert (= ;results) (string/format "frames: %n" results))
  # Breakpoints, and going on from there
  (def results
    (map (fn [[caller f]]
           (def fib (fiber/new (fn [] (def r (caller f 4 f)) r) :ed))
           (def log @[])
           (repeat 4
             (def value (resume fib))
             (array/push log (fiber/status fib) value (describe-stack fib))
             (if (= :dead (fiber/status fib)) (break)))
           (debug/unfbreak f)
           (map |(if (string? $) (mask-addresses $) $) log))
         (native-effects caller-form
                         (fn [env] (eval '(fn callee [i g] (if g (if (= i 2) (debug/fbreak g 0))) (def x [i]) (def y (type x)) [x y]) env)))))
  (assert (deep= ;results) (string/format "breakpoints: %n" results))
  # In the function that has the copy
  (def length-of-caller (length ((disasm (eval caller-form)) :bytecode)))
  (for pc 0 length-of-caller
    (def results
      (map (fn [[caller f]]
             (def fib (fiber/new (fn [] (def r (caller f 4 caller)) r) :ed))
             (def log @[])
             (repeat 6
               (resume fib)
               (array/push log (fiber/status fib) (describe-stack fib))
               (if (= :dead (fiber/status fib)) (break)))
             (debug/unfbreak caller pc)
             log)
           (native-effects caller-form
                           (fn [env] (eval ~(fn callee [i g] (if g (if (= i 1) (debug/fbreak g ,pc))) (def x [i]) x) env)))))
    (assert (deep= ;results) (string/format "breakpoint at %d: %n" pc results)))
  # The stack moves
  (def results
    (map (fn [[caller f]]
           (seq [depth :in [0 10 100 1000]]
             (defn deep [n] (if (= n 0) 0 (+ 1 (deep (- n 1)))))
             (resume (fiber/new (fn [] (def r (caller f 3 (fn [_] (string (deep depth))))) r)))))
         (native-effects caller-form
                         (fn [env] (eval '(fn callee [i g] (def a [i 1]) (def r (if g (string/replace "x" g "axb") "")) [i a r]) env)))))
  (assert (deep= ;results) (string/format "stack moves: %n" results))
  (def results
    (map (fn [[caller f]]
           (def out @"")
           (def value (with-dyns [*err* out *out* out] (def r (caller f 4 f)) r))
           (untrace f)
           [value (mask-addresses (string out))])
         (native-effects caller-form
                         (fn [env] (eval '(fn callee [i g] (if g (if (= i 2) (setdyn :x 1))) (def x [i]) (def y (type x)) [x y]) env)))))
  (assert (deep= ;results) (string/format "dynamic bindings: %n" results))
  (def results
    (map (fn [[caller f]]
           (seq [limit :range [10 70]]
             (def fib (fiber/new (fn [] (def r (caller f 5 limit)) r) :e))
             (def value (resume fib))
             [(fiber/status fib) value (map |[($ :name) ($ :pc)] (debug/stack fib))]))
         (native-effects caller-form
                         (fn [env] (eval '(fn callee [i g] (if g (if (= i 2) (fiber/setmaxstack (fiber/current) g))) (def x [i]) [x]) env)))))
  (assert (deep= ;results) (string/format "limits: %n" results)))

# C functions that become instructions have to give the same bits
(defn double-bits [x] (if (number? x) (string (buffer/push-float64 @"" :le x)) x))
(def math-numbers
  (let [numbers @[0 (/ -1 math/inf) 0.49999999999999994 0.5 0.5000000000000001 1 1.5 2.5 3.5 0.1 0.9 1e-320 5e-324
                  2147483647.5 2147483648.5 4294967295.5 math/inf math/nan
                  2251799813685247.5 2251799813685248.5 4503599627370495.5 4503599627370496 4503599627370497
                  9007199254740991 9007199254740992 9007199254740994 9223372036854775807 1e300]
        rng (math/rng 17)]
    (repeat 200
      (def bits (buffer/slice (math/rng-buffer rng 8)))
      (array/push numbers ((unmarshal (buffer "\xd1\x01\xc8" bits)) 0)))
    (repeat 200 (array/push numbers (/ (math/rng-int rng 100000) 8)))
    (repeat 100 (array/push numbers (+ 0.5 (math/rng-int rng))))
    (array/concat numbers (map |(* -1 $) numbers))))
(defn math-forms [name]
  [~(fn caller [xs] (def out @[]) (for i 0 (length xs) (array/push out (,name (in xs i)))) out)
   ~(fn caller [xs] (def f (fn [x] (,name x))) (def out @[]) (for i 0 (length xs) (array/push out (f (in xs i)))) out)
   ~(fn caller [xs] (def f (fn [x] (def y (,name x)) [y x])) (def out @[]) (each x xs (array/push out ;(f x))) out)
   ~(fn caller [xs] (def f (fn [x] (,name (+ x 0.25)))) (def g (fn [x] (+ (f x) (,name (f x)))))
      (def out @[]) (for i 0 (length xs) (array/push out (g (in xs i)))) out)
   # Numbers stay in registers
   ~(fn caller [xs] (def out @[]) (var s 0.75) (var t 0)
      (for i 0 100 (set s (* -1.5 s)) (set t (,name s)) (set s (+ s (,name (* i 0.5)) (- t (,name t)))) (if (> (* s s) 1e200) (set s 0.1)))
      (array/push out s t) out)
   ~(fn caller [xs] (var s (in xs 0)) (for i 0 10 (set s (,name s))) @[s])])
(each name '[math/abs math/sqrt math/floor math/ceil math/trunc math/round]
  (each form (math-forms name)
    (def f (eval form))
    (def g (codegen/compile (eval form)))
    (repeat 3 (g math-numbers))
    (assert (deep= (map double-bits (f math-numbers)) (map double-bits (g math-numbers))) (string/format "%n" form))
    (check-warm form
                (seq [x :in [nil "a" :a [1] @[] (int/s64 3) math/nan 7 -7.5]] [[1 2.5 x 3]])
                [math-numbers]))
  # Other numbers of arguments, or arguments that the call replaces
  (check-warm ~(fn caller [x y] (var s 0) (for i 0 5 (set s (,name))) s) [[1 2]] [1 2])
  (check-warm ~(fn caller [x y] (var s 0) (for i 0 5 (set s (,name x y))) s) [[1 2]] [1 2])
  (check-warm ~(fn caller [x y] (var s x) (for i 0 5 (if (> i 2) (set s y)) (def z (,name s)) (set s [z])
                                                (set s (,name (in s 0)))) s) [[1.5 2.5] [1 nil] [nil 1]] [1 2]))
# The stack limit applies to them like to any other call
(each caller-form '[(fn caller [x] (var s 0) (for i 0 3 (set s (math/floor x))) s)
                    (fn caller [x] (def f (fn [y] (math/floor (+ y 1)))) (var s 0) (for i 0 3 (set s (f x))) s)
                    (fn caller [x] (def f (fn [y] (def z (math/round y)) [y z])) (var s 0) (for i 0 3 (set s (f x))) s)]
  (def f (eval caller-form))
  (def g (codegen/compile (eval caller-form)))
  (repeat 1000 (g 1.5))
  (loop [limit :range [5 60]]
    (defn run [f]
      (def fib (fiber/new f :e))
      (fiber/setmaxstack fib limit)
      (def value (resume fib 2.5))
      (mask-addresses (string/format "%n %n" value (map |[($ :pc) ($ :slots)] (debug/stack fib)))))
    (assert (= (run f) (run g)) (string/format "%n with a stack limit of %d" caller-form limit))))
(def math-floor-calls
  '[@[(push 0) (ldc 0 0) (call 0 0) (ret 0)]       # The function overwrites its argument
    @[(push 0) (ldc 0 0) (call 1 0) (ret 1)]
    @[(push 0) (ldc 1 0) (call 0 1) (ret 0)]
    @[(push 0) (ldc 1 0) (call 1 1) (ret 1)]
    @[(push 0) (ldc 1 0) (call 2 1) (ret 1)]       # The function stays in its slot
    @[(jmpni 0 2) (retn) (push 0) (ldc 1 0) (call 2 1) (ret 2)]
    @[(ldc 1 0) (push 0) (jmpno 0 2) (ldc 1 0) (call 2 1) (ret 2)] # Jumps to the call
    @[(jmpno 0 2) (push 0) (ldc 1 0) (call 2 1) (ret 2)] # Jumps over the argument
    @[(push 0) (noop) (push 0) (ldc 1 0) (call 2 1) (ret 2)] # Two arguments
    @[(push 0) (ldc 1 0) (tcall 1)]])
(each bytecode math-floor-calls
  (def make (fn [] (asm {:arity 1 :slotcount 3 :constants [math/floor] :bytecode bytecode})))
  (def caller '(fn caller [f xs] (def out @[]) (for i 0 (length xs) (array/push out (f (in xs i)))) out))
  (defn run [f x]
    (def fib (fiber/new (fn [] (def r (f x)) r) :e))
    (def value (resume fib))
    [(fiber/status fib) (mask-addresses (string/format "%n" value)) (map |[($ :pc) (map type (in $ :slots []))] (debug/stack fib))])
  (each x [1.5 nil "a"]
    (def g (codegen/compile (make)))
    (assert (deep= (run (make) x) (run g x)) (string/format "%n with %n" bytecode x)))
  (each xs [[1.5 -2.5] [1 nil]]
    (def call (codegen/compile (eval caller)))
    (def g (make))
    (protect (call g (range 2000)))
    (defn wrap [call f] (fn [xs] (def r (call f xs)) r))
    (assert (deep= (run (wrap (eval caller) (make)) xs) (run (wrap call g) xs)) (string/format "inlined %n with %n" bytecode xs))))

# Fibers with each status, and what else is not a fiber
(defn make-fibers []
  (def fibers
    [(fiber/new (fn [] 1))
     ;(map (fn [f] (def fib (fiber/new f :a)) (resume fib) fib)
            [(fn [] 1) (fn [] [1 2]) (fn []) (fn [] (error "a")) (fn [] (yield 5)) (fn [] (yield nil)) (fn [] (debug [3]))
             ;(seq [i :range [0 10]] (fn [] (signal i i)))])])
  [;fibers nil 0 :pending "text" [1] @{} math/nan print])
(def status-callers
  '[(fn caller [xs] (def out @[]) (for i 0 (length xs) (array/push out (fiber/status (in xs i)))) out)
    (fn caller [xs] (def f (fn [x] (fiber/status x))) (def out @[]) (each x xs (array/push out (f x))) out)
    (fn caller [xs] (def f (fn [x] (def s (fiber/status x)) [s x])) (def out @[]) (each x xs (array/push out (in (f x) 0))) out)
    (fn caller [xs] (def out @[]) (each x xs (array/push out (= (fiber/status x) :error) (if (not= :pending (fiber/status x)) 1 2))) out)
    (fn caller [xs] (map fiber/status xs))
    (fn caller [xs] (seq [x :in xs k :in [0 -0 1 nil :a "a"]] (get x k)))
    (fn caller [xs] (seq [x :in xs] [(get x 0) (in x 0)]))
    (fn caller [xs] (seq [x :in xs] (def [a] x) a))
    (fn caller [xs] (seq [x :in xs k :in [-0]] (in x k)))
    (fn caller [xs] (seq [x :in xs k :in [1]] (in x k)))
    (fn caller [xs] (seq [x :in xs k :in [nil]] (in x k)))])
(def fibers (make-fibers))
(assert (deep= @[:new :dead :dead :dead :error :pending :pending :debug :user0 :user1 :user2 :user3 :user4 :user5 :user6 :user7
                 :interrupted :suspended]
               (map fiber/status (filter fiber? fibers))) "names of statuses")
(assert (= :alive ((in (pair '(fn caller [] (fiber/status (fiber/current)))) 1))) "status of the current fiber")
# Calling these looks them up in the argument
(each form '[(fn caller [d k] (def x (d k)) x) (fn caller [d k] (d k))]
  (check-warm form (seq [d :in ['abc (first fibers) true 1 nil] k :in [0 @{'abc 7 true 8} [4 5] :k nil]] [d k]) ['abc 0] [{0 1} 0]))
(each form status-callers
  (check-warm form [[fibers] ;(seq [x :in fibers] [[x x]])] [(slice fibers 0 5)] [(slice fibers 0 5)]))

# Stacks of dead fibers are used again, also if they have grown or their fiber has no end
(let [[bytecode compiled]
      (pair '(fn caller [n]
                 (var total 0)
                 (defn deep [k] (if (= k 0) (do (yield 1) 1) (+ 1 (deep (- k 1)))))
                 (for i 0 n
                   (var captured i)
                   (def add (try (do (if (odd? i) (error (fn [x] (+= captured x)))) (fn [x] (-= captured x))) ([err] err)))
                   (add 5)
                   (+= total captured)
                   (def f (coro (yield i) (deep (% i 40)) (yield [i i])))
                   (+= total (resume f))
                   (if (= 0 (% i 3)) (each x f (+= total (length [x]))))
                   (if (= 0 (% i 100)) (gccollect)))
                 total))
      before (gcinterval)]
  (each interval [10000 1000000]
    (gcsetinterval interval)
    (assert (= (bytecode 1000) (compiled 1000)) "stacks of fibers"))
  (gcsetinterval before))
# Fibers that run stay alive, whoever has started them
(each f (pair '(fn caller [n]
                 (def out @[])
                 (defn inner [k] (gccollect) (def s (string "inner" k)) (gccollect) (yield s) (gccollect) s)
                 (for i 0 n
                   (each x (coro (each y (coro (inner i)) (yield [y (try (do (gccollect) (error [y])) ([e] (gccollect) e))])))
                     (array/push out x))
                   (array/push out (sort-by (fn [x] (try (do (gccollect) (error (- x))) ([e] e))) @[1 2 3]))
                   (array/push out (string/replace-all "a" (fn [x] (resume (coro (gccollect) (inner i) x))) "aa")))
                 out))
  (assert (deep= @[["inner0" ["inner0"]] @[3 2 1] "inner0inner0" ["inner1" ["inner1"]] @[3 2 1] "inner1inner1"] (f 2))
          "garbage collection in fibers"))

# Signals go to the closest fiber that handles them, and leave the others suspended
(defn signal-name [s] (if (= s 0) :dead (keyword (get ["error" "debug" "pending"] (- s 1) (if (< s 12) (string "user" (- s 4)) (if (= s 12) "interrupted" "suspended"))))))
(def user-signals [0 1 2 3 4 5 6 7 8 9])
(each [bytecode compiled]
  [(pair '(fn caller [masks sig]
            (def fibers @[])
            (defn layer [i]
              (if (= i (length masks))
                (case sig
                  :error (do (error :value) 1)
                  :yield (do (yield :value) 1)
                  :native (do (array/pop 7) 1)
                  :callback (do (string/replace "a" (fn [x] (error :value)) "a") 1)
                  :return :value
                  (do (signal sig :value) 1))
                (let [f (fiber/new (fn [] (def r (layer (+ i 1))) [i r]) (in masks i))]
                  (array/push fibers f)
                  (resume f))))
            (def outer (fiber/new (fn [] (layer 0)) :a))
            (def result (resume outer))
            [(fiber/status outer) result (map fiber/status fibers) (map fiber/last-value fibers)
             (if (fiber/can-resume? outer) (resume outer :again)) (map fiber/status fibers)]))]
  (each masks [[:t] [:e] [:y :e] [:e :y] [:y :y] [:t :i :e] [:e :t :y] [:u :y :yi] [:yi :y :y] [:0 :3 :9] [:9 :e :0] [:a :d :r] [:d :a :p] [:w :r :y]]
    (each sig [:error :yield :native :callback :return ;user-signals]
      (def expect (bytecode masks sig))
      # What handles it follows from the masks
      (def number (cond (number? sig) (+ sig 4) (= sig :yield) 3 (= sig :return) 0 1))
      (def sets {:t [1 4 5 6 7 8] :e [1] :y [3] :i [] :yi [3] :u (range 4 14) :0 [4] :3 [7] :9 [13] :d [2] :r [12] :w [13] :p [] :a (range 0 14)})
      (each result [expect (compiled masks sig) (compiled masks sig)]
        (assert (deep= expect result) (string/format "signal %q with %q: %q and %q" sig masks expect result))
        (def statuses (in result 2))
        (if (= number 0)
          (assert (all |(= $ :dead) statuses) "all return")
          (do
            (def handler (find-index |(index-of number (sets (in masks $))) (reverse (range (length masks)))))
            (def suspended (if handler (+ handler 1) (length masks)))
            (assert (all |(= $ (signal-name number)) (slice statuses (- (length masks) suspended))) (string/format "status of suspended fibers %q %q %q" masks sig statuses))
            (assert (all |(= $ :dead) (slice statuses 0 (- (length masks) suspended))) (string/format "status of finished fibers %q %q %q" masks sig statuses))))))))

# What new and suspended fibers receive, and what loops over them see
(def switch-callers
  '[(fn caller [x] (def f (fiber/new (fn [a] [a (yield [a 1]) (yield 2) (yield)]))) [(resume f x) (resume f 5) (resume f) (resume f x) (fiber/status f)])
    (fn caller [x] (def f (fiber/new (fn [& a] [a (yield a)]))) [(resume f x) (resume f x)])
    (fn caller [x] (def f (fiber/new (fn [&opt a] [a]))) (resume f x))
    (fn caller [x] (def f (fiber/new (fn [] [x]))) [(resume f 4) (fiber/last-value f)])
    (fn caller [x] (seq [y :in (coro (yield x) (yield nil) (yield false) 7)] y))
    (fn caller [x] (seq [s :range [0 10]] (def f (fiber/new (fn [] (yield x) (signal s 5) (yield 6)) :a)) (var i 0) (seq [y :in f :until (< 5 (++ i))] [y (fiber/status f)])))
    (fn caller [x] (seq [y :in (coro (each z (coro (yield 1) (each w (coro (yield x) 3) (yield [w]))) (yield {:z z})))] y))
    (fn caller [x] (def f (coro (yield 1) (yield 2) (yield 3) (yield 4))) (def out @[]) (each y f (array/push out y) (if (= y 2) (break))) (each y f (array/push out y)) [out (next f) (next f nil) (in f 0)])
    (fn caller [x] (def out @[]) (for i 0 6 (def f (coro (yield i) (error x))) (array/push out (resume f) (try (resume f) ([e] [e])) (fiber/status f))) out)
    (fn caller [x] (var s 0) (for i 0 20 (def f (coro (for k 0 i (yield (* 1.5 k))))) (each y f (+= s y))) s)
    (fn caller [x] (def f (fiber/new (fn [] (def g (fiber/new (fn [] (+ 1 (signal 3 x))) :e)) (resume g)) :3)) [(resume f) (resume f 6) (fiber/status f)])
    (fn caller [x] (def f (coro (yield 1))) [(resume f) (try (cancel f x) ([e] [e])) (fiber/status f)])
    (fn caller [x] (def me (fiber/current)) (def f (coro (resume me))) (try (resume f) ([e] [e (fiber/status f)])))
    (fn caller [x] (def f (fiber/new (fn [] (signal 2 x)) :2)) (resume f) (resume (fiber/new (fn [] (propagate [x] f)) :a)))
    (fn caller [x] (try (string/replace-all "a" (fn [c] (yield x)) "xaya") ([e] (string/slice e -16))))
    (fn caller [x] (string/replace-all "a" (fn [c] (string (length (seq [y :in (coro (yield 1) (yield 2))] y)) (try (error c) ([e] e)))) "xaya"))
    (fn caller [x] (try (resume x) ([e] (type e))))
    (fn caller [x] (def f (coro 1)) (resume f) (try (resume f) ([e] e)))])
(each form switch-callers
  (check-warm form [[1] [nil] ["text"] [[1 2]]] [1] [nil]))
(let [[bytecode compiled] (pair (in switch-callers 0))]
  (each f [bytecode compiled]
    (assert (= [[7 1] 2 nil [7 5 nil 7] :dead] (f 7)) "values of a fiber")))
(let [[bytecode compiled] (pair (in switch-callers 5))]
  (each f [bytecode compiled]
    (assert (deep= @[;(seq [i :range [0 5]] @[[:x :pending]])
                     ;(seq [i :range [5 10]] @[[:x :pending] [5 (signal-name (+ i 4))] [6 :pending]])]
                   (f :x)) "user signals in a loop")))

# Signals from an instruction instead of a C function, with any number
(for number 0 20
  (def raise (asm ~{:arity 1 :slotcount 2 :bytecode @[(sig 1 0 ,number) (ret 1)]}))
  (def actual (min number 13))
  (each f (pair '(fn caller [raise]
                   (def f (fiber/new (fn [] [:end (raise :value)]) :a))
                   (def result [(resume f) (fiber/status f) (if (fiber/can-resume? f) (resume f 5))])
                   (def g (fiber/new (fn [] (raise :value)) :a))
                   (var i 0)
                   [result (seq [x :in g :until (< 3 (++ i))] [x (fiber/status g)])]))
    (each target [raise (codegen/compile (asm (disasm raise)))]
      (def goes-on (or (= actual 2) (= actual 3) (> actual 8)))
      (assert (deep= [[:value (signal-name actual) (if goes-on [:end 5])]
                      (if goes-on @[[:value (signal-name actual)]] @[])]
                     (f target))
              (string/format "signal instruction with %d" number)))))

# What janet_continue does for fibers that are not simply new or waiting for a value, and going
# on with the same loop afterwards
(each f (pair '(fn caller [x]
                 (def f (fiber/new (fn [] (def g (fiber/new (fn [] (+ 1 (yield 2))) :e)) [:got (resume g)]) :y))
                 (def nested [(resume f) (resume f 6) (fiber/status f)])
                 (def g (coro (yield 1) (try (yield 2) ([e] (yield [:caught e]))) (yield 3) 4))
                 (def canceled [(resume g) (resume g) (cancel g x) (resume g) (resume g) (fiber/status g)])
                 (def callback (string/replace-all "a" (fn [c] (try (array/pop x) ([e] (string "<" (type e) ">")))) "a-a"))
                 (def h (coro (yield 1) (def r (signal :yield 2)) (yield [r]) 3))
                 (def native [(resume h) (resume h) (resume h 8) (resume h) (fiber/status h)])
                 (def i (coro (def before (fiber/last-value (fiber/current))) (yield 7) [before (fiber/last-value (fiber/current))]))
                 (resume i)
                 (def last-values (resume i 6))
                 (def failing (coro (yield 1) (error x)))
                 (def values (try (seq [v :in failing] v) ([e] [:failed e])))
                 (def masked (fiber/new (fn [] (yield 1) (error x)) :ye))
                 [nested canceled callback native last-values values (seq [v :in masked] v) (fiber/status masked)]))
  (repeat 3
    (assert (deep= [[2 [:got 7] :dead] [1 2 [:caught 9] 3 4 :dead] "<string>-<string>" [1 2 [8] 3 :dead] [nil nil]
                    [:failed 9] @[1] :error]
                   (f 9)) "fibers in any state")))

# A callback of a C function after a fiber that has run in a loop of its own. Going on with
# the wrong fiber would end this form without running the rest of it.
(var finished 0)
(each f (pair '(fn caller [x]
                 (def f (coro (yield 1) (try (yield 2) ([_] (yield 3)))))
                 (def values [(resume f) (resume f) (cancel f x)])
                 [values (string/replace "a" (fn [_] (try (array/pop x) ([_] "b"))) "a")]))
  (assert (= [[1 2 3] "b"] (f 9)) "callback after cancel")
  (++ finished))
(assert (= 2 finished) "callback after cancel does not return")

# Errors of C functions while others are running leave nothing behind
(each f (pair '(fn caller [n]
                 (var caught 0)
                 (for i 0 n
                   (try (string/replace "a" (fn [x] (array/pop i)) "a") ([_] (++ caught))))
                 (def nested (coro (yield caught)))
                 (resume nested)))
  (assert (= 5000 (f 5000)) "many errors in callbacks"))

# Many fibers inside of each other. The deepest one fails, which goes through all others.
(each f (pair '(fn caller [n] (defn nest [k] (if (= k 0) :end (resume (fiber/new (fn [] (nest (- k 1))) :y)))) (nest n)))
  (repeat 3
    (assert (= :end (f 200)) "nested fibers")
    (def [ok err] (protect (f 5000)))
    (assert (and (not ok) (= err "C stack recursed too deeply")) "too many nested fibers")))

# An error in the callback of a C function does not keep it from collecting garbage later
(each f (pair '(fn caller [weak]
                 (def f (fiber/new (fn [] (string/replace "a" (fn [x] (gccollect) (array/pop x)) "a")) :e))
                 (def g (fiber/new (fn [] (resume f)) :e))
                 (def r (resume g))
                 ((fn [] (for i 0 100 (put weak i @[i])) nil))
                 (gccollect)
                 r))
  (def weak (table/weak-values 1))
  (assert (string? (f weak)) "error in a callback")
  (assert (> 5 (length weak)) "garbage collection after an error in a callback"))

# Breakpoints and single steps in a fiber that was running directly
(let [[bytecode compiled] (pair '(fn caller [g] (def f (fiber/new (fn [] (yield 1) (yield (g)) 3) :yd)) [(resume f) (resume f) (fiber/status f) f]))
      [target compiled-target] (pair '(fn stopped [] (def x 5) (+ x 1)))]
  (each f [bytecode compiled]
    (each g [target compiled-target]
      (debug/fbreak g 0)
      (def [a b status fib] (f g))
      (assert (deep= [1 nil :debug] [a b status]) "breakpoint in a fiber")
      (debug/unfbreak g 0)
      (assert (= 6 (resume fib)) "after a breakpoint in a fiber")
      (while (fiber/can-resume? fib) (debug/step fib))
      (assert (= 3 (fiber/last-value fib)) "steps in a fiber")
      (assert (deep= [1 6 :pending] (slice (f g) 0 3)) "without the breakpoint"))))

# New fibers are the same as from C code. Marshaling them includes their flags and whole stack,
# which starts as one of a dead fiber.
(defn dirty-stacks []
  (def fill (fn [] (let [a 1 b 2 c 3 d 4 e 5 f 6 g 7 h 8 i 9 j 10] (yield [a b c d e f g h i j]))))
  (def full (asm ~{:bytecode @[,;(seq [i :range [0 56]] ~(ldi ,i ,i)) (sig 0 0 3) (ret 0)]}))
  (repeat 20 (resume (fiber/new fill)) (resume (fiber/new full)))
  (gccollect))
(defn describe-new [f args]
  (match (protect (f args))
    [true fib] (let [run (fiber/new (fn [] (resume fib 5)) :a)]
                 [(string (marshal fib)) (fiber/status fib) (fiber/maxstack fib) (fiber/last-value fib)
                  (fiber/can-resume? fib) (resume run) (fiber/status run) (fiber/status fib)])
    failed failed))
(def makers
  (pair '(fn caller [args]
           (case (length args)
             0 (fiber/new)
             1 (do (def r (fiber/new (args 0))) r)
             2 (do (def r (fiber/new (args 0) (args 1))) r)
             3 (fiber/new (args 0) (args 1) (args 2))
             (fiber/new (args 0) (args 1) (args 2) (args 3))))))
(def tail-makers (pair '(fn caller [args] (if (= 1 (length args)) (fiber/new (args 0)) (fiber/new (args 0) (args 1))))))
(defn sized [n] (asm ~{:bytecode @[(ldi ,(- n 1) ,n) (ret ,(- n 1))]}))
(assert (= 57 ((disasm (sized 57)) :slotcount)) "slot count")
(def bodies [(fn [] 1) (fn [x] x) (fn [&opt x] x) (fn [x &opt y] [x y]) (fn [& x] x) (fn [x & y] [x y])
             (fn [&keys x] x) (fn [&named a] a) (fn [x y] x) (fn [] (error 1)) (fn [] (yield 1))])
(def masks [: :a :t :d :e :u :y :w :r :i :p :ie :ti :yi :i0 :ip :pi :ey0123456789 "ye" @"ye" 'ye "" :x :y! :yx "\0" "\xFF"
            nil 1 [] ;(seq [i :range [0 10]] (keyword i)) :aaaaaaaaaaaaaaaaaaaa])
(def argument-lists
  [[] [nil] [1] [:key] [print] [@[]]
   ;(map tuple bodies)
   ;(seq [m :in masks] [(bodies 0) m])
   ;(seq [b :in bodies m :in [:yi :e :p]] [b m])
   ;(seq [n :range [1 70]] [(sized n)])
   ;(seq [n :in [1 2 55 56 57 120]] [(sized n) :ie])
   ;(seq [e :in [nil @{:c 3} {} 1]] [(bodies 0) :y e])
   ;(seq [e :in [nil @{:c 3} {} 1] m :in [:i :p :e nil]] [(bodies 0) m e])
   [(bodies 0) :y @{} 1]])
# A small environment, which gets marshaled as well
(defn with-small-env [f] (resume (fiber/new f :y @{:small true})))
(with-small-env
  (fn []
    (each fs [makers tail-makers]
      (each args (if (= fs makers) argument-lists (filter |(<= 1 (length $) 2) argument-lists))
        (dirty-stacks)
        (def expected (describe-new (fs 0) args))
        (dirty-stacks)
        (repeat 2 # with a stack of a dead fiber, and maybe without
          (assert (deep= expected (describe-new (fs 1) args)) (string/format "new fiber %n" args)))))))

# The environment is shared, even if there was none before
(each f (pair '(fn caller [body]
                 (def a (fiber/new body :i))
                 (def b (fiber/new body :yi))
                 (def c (fiber/new body :p))
                 [(fiber/getenv (fiber/current)) (fiber/getenv a) (fiber/getenv b) (fiber/getenv c)]))
  (each env [nil @{:x 1}]
    (dirty-stacks)
    (def [current a b c] (resume (fiber/new (fn [] (f (fn [] 1))) :y env)))
    (assert (table? current) "environment")
    (when env (assert (= env current) "same environment"))
    (assert (and (= current a) (= current b) (not= current c) (= current (table/getproto c))) "environments of new fibers")))

# Every fiber has a stack of its own, and garbage collection finds everything on it
(each f (pair '(fn caller [n]
                 (def fibers (seq [i :range [0 n]] (coro (def a @[i]) (yield a) (def b @[a i]) (yield b) [a b])))
                 (def first-values (map resume fibers))
                 (gccollect)
                 (def more (seq [i :range [0 n]] (coro (yield (string "text " i)) i)))
                 (each m more (resume m))
                 (def second-values (map resume fibers))
                 (gccollect)
                 [first-values second-values (map resume fibers) (map resume more)]))
  (repeat 3
    (assert (deep= [(seq [i :range [0 500]] @[i]) (seq [i :range [0 500]] @[@[i] i])
                    (seq [i :range [0 500]] [@[i] @[@[i] i]]) (range 500)]
                   (f 500)) "many new fibers")))

# With what other fibers have left behind in the same memory
(each f (pair '(fn caller [body] (def r (fiber/new body)) r))
  (def f0 (fn [] (yield 7)))
  (repeat 30 (resume (fiber/new f0)))
  (gccollect)
  (def new (seq [_ :range [0 40]] (f f0)))
  (assert (all |(nil? (fiber/last-value $)) new) "last value of a new fiber"))
(each f (pair '(fn caller [body] (def r (hash body)) (def s (fiber/new)) [r s]))
  (def [success err] (protect (f (sized 5))))
  (assert (and (not success) (string/has-prefix? "arity mismatch" err)) "fiber without a function"))

# Sizes around that of the usual stack, which would damage its neighbors if it was too small
(each f (pair '(fn caller [body] (def r (fiber/new body)) r))
  (repeat 3
    (dirty-stacks)
    (each n [55 56 57 58 59 60] (assert (= [n n] [(resume (f (sized n))) (resume (f (sized n)))]) "size of a stack")))
  (repeat 3 (gccollect)))

# Without free blocks, while there still are free stacks
(let [interval (gcinterval)]
  (each f (pair '(fn caller [body] (def r (fiber/new body)) r))
    (dirty-stacks)
    (gcsetinterval 0x10000000)
    (def kept (seq [n :range [60 160] i :range [0 1000]] (string/repeat "x" n)))
    (assert (deep= (range 40) (seq [i :range [0 40]] (resume (f (fn [] i))))) "no free blocks")
    (gcsetinterval interval)))

# The instruction that calls fiber/new can call something else after a jump
(defn jump-target [] 1)
(def jump
  '{:arity 2 :slotcount 4
    :bytecode @[(push 0) (movn 2 1) (jmpif 1 2) (ldc 2 0) (call 3 2) (ret 3)]})
(each f [(asm (put (table ;(kvs jump)) :constants [fiber/new]))
         (codegen/compile (asm (put (table ;(kvs jump)) :constants [fiber/new])))]
  (assert (= :fiber (type (f jump-target nil))) "call after a jump")
  (assert (= [jump-target] (f jump-target tuple)) "call something else after a jump"))

# Types of values, and comparisons with keywords
(def typed-values
  [nil true false 0 -7.5 math/nan (- math/nan) math/inf math/-inf "a" 'a :a :number :table [1] '[2] @[] {:a 1} @{} @"b"
   (fn [x] x) type (fiber/new (fn [])) (int/s64 3) (int/u64 3) (math/rng 1) (peg/compile 1) (ev/chan) stdout
   ;(if (dyn 'ffi/malloc) [((in (dyn 'ffi/malloc) :value) 0)] [])])
(def type-keywords
  [:number :nil :boolean :fiber :string :symbol :keyword :array :tuple :table :struct :buffer :function :cfunction :pointer
   :abstract :core/s64 :core/rng])
(def type-callers
  ~[(fn caller [xs] (def out @[]) (for i 0 (length xs) (array/push out (type (in xs i)))) out)
    (fn caller [xs] (def f (fn [x] (type x))) (def out @[]) (each x xs (array/push out (f x))) out)
    (fn caller [xs] (def f (fn [x] (def t (type x)) [t x])) (def out @[]) (each x xs (array/push out (in (f x) 0))) out)
    (fn caller [xs] (def f (fn [x] (type (type x)))) (def out @[]) (each x xs (array/push out (f x) (type (type x)))) out)
    (fn caller [xs] (map type xs))
    (fn caller [xs] (def out @[]) (var s 0.5) (for i 0 (length xs) (set s (+ s i)) (array/push out (type s) (= (type s) :number) (type (in xs i)) s)) out)
    ,;(seq [k :in type-keywords]
        ~(fn caller [xs] (def f (fn [x] (= (type x) ,k))) (def g (fn [x] (if (not= ,k (type x)) 1 2))) (def out @[])
           (each x xs (array/push out (f x) (g x) (= x ,k) (not= ,k x) (if (= (type x) ,k) 1 2) (if (= ,k (type x)) 1 2) (if (not= x ,k) 1 2))) out))
    (fn caller [xs] (def f (fn [x] (case (type x) :number 1 :string 2 :core/s64 3 :table 4 :nil 5 :tuple 6 7)))
      (def out @[]) (each x xs (array/push out (f x) (case (type x) :keyword 1 :symbol 2 :function 3 :core/rng 4))) out)
    # Constants that are compared by their contents, and others that are not
    (fn caller [xs] (def out @[])
      (each x xs (array/push out (= x "a") (= x '[1]) (= x '{:a 1}) (= x 'a) (= x ,type) (= x ,(int/s64 3)) (= x ,math/nan) (= x -7.5) (not= x "a") (not= x ,type))) out)
    (fn caller [xs] (def out @[]) (each x xs (array/push out (number? x) (symbol? x) (tuple? x) (function? x) (table? x) (idempotent? x) (keyword? x))) out)])
(each form type-callers
  (def f (eval form))
  (def g (codegen/compile (eval form)))
  (repeat 5 (g typed-values))
  (assert (= (string/format "%n" (f typed-values)) (string/format "%n" (g typed-values))) (string/format "%n" form))
  # Each type on its own, after code for others
  (each x typed-values
    (assert (= (string/format "%n" (f [x x])) (string/format "%n" (g [x x]))) (string/format "%n with %n" form x)))
  (check-warm form [[[1 2]] [["a" :a]] [[(int/s64 1)]]] [typed-values]))
(check-warm '(fn caller [x y] (var s 0) (for i 0 5 (set s (type))) s) [[1 2]] [1 2])
(check-warm '(fn caller [x y] (var s 0) (for i 0 5 (set s (type x y))) s) [[1 2]] [1 2])
(check-warm '(fn caller [& xs] (var s 0) (for i 0 5 (set s (not ;xs))) s) [[1]] [1 2])
(check-warm '(fn caller [f x] (var s 0) (for i 0 5 (set s (f x))) s) [[not 1] [not nil] [type 1] [inc 1]] [not false])
# All of these know the constant in slot 2 only on some paths, or not any more
(def type-comparisons
  '[[@[(push 0) (ldc 1 0) (call 1 1) (ldc 2 1) (eq 1 1 2) (ret 1)] 0]
    [@[(ldc 2 1) (push 0) (ldc 1 0) (call 1 1) (eq 1 2 1) (ret 1)] 0]
    [@[(ldc 2 3) (jmpif 0 2) (ldc 2 1) (eq 1 0 2) (ret 1)] "k"] # Jumps to the comparison
    [@[(ldc 2 3) (jmpif 0 2) (ldc 2 1) (eq 1 2 0) (jmpif 1 2) (ret 0) (ret 2)] "k"]
    [@[(ldc 2 3) (jmpif 0 2) (ldc 2 1) (ldc 1 0) (eq 1 0 2) (ret 1)] "k"]
    [@[(ldc 2 1) (ldc 2 3) (eq 1 0 2) (ret 1)] "k"]           # Replaces the constant
    [@[(ldc 1 1) (ldc 2 3) (movn 1 2) (eq 1 1 0) (ret 1)] "k"]
    [@[(ldc 2 1) (push 0) (ldc 1 0) (call 2 1) (eq 1 2 0) (ret 1)] :nil]
    [@[(ldc 2 1) (push 0) (ldc 1 4) (call 2 1) (ldc 1 5) (eq 1 2 1) (ret 1)] -0.5]
    [@[(ldc 2 1) (eq 2 2 2) (ret 2)] 0]
    [@[(ldc 2 1) (neq 0 0 2) (ret 0)] :number]])
(each [bytecode other] type-comparisons
  (defn make [] (asm {:arity 1 :slotcount 3 :constants [type :number :nil "k" math/trunc 0] :bytecode bytecode}))
  (def callers (seq [compiled :in [false true]]
                 (def f (make))
                 (def caller (eval '(fn caller [f xs] (def out @[]) (for i 0 (length xs) (array/push out (f (in xs i)))) out)))
                 (when compiled (codegen/compile f) (codegen/compile caller) (repeat 3 (caller f (range 2000))))
                 (fn [xs] (seq [x :in xs] [(outcome caller [f [x]]) (outcome f [x])]))))
  (def xs [nil 1 other (string "k" "") (string/slice "kk" 1) :nil :number "number"])
  (assert (deep= ;(map |($ xs) callers)) (string/format "%n" bytecode)))
# C functions as arguments
(def native-argument-callers
  '[(fn caller [f n & rest] (def out @[]) (for i 0 n (array/push out (f i ;rest))) out)
    (fn caller [f n] (def out @[]) (for i 0 n (array/push out (f i))) out)
    (fn caller [f n] (def g (fn [f y] (f y))) (def out @[]) (for i 0 n (array/push out (g f i))) out)
    (fn caller [f n] (def g (fn [f y] (def z (f y)) [z y])) (def out @[]) (for i 0 n (array/push out (g f i))) out)
    (fn caller [f n] (def g (fn [f y] (f (f y)))) (def h (fn [f y] (def t (- y 0.5)) (g f t))) (def out @[]) (for i 0 n (array/push out (h f i))) out)
    (fn caller [f n] (def g (fn [y] (f y y))) (def out @[]) (for i 0 n (array/push out (g i) (f i i))) out)
    (fn caller [f n] (def g (fn [] (f))) (def out @[]) (for i 0 n (array/push out (g) (f))) out)
    (fn caller [f n] (map f (range n)))
    (fn caller [f n] (def g (fn [f y] (f y))) (var s 1.5) (for i 0 n (set s (f s)) (set s (g f (+ s 0.75)))) s)])
(def native-arguments
  [math/abs math/sqrt math/floor math/ceil math/trunc math/round math/hypot string type array tuple length error
   (fn [x] (+ x 1)) (fn [x] (string x)) {1 2 3 4} inc describe])
(each caller native-argument-callers
  (each f native-arguments
    (check-warm caller [[f 5] [math/floor 5] [type 3] [inc 4]] [f 1300]))
  # All of them, one after another
  (check-warm caller (seq [f :in native-arguments] [f 3])
              ;(seq [f :in [math/floor math/round tuple inc math/abs type]] [f 1300])))
# Those that do more than to compute a value
(def native-effect-callers
  '[(fn caller [f xs ys] (var s nil) (for i 0 (length xs) (set s (f (in xs i) (in ys i)))) [s])
    (fn caller [f xs ys] (def g (fn [f x y] (f x y))) (var s nil) (for i 0 (length xs) (set s (g f (in xs i) (in ys i)))) [s])
    (fn caller [f xs ys] (def g (fn [f x y] (def z (f x y)) [z x])) (def h (fn [f x y] (def t [x]) (g f x y)))
       (var s nil) (for i 0 (length xs) (set s (h f (in xs i) (in ys i)))) [s])])
(defn run-native-effects [caller-form run]
  (def results
    (map (fn [is-compiled]
           (def caller (eval caller-form))
           (when is-compiled
             (codegen/compile caller)
             (repeat 3 (caller string (range 2000) (range 2000))))
           (run caller))
         [false true]))
  (assert (deep= ;results) (string/format "%n: %n" caller-form results)))
(each form native-effect-callers
  (run-native-effects form
    (fn [caller]
      (def channel (ev/chan 10))
      (for i 0 6 (ev/give channel i))
      (def done (ev/chan 1))
      (def fib (ev/go (fiber/new (fn [] (def r (caller ev/select [channel channel channel] [channel channel channel])) r) :tp) nil done))
      (ev/take done)
      [(fiber/status fib) (mask-addresses (string/format "%n" (fiber/last-value fib))) (ev/count channel)]))
  (run-native-effects form
    (fn [caller]
      (seq [limit :range [10 80]]
        (def fib (fiber/new (fn [] (def r (caller fiber/setmaxstack [(fiber/current) (fiber/current) (fiber/current)] [1000 limit 1000])) r) :e))
        (def value (resume fib))
        (mask-addresses (string/format "%n %n" value (describe-frames (debug/stack fib)))))))
  # Breakpoints in the caller
  (for pc 0 (length ((disasm (eval form)) :bytecode))
    (run-native-effects form
      (fn [caller]
        (def fib (fiber/new (fn [] (def r (caller debug/fbreak [caller caller] [pc pc])) r) :ed))
        (def log @[])
        (repeat 6
          (resume fib)
          (array/push log (fiber/status fib) (describe-stack fib))
          (if (= :dead (fiber/status fib)) (break)))
        (debug/unfbreak caller pc)
        log)))
  # Janet code in between that moves the stack, and collects garbage
  (run-native-effects form
    (fn [caller]
      (seq [depth :in [0 10 1000]]
        (defn deep [n] (if (= n 0) (do (gccollect) 0) (+ 1 (deep (- n 1)))))
        (def grammar (peg/compile ~(cmt (constant ,depth) ,(fn [n] (string (deep n))))))
        (def fib (fiber/new (fn [] (def r (caller peg/match [grammar grammar] ["a" "b"])) r)))
        (mask-addresses (string/format "%n" (resume fib)))))))

# What inlined functions call can become known after they are inlined, or after they
# could not be
(defn code-size [f] (length (codegen/code f)))
(defn learning-functions []
  (def env (make-env))
  (each form '[(defn lookup [p] (p :x))
               (defn lookup-twice [a b] (+ (a :x) (b :x)))
               (defn maybe-lookup [p k] (if (nil? p) 0 (p k)))
               (defn apply-twice [f x] (f (f x)))
               (defn outer-lookup [p] (def x (lookup p)) (+ x 1))
               (defn outer-tail [p k] (maybe-lookup p k))
               (defn use-text [p k] (if (nil? p) 0 (string k)))]
    (eval form env))
  env)
(def learning-callers
  '[[(fn caller [n p f] (var s 0) (for i 0 n (set s (lookup p))) s) true]
    [(fn caller [n p f] (var s 0) (for i 0 n (set s (lookup-twice p p))) s) true]
    [(fn caller [n p f] (var s 0) (for i 0 n (set s (maybe-lookup (if (> i 2) p) :x))) s) true]
    [(fn caller [n p f] (var s 0) (for i 0 n (set s (apply-twice f i))) s) true]
    [(fn caller [n p f] (var s 0) (for i 0 n (set s (outer-lookup p))) s) true]
    [(fn caller [n p f] (var s 0) (for i 0 n (set s (outer-tail p :x))) s) true]
    [(fn caller [n p f] (def g (fn [p] (def x (lookup p)) x)) (var s 0) (for i 0 n (set s (g p))) s) true]
    [(fn caller [n p f] (var s 0) (for i 0 n (set s (use-text p :x))) s) false]])
(each [form is-learning] learning-callers
  (def [caller compiled] (map (fn [_] (eval form (learning-functions))) [0 1]))
  (codegen/compile compiled)
  (def arguments [{:x 3} (fn [x] (+ x 1))])
  (def before (code-size compiled))
  (repeat 20 (assert (= (caller 5000 ;arguments) (compiled 5000 ;arguments)) "while learning"))
  (def after (code-size compiled))
  (assert (= is-learning (> after before)) (string/format "%n learns: %d %d" form before after))
  (repeat 20 (compiled 5000 ;arguments))
  (assert (= after (code-size compiled)) "done with learning")
  (loop [p :in [{:x 3} @{:x :a} [1] nil "text" (int/s64 4) inc] f :in [inc {1 2 2 5} string nil] n :in [0 1 4 7]]
    (def [want got] (map |(mask-addresses (string/format "%n" (failure $ n p f))) [caller compiled]))
    (assert (= want got) (string/format "%n with %n %n %n: %s %s" form n p f want got))))

# Looking at something that cannot be inlined does not use up later chances
(let [caller (codegen/compile (eval '(fn caller [n p f] (var s 0) (for i 0 n (set s (maybe-lookup p :x))) s) (learning-functions)))]
  (repeat 4 (caller 5000 string nil))
  (def before (code-size caller))
  (repeat 40 (caller 5000 {:x 3} nil))
  (assert (> (code-size caller) before) "learns after failures"))

# Functions that create data structures
(def making-functions
  '[(fn callee [x] [x (+ x 1)])
    (fn callee [x] (tuple/brackets x))
    (fn callee [x] ~[,x 1])
    (fn callee [x] @[])
    (fn callee [x] @[x [x x] x])
    (fn callee [x] {:a x :b [x] :c 1 :d nil x :e})
    (fn callee [x] @{:a x x @{:b x}})
    (fn callee [x] {x 1 x 2})
    (fn callee [x] (def [a b] [x 2]) (if (= x 3) @[b a] {a b}))
    (fn callee [x] (def a [x]) (def b [a a]) (error [b x]))
    (fn callee [x] [1 2 3 4 5 6 (in [x 1] 0) 8 9 10])])
(each callee making-functions
  (def f (eval callee))
  (each caller ['(fn caller [f n] (def out @[]) (for i 0 n (array/push out (f i))) out)
                '(fn caller [f n] (def g (fn [y] (def z (f y)) [z y])) (var z nil) (for i 0 n (set z [(g i) (g z)])) z)
                '(fn caller [f n] (def g (fn [y] (f y))) (def out @[]) (for i 0 n (array/push out (g (+ i 0.5)))) out)
                ~(fn caller [f n] (def out @[]) (for i 0 n (def a (,f i)) (def b (,f a)) (array/push out a b)) out)]
    (check-warm caller (seq [n :in [0 1 5]] [f n]) [f 3000])))

# Leaving a function between what it pushes, also when tail calls have replaced frames
(let [maker (fn [& bytecode]
              (asm {:name "maker" :arity 2 :min-arity 2 :max-arity 2 :slotcount 5 :constants [:a [1 2]] :bytecode bytecode}))
      makers [(maker '(push 1) '(geti 2 0 1) '(push3 2 1 0) '(mktup 3) '(ret 3))
              (maker '(push3 0 1 0) '(geti 2 0 1) '(add 3 2 1) '(push3 3 2 1) '(mkstu 0) '(ret 0))
              (maker '(push3 0 1 0) '(mktab 0) '(ret 0))
              (maker '(push 0) '(jmpif 1 :other) '(push 1) :other '(geti 2 0 1) '(push 2) '(mkarr 2) '(ret 2))
              (maker '(jmpno 1 :other) '(push 1) :other '(geti 2 0 1) '(push 2) '(mktup 2) '(ret 2))]]
  (each f makers
    (each caller ['(fn caller [f x n] (var z nil) (for i 0 n (set z (f x i))) z)
                  '(fn caller [f x n] (def g (fn [x y] (def a [x]) (f x y))) (var z nil) (for i 0 n (set z [(g x i) z])) z)]
      (check-warm caller (seq [x :in [[1 2 3] @[4 5] "text" {1 2} 5 nil @{}] n :in [1 3]] [f x n]) [f [1 2 3] 3000])))
  # Numbers that are objects have no fast path, and do not end in an error
  (each f [(maker '(push 1) '(addim 2 0 1) '(push3 2 1 0) '(mktup 3) '(ret 3))
           (maker '(push3 0 1 0) '(add 3 0 1) '(push3 3 1 1) '(mkstu 0) '(ret 0))
           (maker '(mkarr 2) '(push3 0 1 2) '(add 3 0 1) '(push 3) '(mul 3 0 3) '(push2 3 0) '(mkarr 0) '(ret 0))]
    (each caller ['(fn caller [f x n] (var z nil) (for i 0 n (set z (f x i))) z)
                  '(fn caller [f x n] (def g (fn [x y] (def a [x]) (f x y))) (var z nil) (for i 0 n (set z [(g x i) z])) z)
                  '(fn caller [f x n] (def g (fn [x y] (def h (fn [x y] (f x y))) (h x y))) (var z nil) (for i 0 n (set z (g x i))) z)]
      (check-warm caller (seq [x :in [1 (int/s64 3) (int/u64 4)] n :in [1 3]] [f x n]) [f 1 3000]))))

# The garbage collector has to find everything that is in use after a call
(let [caller (codegen/compile
               (eval '(fn caller [f n] (var list nil) (for i 0 n (set list (f i (if (= 0 (% i 50)) nil list)))) list)))
      interval (gcinterval)]
  (gcsetinterval 1000)
  (each f [(fn [x rest] [x rest]) (fn [x rest] @{:x [x] :rest rest}) (fn [x rest] @[x rest])]
    (caller f 3000)
    (var list (caller f 5050))
    (for i 0 50
      (def [x rest] (if (table? list) [(in (list :x) 0) (list :rest)] list))
      (assert (= x (- 5049 i)) "contents of new data structures")
      (set list rest)))
  # Without any other calls, inlined code has to collect as well
  (let [caller (codegen/compile (eval '(fn caller [f n weak] (var s 0) (for i 0 n (set s (f i))) (length weak))))
        weak (table/weak 1)]
    (each f [(fn [x] [x]) (fn [x] @{x x}) (fn [x] (array x)) array tuple]
      (caller f 5000 weak)
      (put weak @[] 1)
      (assert (= 1 (length weak)) "weak reference")
      # That much is more than what is in use
      (assert (= 0 (caller f 200000 weak)) "inlined code collects garbage")))
  (gcsetinterval interval))
(let [caller (pair '(fn caller [f n] (var s 0) (for i 0 n (set s (f i))) s))
      f (eval '(fn callee [x] [x x x x x x x x x x x x x x x x x x x x x x x x x x]))
      results (map (fn [caller]
                     (caller f 3000)
                     (seq [limit :range [5 90]]
                       (def fib (fiber/new (fn [] (caller f 3)) :e))
                       (fiber/setmaxstack fib limit)
                       (def result (resume fib))
                       [(fiber/status fib) result (map |($ :pc) (debug/stack fib))])) caller)]
  (assert (deep= ;results) "stack limit with data to create"))
# From any distance to the end of the memory for the stack
(let [caller (codegen/compile (eval '(fn caller [f n] (var s 0) (for i 0 n (set s (f i))) s)))
      f (eval ~(fn callee [x] [,;(map (fn [i] 'x) (range 60))]))
      want (tuple ;(map (fn [i] 2) (range 60)))]
  (caller f 3000)
  (for slots 1 130
    (def deeper (asm {:arity 2 :slotcount (+ 3 slots) :constants [caller] :bytecode '[(push2 0 1) (ldc 2 0) (call 2 2) (ret 2)]}))
    (assert (= want (resume (fiber/new (fn [] (def r (deeper f 3)) r)))) "room on the stack")))

# Interrupts of loops with inlined calls
(each callee [inc + (eval '(fn callee [x &] x)) (eval '(fn callee [x] (+ x 1)))]
  (def arguments (if (= callee +) '[i 1] '[i]))
  (each caller [~(fn [f] (var i 0) (while true (set i (f ,;arguments)) (if (< i 0) (break))) i)
                ~(fn [f] (var i 0) (while true (set i (,callee ,;arguments)) (if (= i nil) (set i 0))) i)]
    (def compiled (codegen/compile (eval caller)))
    (def spinner (coro (compiled callee)))
    (ev/deadline 0.02 nil spinner true)
    (assert-error "deadline interrupts inlined code" (resume spinner))))

# Whatever a call checks can change after inlining as well
(let [caller (codegen/compile (eval '(fn [f n y] (var s 0) (for i 0 n (+= s (f i y))) [s y])))
      callee (eval '(fn callee [a b] (+ a b)))
      out @""]
  (def want (caller callee 3000 1))
  (def [_ code] [(caller callee 3000 1) (codegen/code caller)])
  (with-dyns [:err out :out out] (root-trace callee) (caller callee 2 1) (untrace callee))
  (assert (= 2 (length (string/find-all "trace" out))) "traced argument")
  (def fib (fiber/new (fn [] (caller callee 3 1)) :d))
  (debug/fbreak callee 0)
  (resume fib)
  (assert (= "callee" ((first (debug/stack fib)) :name)) "breakpoint in argument")
  (debug/unfbreak callee 0)
  (assert (deep= (caller callee 3 1) (resume fib)) "continue after breakpoint in argument")
  (codegen/compile callee)
  (assert (deep= want (caller callee 3000 1)) "argument after breakpoint"))

# Older machine code that is a part of other functions has to stop at breakpoints too
(let [env (make-env)
      [apply-it loop-it] (map |(eval $ env) '[(defn apply-it [f x] (def r (f x)) r)
                                              (defn loop-it [f n] (var s 0) (for i 0 n (+= s (apply-it f i))) s)])
      functions (map eval '[(fn [x] (+ x 1)) (fn [x] (* x 2)) (fn [x] (- x 3))])]
  (codegen/compile apply-it)
  (each f functions
    (for i 0 2000 (apply-it f i))
    (codegen/compile loop-it)
    (loop-it f 3000))
  (def fib (fiber/new (fn [] (loop-it (first functions) 3)) :d))
  (debug/fbreak apply-it 0)
  (resume fib)
  (assert (= "apply-it" ((first (debug/stack fib)) :name)) "breakpoint in older machine code")
  (debug/unfbreak apply-it 0)
  (assert (= 6 (resume fib)) "continue after breakpoint in older machine code"))

# There has to be enough stack for all of the functions that a call was found to call
(let [functions [(eval '(fn few [x] (+ x 1)))
                 (asm {:name "lots" :arity 1 :min-arity 1 :max-arity 1 :slotcount 200
                       :bytecode [;(seq [i :range [20 200 10]] ~(addim ,i 0 1)) '(ret 190)]})]
      caller '(fn caller [f n] (var s 0) (for i 0 n (set s (f i))) s)
      run (fn [caller]
            (each f functions (caller f 3000))
            (seq [f :in functions limit :range [10 160 3]]
              (def fib (fiber/new (fn [] (caller f 3)) :e))
              (fiber/setmaxstack fib limit)
              (def result (resume fib))
              [(fiber/status fib) (mask-addresses (string result)) (map |($ :pc) (debug/stack fib))]))]
  (assert (deep= ;(map run (pair caller))) "stack for all functions"))

# Loading the function to call from a table, or from a fiber which takes the slow path
(let [callee (eval '(fn callee [x] (+ x 1)))]
  (defn caller [cell]
    (asm {:arity 1 :min-arity 1 :max-arity 1 :slotcount 5 :constants [cell]
          :bytecode '@[(ldi 1 0) (ldi 4 0) (push 1) (ldc 2 0) (geti 2 2 0) (call 3 2) (add 4 4 3)
                       (addim 1 1 1) (lt 2 1 0) (jmpif 2 -7) (ret 4)]}))
  (def cell @{0 callee})
  (def compiled (codegen/compile (caller cell)))
  (assert (= 4501500 (compiled 3000)) "function in a table")
  (put cell 0 (fn [x] x))
  (assert (= 4498500 (compiled 3000)) "other function in a table")
  (put cell 0 nil)
  (assert (deep= ;(map |(outcome $ [3]) [(caller cell) compiled])) "no function in a table")
  (def fib (coro (yield callee)))
  (resume fib)
  (assert (= 4501500 ((codegen/compile (caller fib)) 3000)) "function in a fiber"))

# Machine code that is running while its function gets compiled again
(def nested-caller
  '(do
     (var depth 0)
     (defn outer [f n] (var s 0) (for i 0 n (+= s (f i))) s)
     (defn small [x] (+ x 1))
     (fn [levels]
       (defn deeper [x]
         (if (and (= x 700) (< depth levels))
           (do (++ depth) (def r (string (outer small 3000) (outer deeper 1400))) (length r))
           x))
       (set depth 0)
       (def r [(outer deeper 1400) (outer small 10)])
       r)))
(check-same nested-caller [0] [1] [5])

# Functions that machine code expects do not get replaced by others at the same address
(let [caller (eval '(fn [f n] (var s 0) (for i 0 n (set s (f i))) s))]
  (codegen/compile caller)
  (for i 0 200
    (def f (eval ~(fn [x] (+ x ,i))))
    (unless (= (+ 999 i) (caller f 1000)) (error "wrong function"))
    (if (= 0 (% i 10)) (gccollect))))

# What a call checks can change at any time
(let [f (fn small [x] (+ x 1))
      caller (codegen/compile (eval ~(fn [x] (def y (,f x)) y)))
      out @""]
  (assert (= 3 (caller 2)) "inlined")
  (assert (codegen/code f) "inlined functions are compiled")
  (with-dyns [:err out :out out] (root-trace f) (caller 2) (untrace f))
  (assert (string/find "small" out) "traced calls are not inlined")
  (def fib (fiber/new (fn [] (caller 2)) :d))
  (debug/fbreak f 0)
  (resume fib)
  (assert (= :debug (fiber/status fib)) "breakpoint in inlined function")
  (debug/unfbreak f 0)
  (assert (= 3 (resume fib)) "continue after breakpoint"))
(let [f (eval '(fn [x y] (+ x y)))]
  (def [bytecode compiled] (pair ~(fn [x] (def y (,f x 1)) y)))
  (assert (deep= ;(map (fn [g] (seq [limit :range [0 60]]
                                 (def fib (fiber/new (fn [] (def r (g 1)) r) :e))
                                 (fiber/setmaxstack fib limit)
                                 [(resume fib) (fiber/status fib)])) [bytecode compiled])) "stack limit"))
(check-same ~(fn [f] (def g (fiber/new (fn [] (def x (,(fn [a b] (+ a b)) 1 2)) (yield x) (def y (,(fn [a b] (+ a b)) x 2)) y))) [(resume g) (resume g)]) [1])

# Values that were pushed before are arguments as well
(let [f (fn [a] (+ a 1))
      source {:arity 1 :min-arity 1 :max-arity 1 :slotcount 4 :constants [f]
              :bytecode '@[(push 0) (noop) (push 0) (ldc 1 0) (call 2 1) (ret 2)]}
      results (map |(outcome $ [1]) [(asm source) (codegen/compile (asm source))])]
  (assert (= ;(map |(string (peg/replace-all '(* "<function" (to ">")) "" $)) results)) (string/format "%n" results))
  (assert (string/has-prefix? ":error" (first results)) "too many arguments"))
# The stack grows at different points of the caller
(def add-small (fn [a b] (def c (+ a b)) (def d (* c 2)) (- d c)))
(each n [0 1 2 3 4 5 6]
  (def extra (seq [i :range [0 n]] ~(def ,(symbol "x" i) (+ n ,i))))
  (check-same ~(fn deep [n] ,;extra (def a (,add-small n 1)) (def b (if (> n 0) (deep (- n 1)) 0)) (def c (,add-small a b)) c)
              [10] [300] [3000]))
# Both signs of NaN, which have different tags
(check-same '(fn [x y] [(= x x) (not= x x) (= x y) (not= x y)])
            ;(seq [x :in [(/ 0 0) (- (/ 0 0)) math/nan 1 nil "a"] y :in [(/ 0 0) (- (/ 0 0)) 1 nil "a"]] [x y]))

# Slots start as nil, even if the stack has old values
(def unset-slot (codegen/compile (asm '{:arity 1 :min-arity 1 :max-arity 1 :slotcount 6 :bytecode @[(ret 5)]})))
(def fill-slots (codegen/compile (eval '(fn [x] (def a [x]) (def b [a]) (def c [b]) (def d [c]) (def e [d]) (def f [e]) [a b c d e f]))))
(check-same ~(fn [x] (def y (,fill-slots x)) (def z (,unset-slot x)) z) [1])
(check-same ~(fn [x] (def y (,fill-slots x)) (,unset-slot x)) [1])

# The stack limit holds even if the stack has space left
(defn depth-limit [recurse]
  (def depth @[0])
  (def limited (fiber/new (fn [] (recurse depth 1000) (fiber/setmaxstack (fiber/current) 500) (put depth 0 0) (recurse depth 1000)) :e))
  (def message (resume limited))
  [message (in depth 0)])
(let [form '(fn self [depth n] (put depth 0 (+ 1 (in depth 0))) (if (> n 0) (+ 1 (self depth (- n 1))) 0))
      expected (depth-limit (eval form))]
  (assert (= "stack overflow" (first expected)) "stack limit reached")
  (assert (= expected (depth-limit (codegen/compile (eval form)))) "stack limit"))

(debug/fbreak callee-b 0)
(def broken (fiber/new (fn [] (caller-b 3)) :d))
(resume broken)
(assert (= :debug (fiber/status broken)) "breakpoint in known callee")
(assert (= 7 (resume broken)) "continue known callee")
(debug/unfbreak callee-b 0)
(let [err @""]
  (with-dyns [:err err] (trace callee-b) (assert (= 7 (caller-b 3))) (untrace callee-b))
  (assert (string/find "callee-b 3" err) "trace known callee"))
(def self-break (codegen/compile (eval '(fn self [n f] (if (= n 2) (f)) (if (= n 0) 0 (+ 1 (self (- n 1) f)))))))
(def recursing (fiber/new (fn [] (self-break 4 (fn [] (debug/fbreak self-break 0)))) :d))
(resume recursing)
(assert (= :debug (fiber/status recursing)) "breakpoint set during recursion")
(debug/unfbreak self-break 0)
(assert (= 4 (resume recursing)) "continue recursion")

# Operators as values take a shortcut for two numbers, once they are compiled
(def operators [+ - * / div mod % band bor bxor blshift brshift brushift < <= > >= = not=])
(each op operators
  (codegen/compile op)
  (check-same ~(fn [f a b] (def x (f a b)) [x]) ;(map (fn [[a b]] [op a b]) all-pairs))
  (check-same ~(fn [f & args] (def x (f ;args)) [x]) [op] [op 7] [op 7 2 3] [op 1 2 3 4] [op 3 3 nil])
  (check-same ~(fn [f a b] (f a b)) [op 7 2] [op nil 2])
  (check-same ~(fn [f x] (var s x) (for i 1 5 (set s (f s i)) (if (boolean? s) (set s 1.5))) s) [op 100] [op 0.5] [op nil]))
(check-same '(fn [f xs] (reduce f 0 xs)) [+ [1 2 3]] [+ [1 (int/s64 2) 3]] [* []] [- [1 "a"]])
(check-same '(fn [xs f] (sorted xs f)) [[3 1 2 2] >] [[3 1 2 2] <] [[3 "a" 2 :b] >])
(def use-operator (codegen/compile (eval '(fn [f a b] (def x (f a b)) x))))
(let [err @""]
  (with-dyns [:err err] (trace +) (assert (= 3 (use-operator + 1 2))) (untrace +))
  (assert (string/find "+ 1 2" err) "trace operator"))
(debug/fbreak + 0)
(def in-operator (fiber/new (fn [] (use-operator + 1 2)) :d))
(resume in-operator)
(assert (= :debug (fiber/status in-operator)) "breakpoint in operator")
(debug/unfbreak + 0)
(assert (= 3 (resume in-operator)) "continue operator")
(def failing-operator (fiber/new (fn [] (use-operator < 1 {})) :e))
(assert (= true (resume failing-operator)) "compare different types")
(def failing-operator (fiber/new (fn [] (use-operator + 1 nil)) :e))
(resume failing-operator)
(assert (= "+" (get (first (debug/stack failing-operator)) :name)) "operator in stack trace")
(codegen/compile +)

# Tables and structs
(def dict-keys [:a 'a "a" "" "1234567" "12345678" "123456789" "X23456789" "a longer string with the same end" "A longer string with the same end" 1 -1 0 -0 0.5 1e300 math/inf math/nan nil true false [1 2] {:k 1} (int/s64 1) type 2147483648])
(def dicts
  [@{} {} (table/new 0) (table/new 100) @{nil 1} (struct :a nil)
   (tabseq [[i k] :pairs dict-keys :when (and (not (nil? k)) (= k k))] k i)
   (table/to-struct (tabseq [[i k] :pairs dict-keys :when (and (not (nil? k)) (= k k))] k i))
   (table/setproto @{:a 1} @{:a 2 0.5 :proto}) (table/setproto @{} (table/setproto @{} @{:a :deep 'a :symbol}))
   (struct/with-proto {0.5 :proto 'a 3} :a 1) (struct/with-proto (struct/with-proto {:a :deep}) 1 1)
   @{0 :zero} @{-0 :zero} {-0 :zero} @{"" 1 "12345678" 2 "a longer string with the same end" 3}
   (table/setproto @{"b" 1} @{"a" 2 0 3 true 4 type 5})
   (table/weak-keys 4) (table/weak-values 4)])
(def dict-pairs (seq [d :in dicts k :in dict-keys] [d k]))
(each form ['(fn [d k] (get d k)) '(fn [d k] (in d k)) '(fn [d k] (next d k))
            '(fn [d k] (var r nil) (for i 0 3 (set r [r (get d k) (get d i)])) r)]
  (check-same form ;dict-pairs))
(each form ['(fn [d k] (put d k :new) (put d k :newer) [(get d k) (length d) d])
            '(fn [d k] (put d k :new) (put d k nil) (put d k false) [(get d k) (length d) d])]
  (check-changing form ;(filter (fn [[d k]] (table? d)) dict-pairs)))
(check-same '(fn [d] (def seen @[]) (eachp [k v] d (array/push seen k v)) seen) ;(map tuple dicts))
(check-changing '(fn [d] (def seen @[]) (each k (keys d) (put d k nil)) (eachk k d (array/push seen k)) [seen d]) ;(map tuple (filter table? dicts)))
(check-same '(fn [] (def d (tabseq [i :range [1 40]] i i)) (def seen @[]) (eachk k d (array/push seen k) (put d k nil)) [seen d]) [])
(let [cycle @{:a 1}]
  (table/setproto cycle cycle)
  (check-same '(fn [d] [(get d :a) (get d :b)]) [cycle]))
# The limit for the length of a prototype chain
(let [chain (seq [i :range [0 205]] @{i i :last i})]
  (for i 0 204 (table/setproto (chain i) (chain (+ i 1))))
  (check-same '(fn [d k] (get d k)) ;(seq [k :in [1 198 199 200 201]] [(chain 0) k])))

# Data structures and keywords as functions, with and without a tail call
(def method-calls
  # Only calls between compiled functions stay in machine code
  (let [class @{:get-x (fn get-x [self] (self :x)) :add (fn [self & xs] (+ (self :x) ;xs)) :fail (fn fail [self] (error "failed"))
                :native string :number 5 :keyword :x :x 0 5 :five :indirect :get-x}]
    (each f class (if (function? f) (codegen/compile f)))
    [[(table/setproto @{:x 1} class)] [(struct/with-proto (table/to-struct class) :x 2)] [class] [@{}] [{}] [[1 2]] [nil] [(int/s64 1)] ["text"]]))
(each form ['(d k) '(def x (d k)) '(do (put @[] 0 (fn [] k)) (d k)) '(do (def f (fn [] k)) (def x (d k)) [x (f)])
            # Return from a tail call to compiled code, also with captured variables
            '(do (defn g [d k] (d k)) (def x (g d k)) [x])
            '(do (def box @[]) (defn g [d k] (put box 0 (fn [] k)) (d k)) (def x (g d k)) [x ((box 0))])]
  (check-same ~(fn [d k] ,form) ;dict-pairs)
  (check-same ~(fn [d k] ,form) ;(seq [d :in [[1 2 3] @[1 2 3] [] @[] "abc" @"abc" 1 :a 'a true nil] k :in [0 1 2 3 -1 0.5 -0 nil :a 'a "a" 1e10 [1 2 3] @{1 :b :a :c 'a :d true :e}]] [d k])))
(each method [:get-x :add :fail :native :number :keyword :indirect :missing]
  (each args [[] [3] [3 4]]
    (check-same ~(fn [o] (,method o ,;args)) ;method-calls)
    (check-same ~(fn [o] (def x (,method o ,;args)) [x]) ;method-calls)))
(check-same '(fn [f & args] (def x (f ;args)) [x]) [@{}] [{}] [[1]] [@{:a 1} :a :b] [:a] [[1 2] 0 1])
(check-same '(fn [t] (var s 0) (for i 0 50 (+= s (t :x) (t i) ([1 2] (% i 2)))) s) [(tabseq [k :in [:x ;(range 50)]] k 1.5)])
(check-same '(fn [o] (var s 0) (for i 0 50 (+= s (:add o i 1))) s) ;(take 3 method-calls))
# Methods that change between calls from the same place
(def method-changes
  ~(fn [steps]
     (def [a b c d] (map |(codegen/compile (fn method [self & xs] [$ (length self) ;xs])) [:a :b :c :d]))
     (def [one two] (map |(codegen/compile (fn [self x] [$ x])) [:one :two]))
     (def base @{:m a :other b}) (def class (table/setproto @{} base)) (def object (table/setproto @{} class))
     (def struct-object (struct/with-proto {:m one} :x 1))
     (def log @[])
     (defn call [o x] (def r (:m o x)) r)
     (defn tail [o x] (:m o x))
     # Leaves out the address in messages
     (defn result [f o x] (def [ok r] (protect (f o x))) (if ok r (first (string/split "<" r))))
     (each step steps
       (case step
         0 (put class :m one) 1 (put object :m two) 2 (put object :m nil) 3 (put class :m nil) 4 (put base :m c)
         5 (table/setproto object base) 6 (table/setproto object class) 7 (put base :m nil) 8 (put base :m d)
         9 (for i 0 40 (put class i i)) 10 (table/clear class) 11 (put object :m :x) 12 (table/setproto object nil)
         13 (for i 0 9 (put object [i] i)) 14 (put object :m table/rawget) 15 (gccollect) 16 (put base :m two))
       (each o [object class struct-object {:m b} (table/setproto @{} object)]
         (array/push log (result call o step) (result tail o 1))))
     log))
(def change-rng (math/rng 5))
(check-same method-changes [(range 17)] [[1 2 0 2 3 2 7 2 8 2]]
            ;(seq [_ :range [0 40]] [(seq [_ :range [0 25]] (math/rng-int change-rng 17))]))
# Search past the end of the entries, for each position of the name
(each name [:m :a :b :c :d :e :f :g]
  (check-same ~(fn [o] [(,name o) (do (def x (,name o)) x)])
              ;(seq [n :range [0 20] own :in [true false]]
                 (def o (tabseq [i :range [0 n]] (keyword "k" i) i))
                 (def f (codegen/compile (fn [self] [n (length self)])))
                 (if own (put o name f) (table/setproto o @{name f :z 1}))
                 [o])))
(let [loop-a @{} loop-b (table/setproto @{:x 1} loop-a)]
  (table/setproto loop-a loop-b)
  (check-same '(fn [o] (def x (:m o)) x) [loop-a] [loop-b]))
(each depth [1 2 198 199 200 201 202]
  (def f (codegen/compile (fn [self] :found)))
  (check-same '(fn [o] (def x (:m o)) x) [(reduce (fn [o _] (table/setproto @{} o)) @{:m f} (range depth))]
              [(reduce (fn [o i] (table/setproto @{i i} o)) @{:m f} (range depth))]))
# The name is only known on one of the paths to the call
(check-same '(fn [o x] (def y ((if x x :get-x) o)) y)
            ;(seq [o :in (map first method-calls) x :in [nil :fail :add length get]] [o x]))
(check-same '(fn [& args] (def x (:get-x ;args)) x) [] ;method-calls)
# The object of the previous call is still on the stack
(check-same '(fn [o & none] (def x (:m o)) (def y (:m ;none)) [x y])
            [@{:m (codegen/compile (fn [&opt self] (if self :object)))}])

(check-same '(do (defn walk [t n] (if (= n 0) (t :x) (walk t (- n 1)))) (fn [t] [(walk t 5) (walk t 0)])) [@{:x 1}] [{:x 1}])
(each form ['(fn data-call [d] (def x (d 5)) x) '(fn data-call [d] (d 5)) '(fn data-call [d] (:missing d))]
  (def f (codegen/compile (eval form)))
  (def failing (fiber/new (fn [] (def x (f @[1])) x) :e))
  (resume failing)
  (assert (= :error (fiber/status failing)) "invalid data call")
  (assert (find |(= "data-call" ($ :name)) (debug/stack failing)) "data call in stack trace"))

(each form ['(fn [d] (def x (d :a)) x) '(fn [d] (d :a)) '(fn [d] (def x (:m d)) x)]
  (def [bytecode compiled] (pair form))
  (defn limits [f]
    (seq [limit :range [0 60]]
      (def limited (fiber/new (fn [] (def x (f {:a 1 :m (fn [self] 2)})) x) :e))
      (fiber/setmaxstack limited limit)
      (resume limited)))
  (assert (deep= (limits bytecode) (limits compiled)) "stack limit in data call"))

# Length and items of all types
(def all-types
  [[] [1 2 3] @[] @[1 2 3] "" "a\0\xFF" "text" :a :key 'a 'symbol @"" @"a\0\xFF" @{} @{:a 1 0 2} {} {:a 1 1 2}
   (table/setproto @{0 5} @{1 6 :a 7}) (struct/with-proto {0 5} 1 6)
   nil true false 0 1.5 -1 math/nan math/inf type (fn []) (int/s64 5) (coro (yield 1)) (parser/new)])
(def item-keys [0 1 2 3 4 -1 0.5 -0 1e10 2147483647 -2147483648 math/nan math/inf nil true :a 'a "a" [1] @[]])
(check-same '(fn [d] (length d)) ;(map tuple all-types))
(check-same '(fn [d] [(length d) (length d)]) ;(map tuple all-types))
(check-same '(fn [d] (def [a b c d e] d) [a b c d e]) ;(map tuple all-types))
(check-same '(fn [d] (def {0 a :a b} d) [a b]) ;(map tuple all-types))
(each form ['(fn [d k] (get d k)) '(fn [d k] (get d k 7)) '(fn [d k] (in d k)) '(fn [d k] (def x (d k)) x)
            '(fn [d k] (def x (get d k)) (def y (get d k)) [k x y d])]
  (check-same form ;(seq [d :in all-types k :in item-keys] [d k])))
(check-same '(fn [k] (def f (coro (yield 5) (yield 6))) (resume f) [(get f k) (in f k) (do (def [a b] f) [a b])]) [0] [1] [:a])
(check-same '(fn [] (seq [x :in (coro (yield 5) (yield 6))] x)) [])
# The key 2147483647 overflows in the interpreter
(check-same '(fn [d k] (next d k))
            ;(seq [d :in all-types :unless (fiber? d) k :in item-keys :unless (= k 2147483647)] [d k]))
(check-same '(fn [d] (var s 0) (var n 0) (for i -2 300 (if-let [x (get d i)] (+= s x)) (+= n (length d))) [s n])
            [(string/repeat "ab\xFF" 90)] [(buffer/new-filled 256 200)] [(range 250)] [(tuple ;(range 250))] [@{1 2}] [{1 2}] [nil] [5])
(check-same '(fn [d] (def r @[]) (eachp [k v] d (array/push r k v)) (each v d (array/push r v)) r) ;(map tuple (take 17 all-types)))
(check-changing '(fn [b] (def r @[]) (for i 0 100 (array/push r (length b) (get b i)) (buffer/push b i)) r) [@""] [@"abc"])

# Different strings with the same hash, with equal and different lengths
(each [a b] [["key-149702" "key-162580"] ["key-102862" "key-259024"] ["key-46752" "k64531"] ["k9663" "key-79626"]]
  (check-same '(fn [a b] (def d @{a 1}) [(get d b) (do (put d b 2) (get d a)) (get d b) (length d)]) [a b] [b a]))
# Deleted entries count when deciding to grow, which shows in the order of keys
(check-same '(fn [] (def d @{}) (def log @[]) (for i 1 200 (put d i i) (put d (- i 3) nil) (array/push log ;(keys d))) log) [])

# The same random changes to tables with many collisions and deleted entries
(defn table-changes [seed]
  ~(fn []
     (def rng (math/rng ,seed))
     (def d @{})
     (def log @[])
     (def ks [,;(seq [i :range [0 24]] (case (% i 6) 0 (keyword "k" i) 1 ~(quote ,(symbol "s" i)) 2 (/ (- i 2) 2) 3 (string "text " i) 4 (string/repeat (string i) 9) (if (< i 12) (odd? i) (- i))))])
     (var last nil)
     (for i 0 400
       (def k (in ks (math/rng-int rng (if (< (% i 100) 50) 24 8))))
       (def action (math/rng-int rng 6))
       (cond
         (< action 2) (put d (if (string? k) (string/slice k) k) i)
         (= action 2) (put d k nil)
         (= action 3) (array/push log (get d k))
         (= action 4) (do (set last (next d last)) (array/push log last))
         (array/push log (length d)))
       (if (nil? (get d last)) (set last nil)))
     (eachp [k v] d (array/push log k v))
     (eachp [k v] (table/to-struct d) (array/push log k v (get d k)))
     log))
(each seed (range 40) (check-same (table-changes seed) []))

# Closures, on and off the stack
(check-same '(fn [n]
               (var x 0)
               (def inc (fn [by] (+= x by)))
               (for i 0 n (inc i))
               (def fs (seq [i :range [0 3]] (fn [] (++ x) (+ x i))))
               [x ;(map (fn [f] (f)) fs) x])
            [10] [0])
(def [make-counter-b make-counter] (pair '(fn [] (var n 0) {:next (fn [] (++ n)) :get (fn [] n)})))
(def c1 (make-counter))
(def c2 (make-counter))
((c1 :next)) ((c1 :next)) ((c2 :next))
(assert (= 2 ((c1 :get))) "closure 1")
(assert (= 1 ((c2 :get))) "closure 2")

# Fibers can suspend and resume at any point inside of machine code
(def [_ generator]
  (pair '(fn [n]
           (defn nested [x] (def got (yield x)) (+ x got))
           (var total 0)
           (for i 0 n (+= total (nested i)))
           total)))
(def fib1 (fiber/new (fn [] (generator 5))))
(def fib2 (fiber/new (fn [] (generator 5))))
(resume fib1)
(resume fib2)
(for i 0 4
  (assert (= (+ i 1) (resume fib1 100)) "yield 1")
  (assert (= (+ i 1) (resume fib2 1)) "yield 2"))
(assert (= 510 (resume fib1 100)) "result 1")
(assert (= 15 (resume fib2 1)) "result 2")

(def yielding (table/setproto @{} @{:+ (fn [&] (yield :in-method) 42)}))
(def [adder-b adder] (pair '(fn [a b] (def c (+ a b)) [c (type c)])))
(each f [adder-b adder]
  (def fib (fiber/new (fn [] (f yielding 1)) :ye))
  (assert (= "coerced from yield to error" (string/slice (string (resume fib)) -28)) "yield from method")
  (assert (= :error (fiber/status fib)) "yield from method status"))

(assert (= [:caught 3]
           ((codegen/compile (eval '(fn [] (try (do (def x 3) (error x)) ([e] [:caught e]))))))) "try")
(check-same '(fn []
               (def log @[])
               (protect
                 (defer (array/push log :cleanup)
                   (for i 0 9 (if (= i 3) (error 1)) (array/push log i))))
               log)
            [])

# Event loop
(def [_ sleeper] (pair '(fn [ch n] (for i 0 n (ev/sleep 0) (ev/give ch i)) :done)))
(def ch (ev/chan 1))
(def task (ev/go (fn [] (sleeper ch 10))))
(assert (deep= (range 10) (seq [_ :range [0 10]] (ev/take ch))) "event loop")

# Interrupting a loop that never calls anything
(def [_ spin] (pair '(fn [] (var i 0) (while true (++ i)))))
(def spinner (coro (spin)))
(ev/deadline 0.01 nil spinner true)
(assert-error "deadline interrupts machine code" (resume spinner))

# Stack traces point to the same source as with the interpreter
(defn trace-of [f]
  (def fib (fiber/new f :e))
  (resume fib)
  (map (fn [frame] [(frame :name) (frame :source-line) (frame :source-column) (frame :pc) (frame :tail)])
       (debug/stack fib)))
(def [trace-b trace-n]
  (pair '(fn outer []
           (def x 1)
           (defn inner [y] (def z (+ y 1)) (+ z (error "oops")))
           (+ 1 (inner x)))))
(assert (deep= (trace-of trace-b) (trace-of trace-n)) "stack trace")
(def [slow-b slow-n] (pair '(fn bad-add [a] (def b 1) (+ a b))))
(assert (deep= (first (trace-of (fn [] (slow-b :a) 1)))
               (first (trace-of (fn [] (slow-n :a) 1)))) "slow path stack trace")

# Breakpoints
(def [_ breakable] (pair '(fn [x] (def y (+ x 1)) (def z (* y 2)) z)))
(assert (= 8 (breakable 3)) "before breakpoint")
(debug/fbreak breakable 1)
(assert (nil? (codegen/code breakable)) "breakpoint needs bytecode")
(assert-error "cannot compile with breakpoint" (codegen/compile breakable))
(def fib (fiber/new (fn [] (breakable 3)) :d))
(resume fib)
(assert (= :debug (fiber/status fib)) "hit breakpoint")
(assert (= 8 (resume fib)) "continue after breakpoint")
(debug/unfbreak breakable 1)
(codegen/compile breakable)
(assert (string? (codegen/code breakable)) "compiled again")
(assert (= 8 (breakable 3)) "after breakpoint")

# Stepping
(def stepped (codegen/compile (eval '(fn [] (var a 1) (set a (+ a 1)) (set a (* a 5)) a))))
(def stepper (fiber/new stepped :d))
(var steps 0)
(var result nil)
(while (not= :dead (fiber/status stepper)) (set result (debug/step stepper)) (++ steps))
(assert (= 10 result) "step result")
(assert (> steps 3) "step count")
(assert (string? (codegen/code stepped)) "step keeps machine code")

# Garbage collection of values, and of functions while they are running
(def old-interval (gcinterval))
(gcsetinterval 1000)
(def [_ churn] (pair '(fn [n] (var acc nil) (for i 0 n (set acc [i (string i) @{:prev (get acc 0)}])) acc)))
(assert (deep= [1999 "1999" @{:prev 1998}] (churn 2000)) "collect values")
(var total 0)
(for i 0 300
  (def f (codegen/compile (eval ~(fn [] (def g (fn [x] [x (string x ,i)])) (gccollect) (g ,i)))))
  (+= total (get (f) 0)))
(assert (= total 44850) "collect functions")
(def hopper
  (codegen/compile
    (eval '(fn []
             (defn hop [n] (if (= n 0) :landed ((codegen/compile (eval ~(fn [k] (gccollect) (,(fn [f m] (f m)) k ,(- n 1))))) hop)))
             (hop 30)))))
(assert (= :landed (hopper)) "tail call away from collected code")
(gcsetinterval old-interval)

# Functions that are too big for short displacements
(def big (eval ~(fn [x] (var s x) ,;(seq [i :range [0 5000]] ~(+= s ,i)) (if (< s 0) :neg s))))
(assert (= (big 1) ((codegen/compile big) 1)) "big function")
(def many-slots (eval ~(fn [x] ,;(seq [i :range [0 400]] ~(def ,(symbol "s" i) (+ x ,i))) (+ ,;(seq [i :range [0 400]] (symbol "s" i))))))
(def expected (many-slots 1))
(assert (= expected ((codegen/compile many-slots) 1)) "many slots")

# Tracing, marshalling and disassembly
(def [_ copied] (pair '(fn [x] (+ x 1))))
(def copy (unmarshal (marshal copied make-image-dict) load-image-dict))
(assert (nil? (codegen/code copy)) "marshalling drops machine code")
(assert (= 2 (copy 1)) "marshalled function")
(assert (deep= (disasm copied :bytecode) (disasm copy :bytecode)) "bytecode is kept")
(def [_ traced] (pair '(fn [f x] (f x))))
(def err @"")
(with-dyns [:err err] (trace copied) (assert (= 2 (traced copied 1)) "traced")  (untrace copied))
(assert (string/find "trace" err) "trace output")

(defn outcome-with-stack
  "Like outcome, and with the slots of all frames after an error"
  [f args]
  (def fib (fiber/new (fn [] (f ;args)) :a))
  (def value (resume fib))
  (def slots (if (= :error (fiber/status fib)) (map (fn [frame] (map (fn [x] (if (function? x) :function x)) (get frame :slots []))) (debug/stack fib))))
  (mask-addresses (string/format "%q %q %q" (fiber/status fib) value slots)))

# Automatic compilation
(codegen/auto true)
(assert (= true (codegen/auto)) "auto is on")
(def once (eval '(fn [x] (+ x 1))))
(def looping (eval '(fn [n] (var s 0) (for i 0 n (+= s i)) s)))
(assert (nil? (codegen/code once)) "auto waits for calls")
(once 1)
(assert (nil? (codegen/code once)) "auto ignores one call")
(repeat 1000 (once 1))
(assert (codegen/code once) "auto compiles after many calls")
(assert (= 1 (looping 2)) "auto result of a short loop")
(assert (nil? (codegen/code looping)) "auto ignores short loops")
(assert (= 499500 (looping 1000)) "auto result of a long loop")
(assert (codegen/code looping) "auto compiles within a loop")
(assert (= 3 (once 2) (looping 3)) "auto result")
(repeat 1000 (filter odd? (range 9)))
(assert (codegen/code filter) "auto compiles core library")
(def fiber-body (eval '(fn [] (for i 0 1000 (yield i)))))
(assert (deep= (range 1000) (seq [x :in (fiber/new fiber-body :yi)] x)) "auto with fiber")
(assert (codegen/code fiber-body) "auto compiles fiber")

# Functions change to machine code within a loop, whatever their variables contain by then
(each [form & arglists]
  '[[(fn [n xs] (var s 0) (for i 0 n (+= s (* i (in xs (% i 3)))) (put xs 3 i)) [s xs]) [1000 @[1 2 3]] [1000 @{0 1 1 2 2 3}] [0 @[1]]]
    [(fn [n x] (var s 0) (var i 0) (while (< i n) (++ i) (set s (if (= i 700) x (if (number? s) (+ s i) i)))) [s i]) [1000 nil] [701 "a"] [700 :b]]
    [(fn [n x] (var s 0) (var i 0) (while (not= i n) (++ i) (if (= i 500) (+= s x)) (+= s 1)) s) [1000 nil] [1000 5] [400 nil]]
    [(fn [n x] (var s 0) (for i 0 n (for j 0 i (if (> j 5) (break)) (+= s (* i j)))) [s x]) [100 1] [3 1]]
    [(fn [n x] (def out @[]) (var a 0) (defn add [k] (+= a k)) (for i 0 n (add i) (if (zero? (% i 50)) (array/push out a (fn [] i)))) [a (length out) ((last out))]) [500 1]]
    [(fn [n x] (var s 0) (for i 0 n (try (if (= 0 (% i 7)) (error i) (+= s 1)) ([e] (+= s e)))) s) [300 1]]
    [(fn [n x] (var s 0) (each v (range n) (+= s v)) (eachp [k v] {:a 1 :b 2} (+= s v)) s) [1000 1]]
    [(fn [n x] (var s nil) (for i 0 n (set s [i s]) (if (= 0 (% i 60)) (set s nil))) s) [500 1]]
    [(fn [n x] (var i 0) (while (when (< i n) (++ i))) i) [1000 1]]
    [(fn [n x] (var i 0) (forever (++ i) (if (> i n) (break)) (if (= i x) (x i))) i) [1000 1] [1000 600] [1000 nil]]
    [(fn [n x] (def b @"") (for i 0 n (buffer/push b (if (even? i) "a" 66)) (def [p q] [i (length b)]) (assert (= (+ p 1) q))) (string b)) [300 1]]]
  (each args arglists
    (def results
      (seq [automatic :in [false true]]
        (def f (eval form))
        (def arguments (map (fn [x] (if (array? x) (array/slice x) (if (table? x) (table/clone x) x))) args))
        (codegen/auto automatic)
        (def result (outcome-with-stack f arguments))
        (codegen/auto true)
        result))
    (assert (= ;results) (string/format "changing to machine code: %q with %q: %q" form args results))))
(def stopped (eval '(fn [n] (var s 0) (for i 0 n (+= s i)) s)))
(debug/fbreak stopped 0)
(def stopped-fiber (fiber/new (fn [] (stopped 1000)) :a))
(resume stopped-fiber)
(assert (= :debug (fiber/status stopped-fiber)) "breakpoint")
(assert (= 499500 (resume stopped-fiber)) "loop of a function with a breakpoint")
(assert (nil? (codegen/code stopped)) "no machine code with a breakpoint")
(debug/unfbreak stopped 0)
(assert (= 499500 (stopped 1000)) "loop after removing the breakpoint")
(assert (codegen/code stopped) "machine code after removing the breakpoint")
(codegen/auto false)
(def not-compiled (eval '(fn [x] x)))
(repeat 3 (not-compiled 1))
(assert (nil? (codegen/code not-compiled)) "auto is off")

# Compiling in another thread, and in a sandbox
(def thread-chan (ev/thread-chan 1))
(ev/thread
  (fn []
    (def f (codegen/compile (fn [x] (var s 0) (for i 0 x (+= s i)) s)))
    (def result (f 10))
    (sandbox :ffi-jit)
    (def [ok err] (protect (codegen/compile (fn [] 1))))
    (ev/give thread-chan [result ok err (f 10)])))
(assert (= [45 false "operation forbidden by sandbox" 45] (ev/take thread-chan)) "thread and sandbox")

(codegen/auto old-auto)
# Tuples and closures that are allocated in machine code
(def tuple-items
  [0 (/ -1 math/inf) 1 -2.5 1e300 5e-324 math/inf math/nan nil true false "" "text" 'symbol :keyword
   [] [1 2] '[] '[1 2] [[nil] '[true]] {} {:a 1} @[1] @{:a 1} @"buffer" (int/s64 7) (int/u64 7) print inc
   (fiber/new (fn [] 1)) stdout])
(def tuple-sizes [0 1 2 3 4 5 11 12 13 14 15 16 17 18 19 24])
(defn names [n] (seq [i :range [0 n]] (symbol "p" i)))
(defn same-tuple? [a b]
  (and (= (type a) (type b)) (= (length a) (length b)) (= (hash a) (hash b)) (= (tuple/type a) (tuple/type b))
       (= (tuple/sourcemap a) (tuple/sourcemap b))
       (all (fn [x y] (or (= x y) (and (= x math/nan) (= y math/nan)) (and (number? x) (not= x x) (not= y y)))) a b)))
(each size tuple-sizes
  (def params (names size))
  (def contents
    (array/concat (seq [offset :range [0 (length tuple-items)]]
                    (seq [i :range [0 size]] (in tuple-items (% (+ offset (* i 7)) (length tuple-items)))))
                  (map |(array/new-filled size $) tuple-items)))
  (each make [(tuple/brackets ;params) (tuple 'quasiquote (tuple/brackets ;(map |(tuple 'unquote $) params)))]
    (each form [~(fn caller ,(tuple/brackets ;params) ,make)
                ~(fn caller ,(tuple/brackets ;params) (def f (fn ,(tuple/brackets ;params) ,make)) (f ,;params))
                ~(fn caller ,(tuple/brackets ;params) (var r nil) (for i 0 3 (set r ,make)) r)]
      (def [plain compiled] (pair form))
      (each items contents
        (def [want got] [(plain ;items) (compiled ;items)])
        (assert (same-tuple? want got) (string/format "%n %n: %n" form items got))
        # As keys, from either side
        (when (= want got)
          (assert (= :found (in {want :found} got) (in {got :found} want)) "tuple as a key"))))))
# A number of values that is only known at runtime
(let [[plain compiled] (pair '(fn caller [xs ys] [;xs 1 ;ys :a]))]
  (each n [0 1 5 6 7 10 11 40]
    (def args [(range n) (map string (range (- 10 (min n 10))))])
    (assert (same-tuple? (plain ;args) (compiled ;args)) (string "spliced tuple " n))))

(each form
  '[(fn caller [n] (def out @[]) (for i 0 n (array/push out (fn [] i))) (map |($) out))
    (fn caller [n] (def out @[]) (for i 0 n (var x i) (array/push out (fn [] (++ x)) (fn [] (* 2 x)))) (map |[($) ($)] out))
    (fn caller [n] (defn outer [a] (fn [b] (fn [c] (fn [] [a b c n])))) (map |((((outer $) (* 2 $)) (* 3 $))) (range n)))
    (fn caller [n] (var x 1) (var i 0) (while (< i n) (def f (fn [] (set x (+ x 0.5)))) (f) (set x (* x 1.01)) (f) (++ i)) [x i])
    (fn caller [n] (def out @[]) (for i 0 n (array/push out (fn [a &opt b] 1))) (map (fn [f] [(f 1) (f 1 2)]) out))
    (fn caller [n] (defn f [k] (def g (fn [] (if (> k 0) (f (- k 1)) :end))) (g)) (seq [i :range [0 n]] (f i)))]
  (def [plain compiled] (pair form))
  (each n [0 1 2 30 200]
    (def results (seq [f :in [plain compiled]]
                   (def before (gcinterval))
                   (gcsetinterval 5000)
                   (def result (f n))
                   (gcsetinterval before)
                   result))
    (assert (deep= ;results) (string/format "%n with %d" form n))))

# Arrays that are allocated in machine code, together with their values
(defn same-items? [a b] (same-tuple? (tuple ;a) (tuple ;b)))
(each size [0 1 2 3 4 5 14 15 16 17 18 20 21 22 25]
  (def params (names size))
  (def make (array ;params))
  (each form [~(fn caller ,(tuple/brackets ;params) ,make)
              ~(fn caller ,(tuple/brackets ;params) (def f (fn ,(tuple/brackets ;params) ,make)) (f ,;params))
              ~(fn caller ,(tuple/brackets ;params) (var r nil) (for i 0 3 (set r ,make)) r)]
    (def [plain compiled] (pair form))
    (each offset (range (length tuple-items))
      (def items (seq [i :range [0 size]] (in tuple-items (% (+ offset (* i 7)) (length tuple-items)))))
      (def [want got other] [(plain ;items) (compiled ;items) (compiled ;items)])
      (assert (and (array? got) (same-items? want got)) (string/format "%n %n: %n" form items got))
      # Change the size in every way
      (each change [|(array/push $ :a) |(array/trim $) |(array/insert $ 0 :b :c) |(array/concat $ $)
                    |(array/remove $ 0 2) |(array/trim $) |(put $ 40 1) |(array/clear $) |(array/trim $) |(array/push $ 1)]
        (change want)
        (change got)
        (assert (same-items? want got) (string/format "%n %n, changed: %n" form items got)))
      (assert (same-items? items other) "arrays do not share values"))))
(let [[plain compiled] (pair '(fn caller [xs ys] @[;xs 1 ;ys :a]))]
  (each n [0 1 5 6 10 13 14 15 16 40]
    (def args [(range n) (map string (range (- 10 (min n 10))))])
    (assert (same-items? (plain ;args) (compiled ;args)) (string "spliced array " n))))
(each form
  '[(fn caller [n] (def out @[]) (for i 0 n (array/push out @[i @[] @[i i] @[i i i] @[i i i i i i]])) out)
    (fn caller [n] (def out @[]) (defn f [x] @[x (+ x 1)]) (for i 0 n (def a (f i)) (array/push a i i i) (put out (% i 40) a)) out)
    (fn caller [n] (def out @[]) (for i 0 n (array/push out [@[i] (fn [] @[i n])])) (map (fn [[a f]] [a (f)]) out))]
  (def [plain compiled] (pair form))
  (each n [0 1 30 1000]
    (def results (seq [f :in [plain compiled]]
                   (def before (gcinterval))
                   (gcsetinterval 5000)
                   (def result (f n))
                   (gcsetinterval before)
                   result))
    (assert (deep= ;results) (string/format "%n with %d" form n))))

# Structs and tables with constant keys that are created in machine code
(defn same-pairs? [a b]
  (def [ks other-ks] [(keys a) (keys b)])
  (and (= (type a) (type b)) (= (length a) (length b))
       (or (table? a) (= (hash a) (hash b)))
       # In the order of their slots
       (same-tuple? (tuple ;ks) (tuple ;other-ks))
       (same-tuple? (tuple ;(map |(in a $) ks)) (tuple ;(map |(in b $) other-ks)))
       (= (string/format "%j" (tuple ;ks)) (string/format "%j" (tuple ;other-ks)))))
(def key-sets
  [[] [:a] [:a :b] [:b :a] [:x :y :z] [:w :x :y :z] [:z :y :x :w] [:one :two :three :four :five]
   [0] [1 2] [0 1 2 3] [8 16 24 32] [-1 1.5 1e10 0] [true false] ["a" "b" "text"] [''a :a "a"] [[1 2] '[1 2]]
   [{:a 1} {:a 2}] [:a :a] [:a :b :a] [1 2 1 2] [0 -0] [nil] [:a nil :b] [math/nan] [:a math/nan] [:a 1 "b" [3]]])
(each ks key-sets
  (def params (names (length ks)))
  (def pairs (mapcat |[['quote $0] $1] ks params))
  (each kind [table struct]
    (def make (kind ;pairs))
    # The reader ignores some keys, so also create the call
    (each make [make ~(,kind ,;pairs)]
      (each form [~(fn caller ,(tuple/brackets ;params) ,make)
                  ~(fn caller ,(tuple/brackets ;params) (def f (fn ,(tuple/brackets ;params) ,make)) (f ,;params))
                  ~(fn caller ,(tuple/brackets ;params) (var r nil) (for i 0 3 (set r ,make)) r)]
        (def [plain compiled] (pair form))
        (each offset (range (length tuple-items))
          (def items (seq [i :range [0 (length ks)]] (in tuple-items (% (+ offset (* i 7)) (length tuple-items)))))
          (def [want got other] [(plain ;items) (compiled ;items) (compiled ;items)])
          (assert (same-pairs? want got) (string/format "%n %n: %n" form items got))
          (if (struct? want)
            (assert (or (some |(not= $ $) items) (= want got other (in {want got} other))) (string/format "%n as a key" got))
            (do
              (each t [want got] (put t :a nil) (for i 0 6 (put t i i)) (put t :new 1))
              (assert (same-pairs? want got) (string/format "%n %n, changed: %n" form items got))
              (assert (same-pairs? (plain ;items) other) "tables do not share slots"))))))))
# Keys that are not the ones it expects
(each form
  '[(fn caller [c x] {(if c :a :b) x :c 1})
    (fn caller [c x] @{:k (if c x 1) (if c :a :k) x})
    (fn caller [c x] (var k :a) (def r @[]) (for i 0 4 (array/push r {k x :z i}) (set k (if c i :b))) r)
    (fn caller [c x] (defn f [k v] {k v :other 1}) [(f :a x) (f c x) (f :b x)])
    (fn caller [c x] {:a {:b x :c @{:d x}} :e (if c {:f x} @{:g x})})
    (fn caller [c x] [(struct ;(if c [:a x] []) :b x) (table :c x ;(if c [:a x :b x] [:c 1 :d 2]))])]
  (def [plain compiled] (pair form))
  (each c [true false]
    (each x tuple-items
      (when (= x x)
        (assert (deep= (plain c x) (compiled c x)) (string/format "%n %n %n" form c x))))))
# A branch that skips some of the pushes, whose values are still on the stack from last time
(each make '[mkstu mktab]
  (def [plain compiled]
    (seq [_ :range [0 2]]
      (asm ~{:arity 2 :slotcount 5 :constants [:a :b]
             :bytecode [(ldc 2 0) (ldc 3 1) (push2 2 1) (jmpno 0 2) (push2 3 1) (,make 4) (ret 4)]})))
  (codegen/compile compiled)
  (def run (fn [f] (def all (f true 5)) (def some (f false 5)) [all some]))
  (assert (all same-pairs? (run plain) (run compiled)) (string make " with other pushes")))
(each form
  '[(fn caller [n] (seq [i :range [0 n]] {:a i :b {:c i} :d @{:e i :f [i]}}))
    (fn caller [n] (seq [i :range [0 n]] @{:a @{:x i} :b @{1 i 2 i 3 i} :c @{} :d {1 i 2 i 3 i 4 i}}))
    (fn caller [n] (defn point [x y] {:x x :y y}) (defn add [a b] (point (+ (a :x) (b :x)) (+ (a :y) (b :y))))
      (var p (point 0 0)) (for i 0 n (set p (add p (point i 1)))) p)]
  (def [plain compiled] (pair form))
  (each n [0 1 30 1000]
    (def results (seq [f :in [plain compiled]]
                   (def before (gcinterval))
                   (gcsetinterval 5000)
                   (def result (f n))
                   (gcsetinterval before)
                   result))
    (assert (deep= ;results) (string/format "%n with %d" form n))))

# Adding to buffers
(def texts (map |(string/slice (string/repeat "0123456789abcdef" 20) 0 $) [0 1 7 8 9 15 16 17 100 255 256 257 300]))
(def pushed
  [;texts :keyword 'symbol @"" @"buffer" (buffer/new 100) (buffer (texts 8)) (buffer/push (buffer/new 9) "123456789") 0 65 255 256 -1 -300
   2147483647 -2147483648 2147483648 -2147483649 1.5 math/nan math/inf nil true [1] @[1] {} print])
(each name '[buffer/push buffer/push-string buffer/push-byte]
  (def forms
    ~[(fn [size start x] (def b (buffer/push-string (buffer/new size) start)) [(,name b x) (length b) b])
      (fn [size start x] (def b (buffer/push-string (buffer/new size) start)) [(,name b x x "" x) b])
      (fn [size start x] (def b (buffer/push-string (buffer/new size) start)) [(,name b 65 66 x) b])
      (fn [size start x] (def b (buffer/push-string (buffer/new size) start)) (,name b x))
      (fn [size start x] (def b (buffer/push-string (buffer/new size) start)) (defn add [x] (,name b x)) (add x) (add x) [(add x) b])])
  (each form forms
    (check-with (fn [x] (if (buffer? x) (buffer x) x)) form
                ;(seq [size :in [0 300 1000] start :in ["" "abc"] x :in pushed] [size start x])))
  (check-same ~(fn [x] [(,name x)]) [@"abc"] ["abc"] [nil] [@[]])
  (check-same ~(fn [x y] [(,name x y)]) ["abc" "d"] [@[] 1] [nil nil])
  (check-same ~(fn [n] (def b @"") (for i 0 n (,name b ,(if (= name 'buffer/push-string) "xyz" 'i))) b) [0] [1] [100] [5000]))
(check-same '(fn [size] (def b (buffer/new size)) (buffer/push b "abc") (buffer/push b "x" b "-" b) (buffer/push-string b b "y" b) b) [0] [1000])
# Arrays have the same fields as buffers
(each name '[buffer/push buffer/push-string buffer/push-byte]
  (check-same ~(fn [x] [(,name (array/ensure @[1 2] 100 1) x)]) [0] ["abc"])
  # What comes before a wrong argument is added
  (each f (pair ~(fn [b x y] [(,name b x y)]))
    (def b (buffer/push (buffer/new 100) "abc"))
    (def x (if (= name 'buffer/push-byte) 65 "A"))
    (assert (not (first (protect (f b x nil)))) "wrong argument")
    (assert (deep= @"abcA" b) (string name " before a wrong argument"))))

# A jump to the call can bring another function
(def either
  {:arity 2 :slotcount 4 :constants [buffer/push buffer/clear]
   :bytecode '[(ldc 2 1) (push 0) (jmpif 1 2) (ldc 2 0) (call 3 2) (ret 3)]})
(each compile? [false true]
  (def f (asm either))
  (if compile? (codegen/compile f))
  (assert (deep= @"" (f @"ab" true)) "other function")
  (assert (deep= @"ab" (f @"ab" false)) "buffer/push"))

# Adding to arrays
(defn make-array [count capacity] (def a (array/new capacity)) (for i 0 count (put a i i)) a)
(def array-sizes (seq [count :in [0 1 2 5 100] free :in [0 1 2 3 50]] [count (+ count free)]))
(each form
  '[(fn [count capacity x] (def a (make-array count capacity)) [(array/push a x) (length a) (= a (array/push a x)) a])
    (fn [count capacity x] (def a (make-array count capacity)) (array/push a) a)
    (fn [count capacity x] (def a (make-array count capacity)) [(array/push a x 1) (length a) a])
    (fn [count capacity x] (def a (make-array count capacity)) [(array/push a x 1 nil [x] false) (length a) a])
    (fn [count capacity x] (def a (make-array count capacity)) (array/push a x))
    (fn [count capacity x] (def a (make-array count capacity)) [(array/push a ;(range 40)) x])
    (fn [count capacity x] (def a (make-array count capacity)) (defn add [x] (array/push a x)) (add x) (add x) [(add x) a])
    (fn [count capacity x] (def a (make-array count capacity)) (array/push a a) [(length a) (= a (last a)) (length (last a))])]
  (check-same form ;(seq [[count capacity] :in array-sizes x :in [7 nil "text"]] [count capacity x])))
(check-same '(fn [n] (def a @[]) (for i 0 n (array/push a [i])) a) [0] [1] [100] [5000])
(check-same '(fn [n] (def a @[]) (for i 0 n (array/push a [i] i)) a) [0] [1] [100] [5000])
(check-same '(fn [] [(array/push)]) [])
# The array of the call before is still behind the arguments
(check-same '(fn [a] (array/push a 1) [(array/push)]) [@[]])
(check-same '(fn [x] [(array/push x)]) [[]] [nil] [@"b"] [1] [@{}])
(check-same '(fn [x y] [(array/push x y)]) [[] 1] [nil 1] [@"b" 1] [1 1] [@{} 1] ["" 1] [math/nan 1])
(each f (pair '(fn [a x] (def b (array/push a x)) [(= a b)]))
  (def a (array/new 2))
  (repeat 3000 (f a a))
  (assert (and (= 3000 (length a)) (all |(= a $) a)) "array in itself")
  # Trimmed and cleared arrays have their own memory or none
  (assert (deep= @[1 2 3 4] (do (def b (array/trim (array/push (array/new 9) 1 2 3))) (f b 4) b)) "trimmed array")
  (assert (deep= @[4] (do (def b (array/clear @[1 2 3])) (f b 4) b)) "cleared array")
  (assert (deep= @[4] (do (def b (array/trim @[])) (f b 4) b)) "trimmed empty array")
  # What is added stays alive, and so does the array
  (def kept @[])
  (for i 0 300 (f kept [i (string i)]) (if (zero? (% i 7)) (gccollect)))
  (assert (deep= (seq [i :range [0 300]] [i (string i)]) kept) "garbage collection"))
(each compile? [false true]
  (def f (asm ~{:arity 2 :slotcount 4 :constants [,array/push ,array/clear]
                :bytecode [(ldc 2 1) (push 0) (jmpif 1 2) (ldc 2 0) (call 3 2) (ret 3)]}))
  (if compile? (codegen/compile f))
  (assert (deep= @[] (f @[1] true)) "other function")
  (assert (deep= @[1] (f @[1] false)) "array/push"))

# Strings of a single value
(def string-values
  [0 -1 7 255 100000 9007199254740991 1e15 1e300 -1e-300 0.5 (/ 1 3) -2.25 (* -1 0) math/nan math/inf (- math/inf) nil true false
   "" "abc" (string/repeat "x" 200) :key 'sym (keyword (string/repeat "k" 200)) (symbol "") @"" @"buffer"
   ;(map |(buffer (string/repeat "b" $)) [63 64 65 1000]) ;(map |(keyword (string/repeat "b" $)) [63 64 65]) string print
   ;(if (get root-env 'int/s64) [(int/s64 -5) (int/u64 5)] [])])
(each name '[string symbol keyword buffer]
  (check-same ~(fn [x] [(,name x) (,name x x) (type (,name x)) (get {(,name x) 1} (,name x "")) (= (,name x) (,name x ""))])
              ;(map tuple string-values))
  (check-same ~(fn [x] (defn make [y] (,name y)) [(make x) (length (make x))]) ;(map tuple string-values)))
(check-same '(fn [] [(string) (string nil) (length (string nil))]) [])
(check-same '(fn [xs] [(string ;xs) (map string xs)]) [[]] [[1]] [["a"]] [[1 2]] [[nil :b 3]])
(check-same '(fn [x] (def b (buffer x)) (def s (string b)) (buffer/push b "x") [s b (string b)]) [@"abc"] [@""])
(each f (pair '(fn [& xs] [(string ;xs)]))
  (each [text & xs] [["0" (* -1 0)] ["12" 1 2] ["1a" 1 "a"] ["true" true] ["false" false] ["" nil] ["" nil nil] ["-2.5" -2.5] ["k" :k] ["b" @"b"]]
    (assert (= text (in (f ;xs) 0)) (string/format "string of %n" xs))))
(each x string-values
  (assert (= (string x) (string x "") (string/join [(string x)]) (string/format "%s" (string x))) "string of one value")
  (assert (= (keyword x) (keyword (string x)) (keyword x "")) "keyword of one value")
  (assert (= (symbol x) (symbol (string x)) (symbol x "")) "symbol of one value"))
(check-same '(fn [n] (def out @[]) (for i 0 n (array/push out (string i) (string (/ i 7)))) out) [2000])

(each compile? [false true]
  (def f (asm ~{:arity 2 :slotcount 4 :constants [,string ,string/bytes]
                :bytecode [(ldc 2 1) (push 0) (jmpif 1 2) (ldc 2 0) (call 3 2) (ret 3)]}))
  (if compile? (codegen/compile f))
  (assert (= [116 101 120 116] (f "text" true)) "other function")
  (assert (= "text" (f "text" false)) "string"))

# Memory behind the end of a buffer that does not own it is left alone
(when (get root-env 'ffi/pointer-buffer)
  (def [_ compiled] (pair '(fn [b x] [(buffer/push b x 65 "yz")])))
  (def memory (buffer/new-filled 64 46))
  (def pointer (ffi/read :ptr (ffi/write :ptr memory)))
  (compiled (ffi/pointer-buffer pointer 64 2) "x")
  (assert (= (string memory) (string "..xAyz" (string/repeat "." 58))) "memory behind the end")
  (def full (ffi/pointer-buffer pointer 8 6))
  (assert-error "pinned memory" (compiled full "x")))

# Indices that certainly have no fraction are converted without a check for one
(def indexed-data
  [[] @[] [1 2 3] @[1 2 3] @[[4 5] @[6] {0 7}] {0 1 1 2 -1 3 0.5 4 4294967296 5} @{0 1 1 2 -1 3 0.5 4 4294967296 5} "abc" @"abc" :abc nil 1
   (range 70)])
(each index
  '[0 1 2 -1 32767 2147483647 2147483648 -2147483648 4294967296 4294967297 9007199254740993 1e300 -1e300 0.5 1.5 -0.5
    (* 1e300 1e300) (- (* 1e300 1e300) (* 1e300 1e300)) (* -1 0) (/ 4 2) (/ 1 2) (div 5 2) (div 1 0) (mod 5 3) (mod -5 0) (% -5 3) (% 5 0)
    (math/floor 1.5) (math/trunc -1.5) (math/ceil 0.5) (math/round 1e10) (math/sqrt 2) (- 0.5) (+ 0.5 0.5)
    (+ n 1) (- n 1) (* n 2) (* n 0.5) (- 2 n) (div n 2) (mod n 2) (% n 2) (math/floor n) (math/abs n)
    (/ n 2) (/ 3 n) (+ (/ 3 n) 1) (math/sqrt n) (+ (math/sqrt n) 1) (if (= n 1) 1 0.5) (if (= n 1) 0.5 1) (if (= n 1) 1 2) (if (= n 1) 1 n) (if (= n 1) nil 1) (if (= n 1) "a" 1)
    (do (var i 0) (while (and (< i n) (< i 5)) (+= i 1)) i)
    (do (var i 0) (while (and (< i n) (< i 5)) (+= i 0.5)) i)
    (do (var i 0) (when (= n 2) (set i 0.5)) i)
    (do (var i 0) (def f (fn [] (set i 0.5))) (when (= n 2) (f)) i)
    (do (var i 0) (def f (fn [x] (set i x))) (f n) (+ i 1))]
  (def arglists (seq [data :in indexed-data n :in [0 1 2 3 0.5 1.5 -1 -0.0 math/inf math/nan 1e10]] [data n]))
  (check-same ~(fn [data n] (def index ,index) (get data index)) ;arglists)
  (check-same ~(fn [data n] (def index ,index) (in data index)) ;arglists)
  (check-same ~(fn [data n] (def index ,index) (data index)) ;arglists)
  (check-same ~(fn [data n] (def out @[]) (for k 0 3 (def index ,index) (array/push out index (get data index))) out) ;arglists)
  (check-same ~(fn [data n] (def out @[]) (for k 0 3 (def index ,index) (array/push out (in data index))) out) ;arglists)
  (def small (filter (fn [[data n]] (and (or (not (indexed? data)) (< (length data) 60)) (not= n 1e10))) arglists))
  # Arrays grow up to the index, so leave out large ones
  (unless (index-of index '[32767 2147483647 (math/round 1e10)])
    (check-changing ~(fn [data n] (def index ,index) (put data index :new) data) ;small)
    (check-changing ~(fn [data n] (for k 0 3 (def index ,index) (put data index k)) data) ;small)))

# Methods of operands can return anything
(def fraction-table
  (table/setproto @{}
                  @{:+ (fn [& _] 0.5) :r+ (fn [& _] 1.5) :- (fn [& _] 0.5) :r- (fn [& _] 1.5) :* (fn [& _] 0.5) :r* (fn [& _] "x")
                    :div (fn [& _] 0.5) :rdiv (fn [& _] nil) :mod (fn [& _] 0.5) :rmod (fn [& _] 1.5) :% (fn [& _] 0.5) :r% (fn [& _] 1.5)}))
(each op '[+ - * div mod %]
  (each operands '[[x 2] [2 x]]
    (check-same ~(fn [data x] (get data (,op ,;operands)))
                ;(seq [x :in [fraction-table (if-let [s (get root-env 'int/s64)] ((s :value) 1) 1) 1 2.5 "a" nil]] [@[1 2 3 4 5] x]))
    (check-same ~(fn [data x] (var last nil) (for i 0 3 (def two 2) (set last (get data (+ i (,op ,;operands))))) last)
                ;(seq [x :in [fraction-table 1 2.5 "a" nil]] [@[1 2 3 4 5] x]))))

# The same for functions that are inlined, and for C functions that are only known from earlier calls
(defn index-times [x y] (* x y))
(defn index-floor [f x] (def index (f x)) (def index2 (f index)) [(get [1 2 3 4 5] index) (get [1 2 3 4 5] index2)])
(check-same ~(fn [data x] (def index (,index-times 2 x)) (get data index))
            ;(seq [x :in [fraction-table 1 2 0.5 0.6 "a" nil]] [@[1 2 3 4 5] x]))
(check-same ~(fn [data x] (var last nil) (for i 0 3 (def index (,index-times i x)) (set last [last (get data index)])) last)
            ;(seq [x :in [fraction-table 1 2 0.5 0.6 "a" nil]] [@[1 2 3 4 5] x]))
(def index-floor-compiled (codegen/compile (fn [f x] (def index (f x)) (def index2 (f index)) [(get [1 2 3 4 5] index) (get [1 2 3 4 5] index2)])))
(for i 0 3000 (index-floor-compiled math/floor 1.5))
(each f [math/floor math/sqrt math/abs (fn [x] 0.5) (fn [x] :a) {1.5 0.5 0.5 0.5} not type]
  (each x [0 1 1.5 2 "a" nil]
    (assert (= (outcome index-floor [f x]) (outcome index-floor-compiled [f x])) (string/format "%q of %q" f x))))

(defn index-with [start] (var f start) [(fn [g] (set f g)) (fn [x y] (def index (f x)) (def index2 (f index)) [(get [1 2 3 4 5] index) (get [1 2 3 4 5] index2)])])
(defn index-half [x &opt y] 0.5)
(each start [math/floor math/trunc index-times index-half length]
  (def [set-interpreted interpreted] (index-with start))
  (def [set-compiled compiled] (index-with start))
  (codegen/compile compiled)
  (for i 0 3000 (protect (compiled (if (= start length) [1] 1.5) 0)))
  (each f [math/floor math/sqrt (fn [x] 0.5) (fn [x] :a) {1.5 0.5 0.5 0.5} not index-half index-times]
    (set-interpreted f)
    (set-compiled f)
    (each x [0 1 1.5 2 "a" nil]
      (assert (= (outcome interpreted [x 1]) (outcome compiled [x 1])) (string/format "%q of %q" f x)))))

(do
  (def [bytecode compiled] (pair '(fn [f g] (def a (f 0)) (def b (g 0)) [a b])))
  (for i 0 3000 (compiled [1] [2]))
  (defn lower [i] (fiber/setmaxstack (fiber/current) 1) i)
  (each f [lower [1] @[1] {0 1}]
    (def results (seq [g :in [bytecode compiled]] (def fib (fiber/new (fn [] (g f [2])) :e)) [(resume fib) (fiber/status fib)]))
    (assert (deep= ;results) (string/format "maximum size of the stack: %q" results))))

# Loops keep arrays in registers, whatever else a variable contains before or after that
(defn check-stack [form & arglists]
  (def [bytecode compiled] (pair form))
  (each args arglists
    (def results (seq [f :in [bytecode compiled]] (outcome-with-stack f (map (fn [x] (case (type x) :array (array/slice x) :table (table/clone x) :buffer (buffer x) x)) args))))
    (assert (= ;results) (string/format "%q with %q: %q" form args results))))
(def array-args
  (seq [x :in [@[1 2 3] [1 2 3] @[@[1 2] [3 4] @{0 5 1 6}] {0 1 1 2 2 3} @{0 1 1 2 2 3} "abc" @"abc" nil 1 @[]]
        y :in [@[4 5 6] [4 5 6] {0 1} nil]]
    [x y]))
(each form
  '[(fn [x y] (var s 0) (for i 0 3 (+= s (+ (in x i) (get x i) (x i) (length x)))) s)
    (fn [x y] (var s 0) (for i 0 3 (+= s (x i)) (+= s (x 0)) (put x i s) (put x 0 1)) [s x])
    (fn [x y] (var s 0) (for i 0 6 (put x i s) (put x (+ i 1) i) (+= s (x i)) (+= s (length x))) [s x])
    (fn [x y] (var a x) (var s 0) (for i 0 3 (+= s (a 0)) (+= s (a 1)) (+= s (a 2)) (if (= i 1) (set a y))) [s a])
    (fn [x y] (var a x) (var s 0) (for i 0 3 (+= s (a 0)) (+= s (a 1)) (+= s (a 2)) (if (= i 1) (set a nil))) [s a])
    (fn [x y] (var a x) (var s 0) (for i 0 3 (+= s (a 0)) (+= s (a 1)) (+= s (a 2)) (if (= i 1) (set a (< i s)))) [s a])
    (fn [x y] (var a x) (def f (fn [] (set a y))) (var s 0) (for i 0 3 (+= s (a 0)) (+= s (a 1)) (+= s (a 2)) (if (= i 1) (f))) [s a])
    (fn [x y] (var s 0) (for i 0 3 (def row (x i)) (for j 0 2 (+= s (row j)) (+= s (row 0)) (+= s (row 1)) (+= s (length row)))) s)
    (fn [x y] (var s 0) (for i 0 3 (for j 0 3 (def row (if (= j 1) y x)) (+= s (row j)) (+= s (row 0)) (+= s (row 1)) (+= s (length row)))) s)
    (fn [x y] (var s 0) (for i 0 3 (each v x (+= s (y i)) (+= s (y 0)) (+= s v))) s)
    (fn [x y] (var s 0) (for i 0 3 (+= s (x 0)) (+= s (y 0)) (+= s (x 1)) (+= s (y 1)) (def z y) (+= s (z 2)) (+= s (z 0)) (+= s (z 1))) s)
    (fn [x y] (var s 0) (for i 0 3 (+= s (x 0)) (array/push x 7) (+= s (x 1)) (array/clear x) (+= s (get x 0 1)) (+= s (get x 1 1)) (array/push x 8 9)) [s x])
    (fn [x y] (var s 0) (for i 0 3 (def [a b] (if (= i 1) y x)) (+= s (* a b))) s)
    (fn [x y] (var s 0) (for i 0 3 (+= s (get x i 1)) (+= s (get x :a 1)) (+= s (get x 0.5 1)) (+= s (get x nil 1))) s)
    (fn [x y] (var s 0) (for i 0 3 (+= s (x i)) (+= s (in x :a)) (+= s (in x 0.5))) s)]
  (check-stack form ;array-args))
(defn array-sum [xs n] (var s 0) (for i 0 n (+= s (xs i)) (+= s (xs 0)) (+= s (xs 1))) s)
(defn array-first [xs i] (var y nil) (if (> i 1) (set y xs)) (+ (xs 0) (get y 0 0) (get y 1 0) (get y 2 0) (xs 1)))
(check-stack ~(fn [x y] (var s 0) (for i 0 3 (+= s (,array-first x i)) (+= s (,array-first y i)) (+= s (x 0))) s) ;array-args)
(check-stack ~(fn [x y] (var s 0) (for i 0 3 (+= s (,array-sum x 2)) (+= s (x 0)) (+= s (x 1)) (+= s (,array-sum y 3))) s) ;array-args)

# Numbers that nothing can see are not stored, but those in front of an error are
(each form
  '[(fn [x y] (var s 0) (for i 0 3 (+= s (+ (* 2 i) (* 3 i) (* 4 s))) (+= s (x (+ 1 (* 2 i))))) s)
    (fn [x y] (var s 0) (for i 0 3 (def a (* 2 i)) (def b (+ 1 a)) (def c (+ 2 a)) (+= s (+ (* a b) (* b c) (* 2 c))) (error [a b c s])) s)
    (fn [x y] (var s 0) (for i 0 3 (set s 1) (set s 2) (set s (+ s i)) (set s (+ s 1)) (set s (+ s (x i)))) s)
    (fn [x y] (var s 0) (for i 0 3 (set s 1) (set s 2) (set s (+ s i)) (if (> s 2) (set s nil)) (set s (+ s 1))) s)
    (fn [x y] (var s 0) (for i 0 3 (set s (* i 2)) (set s y) (set s i) (def t s) (set s (+ t 1)) (yield [s t])) s)
    (fn [x y] (var s 0) (for i 0 3 (set s (* i 2)) (def t s) (set s nil) (if (= t 2) (y t)) (set s 5) (set s true)) s)
    (fn [x y] (var s 0) (var t 0) (while (< s 9) (set t s) (set s (+ 1 s)) (set s (+ 1 s))) [s t])
    (fn [x y] (var s 0) (var t 0) (while (< s 9) (set t (/ s 2)) (set t (/ 1 t)) (set s (+ 1 s)) (set t (- t 1))) (x [s t]))]
  (check-stack form ;array-args))

# Numbers in loops of functions with many variables
(each others [0 20 55 60 63 64 70 120 130 200]
  (def fillers (seq [i :range [0 others]] ~(def ,(symbol "v" i) (x ,i))))
  (def form ~(fn [n x] (var s 0) ,;fillers (var t 1) (var u 2)
               (for i 0 n (+= s i) (+= t (* 2 s)) (+= u (- t i)) (if (= 0 (% i 5)) (x i)) (-= t u)) [s t u ,;(map |(in $ 1) fillers)]))
  (check-same form [20 (range 200)] [20 (tuple ;(range 200))] [3 (fn [i] (* i i))]))

# The registers belong to C functions that call compiled ones
(def sort-keys (codegen/compile (fn [x] (var s 0) (for i 0 3 (+= s (x 0)) (+= s (x 1)) (+= s (length x))) s)))
(assert (deep= (sort-by sort-keys @[@[3 1] @[2 1] [1 1] @[0 0]]) @[@[0 0] [1 1] @[2 1] @[3 1]]) "sort by compiled function")
(assert (deep= (map sort-keys @[@[3 1] @[2 1] [1 1]]) @[18 15 12]) "map with compiled function")
(assert (= "18 15" (string ((peg/match ~(cmt (* (quote "1") (quote "1")) ,(fn [a b] (sort-keys @[3 1]))) "11") 0) " " (sort-keys @[2 1]))) "called by a pattern")

# The maximum size of the stack changes within a loop
(def limit-form
  '(fn [f x] (var s 0) (for i 0 6 (+= s (x 0)) (+= s (x 1)) (f i) (+= s (x 0)) (+= s (x 1))) s))
(each at [0 1 3 5 9]
  (def results
    (seq [f :in (pair limit-form)]
      (def fib (fiber/new (fn [] (f (fn [i] (if (= i at) (fiber/setmaxstack (fiber/current) 1))) @[1 2])) :e))
      [(resume fib) (fiber/status fib)]))
  (assert (deep= ;results) (string/format "maximum size of the stack in a loop: %q" results)))
(do
  (def [bytecode compiled] (pair limit-form))
  (repeat 3000 (compiled identity @[1 2]))
  (each at [0 1 3 5 9]
    (def results
      (seq [f :in [bytecode compiled]]
        (def fib (fiber/new (fn [] (f (fn [i] (if (= i at) (fiber/setmaxstack (fiber/current) 1))) @[1 2])) :e))
        [(resume fib) (fiber/status fib)]))
    (assert (deep= ;results) (string/format "maximum size of the stack in a warm loop: %q" results))))

# Items next to the end of an array, with and without space left
(each capacity [2 3 4 20]
  (each index [-1 0 1 2 3]
    (each form ~[(fn [a] (put a ,index :x)) (fn [a] (def i ,index) (put a i :x)) (fn [a] (for i 0 1 (put a (+ i ,index) :x)))]
      (def results
        (seq [f :in (pair form)]
          (def a (array/new capacity))
          (array/push a 1 2)
          (def result (try (f a) ([err] err)))
          (string/format "%q %q" (if (= a result) :same result) a)))
      (assert (= ;results) (string/format "%q with %d: %q" form capacity results)))))

# Results of comparisons that are only used by the next jump, or by something else as well
(each form
  '[(fn [a b] (if (< a b) 1 2))
    (fn [a b] (def x (< a b)) (if x [x 1] [x 2]))
    (fn [a b] (def x (< a b)) (if x 1 x))
    (fn [a b] (def x (< a b)) (if x x 1))
    (fn [a b] (def x (= a b)) (def f (fn [] x)) (if x (f) [(f)]))
    (fn [a b] (var x nil) (def f (fn [] x)) (set x (= a b)) (if x (f) [(f)]))
    (fn [a b] (var x false) (def f (fn [y] (set x y))) (f a) (if x 1 2))
    (fn [a b] (var x true) (def f (fn [y] (set x y))) (for i 0 3 (if x (f b) (f a))) x)
    (fn [a b] (and (< a b) (> b 1) (= a 1)))
    (fn [a b] (or (< a b) (> b 1) (= a 1)))
    (fn [a b] (not (and (< a b) (not= b 1))))
    (fn [a b] (var x 0) (var last nil) (while (set last (< x a)) (+= x 1) (if (or (= x b) (> x 5)) (break))) [x last])
    (fn [a b] (var x 0) (var last nil) (while (and (< x a) (< x 5)) (set last (= x b)) (if last (+= x 2) (+= x 1))) [x last])
    (fn [a b] (var last :none) (for i 0 3 (def x (= i a)) (if x (set last x)) (def y (< i b)) (if y (set last [last y]))) last)
    (fn [a b] (var n 0) (for i 0 3 (if (and (< i a) (< ([1 2 3] i) b)) (++ n))) n)
    (fn [a b] (var x (< a b)) (for i 0 3 (if x (set x (< b i)) (set x i))) x)
    (fn [a b] (label out (for i 0 5 (if (= i a) (return out [:a i])) (if (> i b) (return out [:b i])))))]
  (check-same form ;(seq [a :in [0 1 2 3 1.5 "a" nil math/nan] b :in [0 1 2 4 "b" nil math/nan]] [a b])))

# What is certain about a slot does not outlast its changes by handwritten bytecode
(defn check-assembly [bytecode arglists &opt constants]
  (def results
    (seq [compile? :in [false true]]
      (def f (asm {:arity 2 :slotcount 8 :constants (or constants []) :bytecode bytecode}))
      (if compile? (codegen/compile f))
      (map (fn [args] (outcome f args)) arglists)))
  (assert (deep= ;results) (string/format "%q: %q" bytecode results)))
(def assembly-args [[@[1 2 3] 0.5] [@[1 2 3] 1] [@[1 2 3] nil] [[1 2 3] false] [{1 2} true]])
(check-assembly '[(ldi 2 1) (jmpif 1 2) (movn 2 1) (get 3 0 2) (ret 3)] assembly-args)
(check-assembly '[(ldi 2 1) (jmpif 1 2) (movf 1 2) (get 3 0 2) (ret 3)] assembly-args)
(check-assembly '[(ldt 2) (jmpif 1 2) (movn 2 1) (jmpif 2 2) (ret 0) (ret 2)] assembly-args)
(check-assembly '[(ldi 2 0) (ldi 3 3) (get 4 0 2) (addim 2 2 1) (lt 5 2 3) (jmpif 5 -3) (ret 5)] assembly-args)
(check-assembly '[(ldi 2 0) (ldi 3 3) (lt 5 2 3) (jmpif 5 2) (ret 5) (addim 2 2 1) (jmp -4)] assembly-args)
# Values that were already pushed belong to the next call that is not replaced
(check-assembly '[(push 1) (push 1) (ldc 2 0) (call 2 2) (ret 2)] assembly-args [[1 2 3]])
(check-assembly '[(jmpno 1 2) (push 1) (push 1) (ldc 2 0) (call 2 2) (ret 2)] assembly-args [[1 2 3]])
(check-assembly '[(ldi 3 1) (push 3) (ldc 2 0) (call 4 2) (jmpno 1 2) (push 1) (push 3) (ldc 2 0) (call 2 2) (ret 2)] assembly-args [[1 2 3]])
(check-assembly '[(ldi 3 1) (push 3) (push 3) (mktup 4) (push 3) (ldc 2 0) (call 2 2) (ret 2)] assembly-args [[1 2 3]])

# Values that registers have or do not have within loops
(check-assembly '[(ldi 2 0) (jmpno 1 2) (ldi 2 1) (get 3 0 2) (ret 3)] assembly-args)
(check-assembly '[(ldi 2 0) (ldi 3 3) (mulim 4 2 2) (movn 5 4) (ldn 4) (addim 4 2 1) (add 6 4 4) (addim 2 2 1) (lt 7 2 3) (jmpif 7 -7) (ret 5)]
                assembly-args)
(check-assembly '[(ldi 2 0) (ldi 3 3) (addim 4 2 7) (add 6 4 4) (get 5 0 4) (get 5 4 0) (ldi 4 1) (addim 2 2 1) (lt 7 2 3) (jmpif 7 -7) (ret 5)]
                assembly-args)
(check-assembly '[(ldi 2 0) (ldi 3 3) (addim 7 2 0) (movn 4 0) (get 5 4 2) (get 5 4 7) (get 5 4 2) (get 5 4 7) (get 6 4 2) (lt 4 2 3) (jmpif 4 2)
                  (ret 5) (get 5 4 2) (push 5) (addim 2 2 1) (lt 6 2 3) (jmpif 6 -14) (mktup 5) (ret 5)] assembly-args)

# The same once the functions that a loop calls are part of it
(def unset-variable (asm {:arity 2 :slotcount 5 :bytecode '[(eqim 3 1 1) (jmpno 3 2) (movn 2 0) (get 3 2 0) (get 4 2 1) (add 3 3 4) (get 4 2 2) (ret 4)]}))
(def unset-variable-quiet (asm {:arity 2 :slotcount 5 :bytecode '[(eqim 3 1 1) (jmpno 3 2) (movn 2 0) (get 3 2 0) (get 4 2 1) (get 3 2 1) (get 4 2 1) (ret 4)]}))
(each form
  ~[(fn [x y] (def out @[]) (for i 0 4 (array/push out (,unset-variable-quiet x i) (+ i 1))) out)
    (fn [x y] (def out @[]) (for i 0 4 (array/push out (,unset-variable x i) (+ i 1))) out)
    (fn [x y] (var last nil) (var n 0) (for i 0 4 (set last [last (,unset-variable-quiet x i)]) (+= n i)) last)
    (fn [x y] (var a x) (defn change [z] (set a z)) (var s 0) (for i 0 4 (+= s (a 0)) (+= s (a 1)) (+= s (a 2)) (+= s (a 0)) (if (= i 1) (change y) (change a))) [s a])
    (fn [x y] (var s 0) (defn at [z i] (z i)) (for i 0 3 (+= s (at x i)) (+= s (at x 0)) (+= s (x 0)) (+= s (at y i))) s)]
  (def [bytecode compiled] (pair form))
  (repeat 3000 (protect (compiled @[1 2 3] @[4 5 6])))
  (each args array-args
    (def results (seq [f :in [bytecode compiled]] (outcome-with-stack f args)))
    (assert (= ;results) (string/format "warm %q with %q: %q" form args results))))

# Calls that are replaced still respect the maximum size of the stack, also after it changes
(each form
  '[(fn [n] (def a (n 0)) (n a))
    (fn [n] (var x 0) (for i 0 3 (set x ([0 1 2] i)) (set x ([2 1 0] x))) x)
    (fn [n] (def a ([1 2 3] 0)) (fiber/setmaxstack (fiber/current) 1) (def b ([1 2 3] a)) [a b])
    (fn [n] (var x 0) (for i 0 3 (set x ([0 1 2] i)) (if (= i 1) (fiber/setmaxstack (fiber/current) 1))) x)]
  (def results
    (seq [f :in (pair form) size :range [1 60 1]]
      (def fib (fiber/new (fn [] (f @[0 1])) :e))
      (fiber/setmaxstack fib size)
      (def value (resume fib))
      [(fiber/status fib) value]))
  (assert (deep= (slice results 0 59) (slice results 59)) (string/format "%q" form)))

# Garbage is collected at the same time as without machine code
(each form
  '[(fn caller [weak n] (var last nil) (var i 0) (while (and (< i n) (pos? (length weak))) (set last [i weak i]) (++ i)) i)
    (fn caller [weak n] (var last nil) (var i 0) (while (and (< i n) (pos? (length weak))) (set last '[]) (set last [i]) (set last [i i i i i i i i i i i i]) (++ i)) i)
    (fn caller [weak n] (var last nil) (var i 0) (while (and (< i n) (pos? (length weak))) (set last (string i)) (++ i)) i)
    (fn caller [weak n] (var last @[]) (var i 0) (while (and (< i n) (pos? (length weak))) (array/push last i) (if (> (length last) 20) (set last @[])) (++ i)) i)
    (fn caller [weak n] (defn go [i last] (if (and (< i n) (pos? (length weak))) (go (+ i 1) (string i)) i)) (go 0 nil))
    (fn caller [weak n] (var last nil) (var i 0) (while (and (< i n) (pos? (length weak))) (set last (string "a")) (set last (string :abc)) (set last (string true)) (++ i)) i)
    (fn caller [weak n] (var last nil) (defn make [x] (fn [] x)) (var i 0) (while (and (< i n) (pos? (length weak))) (set last (make i)) (++ i)) i)
    (fn caller [weak n] (var last nil) (var i 0) (while (and (< i n) (pos? (length weak))) (set last @[]) (set last @[i i]) (set last @[i i i i i i i]) (++ i)) i)
    (fn caller [weak n] (var last nil) (var i 0) (while (and (< i n) (pos? (length weak))) (set last {:a i :b i}) (set last {:a 1 :b 2 :c i}) (++ i)) i)
    (fn caller [weak n] (var last nil) (var i 0) (while (and (< i n) (pos? (length weak))) (set last @{:a i}) (set last @{:a 1 :b 2 :c i}) (++ i)) i)]
  (def before (gcinterval))
  (def results
    (seq [f :in (pair form)]
      (f @{1 2} 2000)
      (gcsetinterval 100000)
      (gccollect)
      (def weak (table/weak-values 1))
      ((fn [] (put weak 1 @[1 2 3])))
      ((fn [& xs] (length xs)) 1 2 3 4 5 6 7 8 9 10 11 12 13 14 15 16)
      (def steps (f weak 200000))
      (gcsetinterval before)
      steps))
  (assert (< 100 (results 0) 200000) "garbage was collected")
  # What surrounds the loop allocates less when it is compiled as well
  (assert (< (math/abs (- ;results)) (* 0.02 (results 0))) (string/format "%n collected after %n" form results)))

# Loops without any other instruction that could collect garbage. Returning from the function could, too.
(each form
  '[(fn caller [weak n] (var last nil) (for i 0 n (set last (string i))) (length weak))
    (fn caller [weak n] (var last nil) (for i 0 n (set last (string :abc))) (length weak))
    (fn caller [weak n] (var last nil) (for i 0 n (set last (tuple/slice [i i] 0))) (length weak))]
  (each f (pair form)
    (f @{} 2000)
    (def before (gcinterval))
    (gcsetinterval 100000)
    (gccollect)
    (def weak (table/weak-values 1))
    ((fn [] (put weak 1 @[1 2 3])))
    ((fn [& xs] (length xs)) 1 2 3 4 5 6 7 8 9 10 11 12 13 14 15 16)
    (def left (f weak 100000))
    (gcsetinterval before)
    (assert (= 0 left) (string/format "garbage of %n" form))))

# Loops that only keep arrays in registers, whose contents move while the loop runs
(defn collect-each [f xs]
  (def out @[])
  (each x xs (array/push out (f x)))
  out)
(defn swap-each [f xs other]
  (var ys xs)
  (def out @[])
  (each x xs (array/push out (f x)) (array/push out (first ys)) (set ys other))
  out)
(each f [collect-each swap-each] (codegen/compile f))
(repeat 3
  (def growing @["a" "b"])
  (defn grow [x]
    (if (< (length growing) 300) (array/push growing (string x "c")))
    (gccollect)
    x)
  (assert (deep= growing (collect-each grow growing)) "array grows during the loop")
  (assert (= 300 (length growing)) "all of the new items")
  (def shrinking (range 100))
  (defn shrink [x] (array/pop shrinking) (array/trim shrinking) x)
  (assert (deep= (range 50) (collect-each shrink shrinking)) "array shrinks during the loop")
  (assert (deep= @[:a :a :b [1]] (swap-each identity @[:a :b] [[1]])) "variable changes to a tuple")
  (assert (deep= @[:a :a :b 7] (swap-each identity @[:a :b] {:x 7 0 7})) "variable changes to a struct")
  (assert (deep= @["a" "b"] (sort (collect-each identity {:x "a" :y "b"}))) "struct")
  (assert (deep= @[104 105] (collect-each identity "hi")) "string")
  (assert (deep= @[1 2] (collect-each identity (coro (yield 1) (yield 2)))) "fiber"))

# Calls remember where to go on after them. Everything that can happen until then has to be noticed.
(def after-call-forms
  '[(fn caller [f x n] (var s 0) (for i 0 n (+= s (f x i))) [s (f x n)])
    (fn caller [f x n] (def a (f x 1)) (def b (f x 2)) (def c (f x a)) [a b c n])
    (fn caller [f x n] (if (= n 0) (f x 0) (+ (f x n) (caller f x (- n 1)) (f x 1))))])
(defn- other-stack [x i]
  (+ (resume (coro (+ (yield 1) x i))) (length (string x i))))
(defn- raises [x i]
  (def [ok err] (protect (if (odd? i) (error i) (+ x i))))
  (if ok err (* 3 err)))
(defn- collects [x i]
  (def kept [x i])
  (gccollect)
  (+ ;kept))
(defn- deep [x i]
  (defn down [n] (if (= n 0) x (+ 1 (down (- n 1)))))
  (down (* 50 (+ 1 (mod i 4)))))
(defn- evaluates [x i]
  # The functions are garbage soon, and later ones can be at the same addresses
  (def f (codegen/compile (eval ~(fn [g y] (+ ,i (g y))))))
  (when (= 0 (mod i 5)) (gccollect))
  (f (codegen/compile (eval ~(fn [y] (* y ,(+ i 1))))) x))
(each form after-call-forms
  (def [expected actual] (pair form))
  (each callee [+ * - / < = other-stack raises collects deep evaluates (fn [& xs] (length xs))
                (fn [x &opt i] (default i 5) (- x i)) (fn [x &named k] x) math/pow max @{3 {0 1}}]
    (each f (if (function? callee) [callee (codegen/compile (asm (disasm callee)))] [callee])
      (def outcomes
        (seq [caller :in [expected actual]]
          (protect (caller f 3 12))))
      (def [a b] outcomes)
      (assert (= (a 0) (b 0)) (string/format "%n calls %n" form callee))
      (when (a 0) (assert (deep= (a 1) (b 1)) (string/format "%n calls %n: %n %n" form callee ;outcomes)))))
  # Functions that get a breakpoint while they wait for a call
  (loop [pc :range [0 (length ((disasm expected) :bytecode))]
         compile :in [identity codegen/compile]]
    (def results
      (seq [caller :in [(eval form) (codegen/compile (eval form))]]
        (var calls 0)
        (defn callee [x i]
          (when (= 3 (++ calls)) (debug/fbreak caller pc))
          (+ x i))
        (compile callee)
        (def fib (fiber/new (fn [] (def result (caller callee 3 4)) result) :yed))
        (def signals @[])
        (while (fiber/can-resume? fib)
          (def result (resume fib))
          (array/push signals (fiber/status fib))
          (when (= :dead (fiber/status fib)) (array/push signals result)))
        (debug/unfbreak caller pc)
        signals))
    (assert (deep= ;results) (string/format "breakpoint in %n at %d: %n" form pc results))))

# The caller is compiled again while calls wait to return to it
(let [caller (codegen/compile (eval '(fn caller [f n] (if (= n 0) 0 (+ (f n) (caller f (- n 1)) (f 1))))))
      small (codegen/compile (fn small [x] (* 2 x)))]
  (codegen/auto true)
  (repeat 40 (assert (= 10300 (caller small 100)) "compiled again"))
  (codegen/auto false))

# Loops that are written as tail calls
(each [form & calls]
  '[[(fn f [i acc] (if (= i 0) acc (f (- i 1) (+ acc i)))) [0 0] [1 5] [1000 0]]
    [(fn f [i a b c d] (if (= i 0) [a b c d] (f (- i 1) b c d a))) [0 1 2 3 4] [7 1 2 3 4]]
    [(fn f [i a] (if (= i 0) a (f (- i 1) (string a i)))) [30 ""]]
    [(fn f [i fs] (if (= i 0) (map |($) fs) (do (var k i) (f (- i 1) [;fs (fn [] (++ k))])))) [5 []]]
    [(fn f [] (if (< 20 (length (dyn :seen))) (length (dyn :seen)) (do (array/push (dyn :seen) 1) (f)))) []]
    [(fn f [i &opt acc] (default acc 7) (if (= i 0) acc (if (= i 5) (f (- i 1)) (f (- i 1) (+ acc i))))) [9] [9 1]]
    [(fn f [i & xs] (if (= i 0) xs (f (- i 1) i ;xs))) [5] [5 1 2]]
    [(fn f [i a] (if (= i 0) a (f (- i 1)))) [0 3] [4 3]]
    [(fn f [i a] (def g (if (= i 3) (fn [x y] [:other x y]) f)) (if (= i 0) a (g (- i 1) [a]))) [2 1] [6 1]]
    [(fn f [i a] (var x nil) (var y nil) (if (= i 2) (set x a)) (if (= i 1) (set y a))
       (if (= i 0) [x y a] (f (- i 1) [x y]))) [4 1]]]
  (def functions (pair form))
  (each arguments calls
    (def [a b] (seq [f :in functions] (setdyn :seen @[]) (protect (f ;arguments))))
    (assert (= (a 0) (b 0)) (string/format "%n with %n" form arguments))
    (if (a 0)
      (assert (deep= (a 1) (b 1)) (string/format "%n with %n: %n %n" form arguments a b))
      (assert (= (mask-addresses (string (a 1))) (mask-addresses (string (b 1)))) "same error"))))
(let [f (codegen/compile (eval '(fn f [i g] (if (= i 50) (debug/fbreak g 0)) (if (= i 0) :done (f (- i 1) g)))))
      fib (fiber/new (fn [] (def result (f 100 f)) result) :yed)]
  (resume fib)
  (assert (= :debug (fiber/status fib)) "breakpoint in a loop of tail calls")
  (debug/unfbreak f 0)
  (assert (= :done (resume fib)) "goes on after the breakpoint"))
(let [f (codegen/compile (eval '(fn f [i t] (def x (+ t i)) (if (= x 0) :done (f (- x 1) t)))))
      adder @{:+ (fn [t i] (if (= i 50) (debug/fbreak f 0)) i)}
      fib (fiber/new (fn [] (def result (f 100 adder)) result) :yed)]
  (resume fib)
  (assert (= :debug (fiber/status fib)) "breakpoint set by a method in a loop of tail calls")
  (assert (= 49 (get-in (debug/stack fib) [0 :slots 0])) "at the next call")
  (debug/unfbreak f 0)
  (assert (= :done (resume fib)) "goes on after the method"))
# A function that returns during a step, after which nothing else keeps it
(let [holder @[(codegen/compile (eval '(fn [x] (debug) (def y (tuple x x)) (length y))))]
      go (fn [] ((array/pop holder) 1))
      fib (fiber/new (fn [] (def n (go)) (repeat 3 (gccollect) (array/new-filled 100 n)) n) :yed)]
  (resume fib)
  (while (fiber/can-resume? fib) (debug/step fib))
  (assert (= [:dead 2] [(fiber/status fib) (fiber/last-value fib)]) "step out of a function"))
# C functions that set a breakpoint in their caller
(each form
  '[(fn caller [f g pc] (f g pc) (def x (f g pc)) [x pc])
    (fn caller [f g pc] (var n 0) (for i 0 3 (f g pc) (++ n)) n)]
  (loop [pc :range [0 (length ((disasm (eval form)) :bytecode))]]
    (def results
      (seq [caller :in (pair form)]
        (def fib (fiber/new (fn [] (def result (caller debug/fbreak caller pc)) result) :yed))
        (resume fib)
        (def status (fiber/status fib))
        (def at (if (= :debug status) (get-in (debug/stack fib) [0 :pc])))
        (debug/unfbreak caller pc)
        [status at]))
    (assert (deep= ;results) (string/format "%n sets a breakpoint at %d: %n" form pc results))))
(let [f (codegen/compile (eval '(fn f [i a] (if (= i 0) a (f (- i 1) [a])))))
      out @""]
  (trace f)
  (with-dyns [:err out] (f 5 1))
  (untrace f)
  (assert (= 6 (length (string/find-all "trace" out))) "trace of tail calls"))
# The closest instruction that sets the callee does not always run, and slots start as nil
(let [other (fn [& xs] [:other ;xs])
      sources [{:arity 2 :min-arity 2 :max-arity 2 :slotcount 5 :constants [other]
                :bytecode '[(ldc 2 0) (eqim 3 0 3) (jmpif 3 2) (lds 2) (eqim 3 0 0) (jmpif 3 4) (addim 4 0 -1) (push2 4 1) (tcall 2) (ret 1)]}
               {:arity 1 :min-arity 1 :max-arity 1 :slotcount 6
                :bytecode '[(lds 1) (eqim 2 0 0) (jmpif 2 7) (ldt 3) (ldt 4) (ldt 5) (addim 0 0 -1) (push 0)
                            (tcall 1) (push3 3 4 5) (mktup 2) (ret 2)]}]]
  (each source sources
    (def [f g] [(asm source) (codegen/compile (asm source))])
    (each arguments [[5 1] [2 1] [0 1]]
      (def arguments (tuple/slice arguments 0 (source :arity)))
      (assert (deep= (f ;arguments) (g ;arguments))
              (string/format "%n with %n: %n %n" source arguments (f ;arguments) (g ;arguments))))))
(let [f (codegen/compile (eval '(fn f [i weak] (string i "garbage") (if (= i 0) (length weak) (f (- i 1) weak)))))
      weak (table/weak-values 1)
      before (gcinterval)]
  (gcsetinterval 100000)
  ((fn [] (put weak 1 @[1 2 3])))
  ((fn [& xs] (length xs)) 1 2 3 4 5 6 7 8 9 10 11 12 13 14 15 16)
  (assert (= 0 (f 100000 weak)) "garbage of tail calls")
  (gcsetinterval before))

# Remainders with every kind of operand, in loops and outside of them
(def numbers [0 -0 1 -1 2 7 -7 7.5 -7.5 1e9 -1e9 0x7FFFFFFF -0x80000000 4294967296 1e15 1e300 math/inf (- math/inf) math/nan])
(defn- bits [x] (if (number? x) [(string x) (if (= x 0) (/ 1 x))] x))
(each divisor [0 1 -1 2 -2 3 7 10 97 0.5 -2.5 65536 0x7FFFFFFF -0x80000000 1e10]
  (each form [~(fn [x] (% x ,divisor)) ~(fn [x] (% ,divisor x)) ~(fn [x] (def y ,divisor) (% x y))
              ~(fn [x] (var r nil) (for i 0 2 (set r (% x ,divisor))) r)
              ~(fn [x] (var r 0) (for i 0 9 (set r (+ (* 10 r) (% i ,divisor)))) (% r x))]
    (def [f g] (pair form))
    (each x numbers
      (assert (deep= (bits (f x)) (bits (g x))) (string/format "%n of %n: %n %n" form x (f x) (g x))))))

# Comparisons with constants, whose bits can differ although they are equal
(each constant [0 -0 1 -1 0.5 math/nan 1e300 :a "a" nil true false]
  (each form [~(fn [x] (= x ,constant)) ~(fn [x] (not= x ,constant)) ~(fn [x] (if (= x ,constant) 1 2))
              ~(fn [x] (if (not= ,constant x) 1 2))]
    (def [f g] (pair form))
    (each x [;numbers :a "a" (string/slice "xa" 1) nil true false @"" [] 'a]
      (assert (= (f x) (g x)) (string/format "%n of %n" form x)))))

# Any number of arguments, some of which are only known to be there at runtime
(each form
  '[(fn [f a b c] [(f) (f a) (f a b) (f a b c) (f a b c a) (f a b c a b) (f a b c a b c) (f a b c a b c a)])
    (fn [f a b c] [(f ;[]) (f ;[a]) (f a ;[b c]) (f ;[a b] c) (f a ;[b] c ;[] b a) (f a b c ;[a b] a b c)])
    (fn [f a b c] (f a (f b c) (f a (f b) c (f)) b (if a (f c b) (f c)) c (f a b c a)))]
  (def [f g] (pair form))
  (each arguments [[1 2 3] [nil false true] [:a "b" [3]]]
    (each callee [tuple (fn [& xs] xs) (codegen/compile (fn [& xs] xs))
                  (codegen/compile (fn [&opt a b c d e f g h] [a b c d e f g h]))]
      (assert (deep= (f callee ;arguments) (g callee ;arguments)) (string/format "%n with %n" form arguments)))))

(end-suite)
