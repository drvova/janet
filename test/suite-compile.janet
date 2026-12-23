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

(setdyn *optimize* 1)

# Regression Test
# 0378ba78
(assert (= 1 (((compile '(fn [] 1) @{})))) "regression test")

# Fix a compiler bug in the do special form
# 3e1e2585
(defn myfun [x]
  (var a 10)
  (set a (do
         (def _y x)
         (if x 8 9))))

(assert (= (myfun true) 8) "check do form regression")
(assert (= (myfun false) 9) "check do form regression")

# Check x:digits: works as symbol and not a hex number
# 5baf70f4
(def x1 100)
(assert (= x1 100) "x1 as symbol")
(def X1 100)
(assert (= X1 100) "X1 as symbol")

# Edge case should cause old compilers to fail due to
# if statement optimization
# 17283241
(setdyn *lint-warn* :relaxed)
(var var-a 1)
(var var-b (if false 2 (string "hello")))
(setdyn *lint-warn* nil)

(assert (= var-b "hello") "regression 1")

# d28925fda
(assert (= (string '()) (string [])) "empty bracket tuple literal")

# Bracket tuple issue
# 340a6c4
(let [do 3]
  (assert (= [3 1 2 3] [do 1 2 3]) "bracket tuples are never special forms"))
(assert (= ~(,defn 1 2 3) [defn 1 2 3]) "bracket tuples are never macros")
(assert (= ~(,+ 1 2 3) [+ 1 2 3]) "bracket tuples are never function calls")

# Crash issue #1174 - bad debug info
# e97299f
(defn crash []
  (debug/stack (fiber/current)))
(do
  (math/random)
  (defn foo [_]
    (crash)
    1)
  (foo 0)
  10)

# Issue #1699 - fuzz case with bad def
(def result
  (compile '(defn sum3
              "Solve the 3SUM problem in O(n^2) time."
              [s]
              (def)tab @{})))
(assert (get result :error) "bad sum3 fuzz issue valgrind")

# Issue #1700
(def result1
  (compile
    '(defn fuzz-case-1
      [start end &]
      (if end
        (if e start (lazy-range (+ 1 start) end)))
      1)))
(assert (get result1 :error) "fuzz case issue #1700")

# Issue #1702 - fuzz case with upvalues
(def result2
  (compile
  '(each item [1 2 3]
    # Generate a lot of upvalues (more than 224)
    (def ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;out-buf @"")
    (with-dyns [:out out-buf] 1))))
(assert result2 "bad upvalues fuzz case")

# Named argument linting
# Enhancement for #1654

(defn fnamed [&named x y z] [x y z])
(defn fkeys [&keys ks] ks)
(defn fnamed2 [_a _b _c &named x y z] [x y z])
(defn fkeys2 [_a _b _c &keys ks] ks)
(defn fnamed3 [{:x x} &named a b c] [x a b c])
(defn fnamed4 [_y &opt _z &named a b c] [a b c])
(defn fnamed5 [&opt _z &named a b c] [a b c])
(defn g [x &opt y &named z] [x y z])

(defn check-good-compile
  [code msg]
  (each opt [0 1 2 3]
    (setdyn *optimize* opt)
    (def lints @[])
    (def result4 (compile code (curenv) "suite-compile.janet" lints))
    (assert (and (function? result4) (empty? lints)) (string msg " optimization " opt))))

(defn check-bad-compile
  [code msg]
  (each opt [0 1 2 3]
    (setdyn *optimize* opt)
    (def lints @[])
    (def result4 (compile code (curenv) "suite-compile.janet" lints))
    (assert (not (and (function? result4) (empty? lints))) (string msg " optimization " opt))))

(defn check-lint-compile
  [code msg]
  (each opt [0 1 2 3]
    (setdyn *optimize* opt)
    (def lints @[])
    (def result4 (compile code (curenv) "suite-compile.janet" lints))
    (assert (and (function? result4) (next lints)) (string msg " optimization " opt))))

(check-good-compile '(fnamed) "named no args")
(check-good-compile '(fnamed :x 1 :y 2 :z 3) "named full args")
(check-lint-compile '(fnamed :x) "named odd args")
(check-lint-compile '(fnamed :w 0) "named wrong key args")
(check-good-compile '(fkeys :a 1) "keys even args")
(check-lint-compile '(fkeys :a 1 :b) "keys odd args")
(check-good-compile '(fnamed2 nil nil nil) "named 2 no args")
(check-good-compile '(fnamed2 nil nil nil :x 1 :y 2 :z 3) "named 2 full args")
(check-lint-compile '(fnamed2 nil nil nil :x) "named 2 odd args")
(check-lint-compile '(fnamed2 nil nil nil :w 0) "named 2 wrong key args")
(check-good-compile '(fkeys2 nil nil nil :a 1) "keys 2 even args")
(check-lint-compile '(fkeys2 nil nil nil :a 1 :b) "keys 2 odd args")
(check-good-compile '(fnamed3 {:x 1} :a 1 :b 2 :c 3) "named 3 good")
(check-lint-compile '(fnamed3 {:x 1} :a 1 :b 2 :d 3) "named 3 lint")
(check-good-compile '(fnamed4 10 20 :a 1 :b 2 :c 3) "named 4 good")
(check-lint-compile '(fnamed4 10 20 :a 1 :b 2 :d 3) "named 4 lint")
(check-good-compile '(fnamed5 10 :a 1 :b 2 :c 3) "named 5 good")
(check-lint-compile '(fnamed5 10 :a 1 :b 2 :d 3) "named 5 lint")
(check-good-compile '(g 1) "g good 1")
(check-good-compile '(g 1 2) "g good 2")
(check-good-compile '(g 1 2 :z 10) "g good 3")
(check-lint-compile '(g 1 2 :z) "g lint 1")
(check-lint-compile '(g 1 2 :z 4 5) "g lint 2")

# Variable shadowing linting
(def outer1 "a")
(check-lint-compile '(def outer1 "b") "shadow global-to-global")
(check-lint-compile '(let [outer1 "b"] outer1) "shadow local-to-global")
(check-lint-compile '(do (def x "b") (def x "c")) "shadow local-to-local")

(check-lint-compile '(def [xxx [xxx yyy]] [1 [2 3]]) "shadow global-to-global one form")

# Fuzz issue - odd keys
(defn f [x &keys ks] [x ks])
(check-lint-compile
  '(f 1
      = = = = = = = = = =
      = = = = = = = = = =
      = = = = = = = = = =
      = = = = = = = = = =
      = = =)
  "odd keys")

# Test for any issues with valgrind/asan
(setdyn *lint-warn* :relaxed)
(assert-no-error
  "odd keys runtime"
    (f 1
       = = = = = = = = = =
       = = = = = = = = = =
       = = = = = = = = = =
       = = = = = = = = = =
       = = =))
(setdyn *lint-warn* nil)

# Handle bad eachp
(check-good-compile '(eachp () 5) "good compile eachp 1")
(check-good-compile '(do (def [] [1]) nil) "def with empty tuple binding 1")
(check-good-compile '(do (def x (def [] [1])) x) "def with empty tuple binding 2")

# Optimization edge cases
(check-lint-compile '|(when-with [_ nil] (print $200)) "dead code + upvalues 1")
(check-lint-compile '|(when-with [_ nil] (print $255)) "dead code + upvalues 2")

# Fuzz check
(check-bad-compile '(->'(--)|x /(--)(-)(--)(--)(-)(--)(--)(-)(--)(--)(--)(-)(--)(--)(-)|x) "fuzz case 1")
(check-bad-compile '(->|* /(--)(--)/(--)(--)-=(--)(--)-=(--)(--)-=) "fuzz case 2")

# Jump target overflow check
(check-good-compile ~|(< ,;(seq [_ :range [0 11000]] 2)) "jump target overflow")

# get-in with a literal path is compiled to a lookup for each key
(defn- opcodes [compiled] (map first ((disasm compiled) :bytecode)))
(assert (deep= '@[get get ret] (opcodes (fn [x a b] (get-in x [a b])))) "get-in without a call")
(assert (index-of 'tcall (opcodes (fn [x p] (get-in x p)))) "get-in with a path that is not literal")
(def nested {:a @[10 {:b "xy" :c false}] :n nil})
(assert (= 10 (get-in nested [:a 0])) "get-in 1")
(assert (= (chr "y") (get-in nested [:a 1 :b 1])) "get-in 2")
(assert (= nil (get-in nested [:a 5 :b 1])) "get-in 3")
(assert (= :none (get-in nested [:a 5 :b 1] :none)) "get-in 4")
(assert (= false (get-in nested [:a 1 :c] :none)) "get-in 5")
(assert (= :none (get-in nil [:a] :none)) "get-in 6")
(assert (= nested (get-in nested [] :none)) "get-in 7")
(assert (= :none (get-in nil [] :none)) "get-in 8")
(assert (= nil (get-in 5 [:a :b])) "get-in 9")
(assert (= 10 (get-in nested [;[:a 0]] :none)) "get-in with splice in path")
(assert (= 10 (get-in ;[nested [:a 0]])) "get-in with splice")
(assert (= :none (get-in nested [:a 7] ;[:none])) "get-in with spliced default")
(assert-error "too many arguments" (get-in nested [:a] ;[1 2]))
(assert-error "spliced path is too long" (get-in ;[nested [:a] 1] [2]))
(each path [[:a 0] @[:a 0] {:x :a} "" (fiber/new (fn [] (yield :a) (yield 0)))]
  (def expected (case (type path) :struct (nested :a) :string nested 10))
  (assert (= expected (get-in nested path)) (string "get-in with path of type " (type path))))
(def unused-path (fiber/new (fn [] (yield :b) (yield 0) (yield 1))))
(assert (= nil (get-in nested unused-path)) "get-in with missing value")
(assert (= 0 (fiber/last-value unused-path)) "path is not read after a missing value")
(def false-path [:a 1 :c])
(assert (= false (get-in nested false-path :none)) "get-in with path to false")
(assert (= 10 (get-in nested (tuple :a 0) :none)) "get-in with call as path")
(assert (table? (compile '(get-in {} [:a] 1 2))) "get-in with too many arguments")
(def number-as-path 5)
(assert-error "path without next method" (get-in nested number-as-path))
(let [order @[]
      note (fn [x] (array/push order x) x)]
  (assert (= 10 (get-in (note nested) [(note :a) (note 0)] (note :none))) "get-in with calls")
  (assert (deep= @[nested :a 0 :none] order) "get-in order"))

# Variables in the path are read before the default value is evaluated
(defn- change-in-default [x]
  (var i 0)
  (def found (get-in x [i 0] (do (++ i) :none)))
  [found i])
(assert (deep= [5 1] (change-in-default [[5] [6]])) "variable in path")
(defn- captured-in-default [x]
  (var i 0)
  (def next-index (fn [] (++ i) :none))
  (def found (get-in x [i i] (next-index)))
  [found i])
(assert (deep= [5 1] (captured-in-default [[5 6] [7 8]])) "captured variable in path")
(var top-index 0)
(assert (= 5 (get-in [[5] [6]] [top-index 0] (++ top-index))) "variable of the top level in path")

# The result can be stored to a variable of the call
(defn- target-in-call [x]
  (var i 1)
  (var d :none)
  (set i (get-in x [i i]))
  (set d (get-in x [7 0] d))
  [i d])
(assert (deep= [4 :none] (target-in-call [[1 2] [3 4]])) "target is used in call")
(defn- target-is-x [x] (var y x) (set y (get-in y [1 0] y)) y)
(assert (= 3 (target-is-x [1 [3]])) "target is the data")
(assert (deep= [1 []] (target-is-x [1 []])) "target is the data and default")

# Functions with many instructions, blocks, slots, constants and closures. The bitsets of the
# optimizer can be on the stack or not.
(defn- branches [n]
  (eval ~(fn [x] (var y 0) ,;(seq [i :range [0 n]] ~(if (= x ,i) (set y ,(* 3 i)) (++ y))) y)))
(each n [1 30 31 32 33 500 1100]
  (def chain (branches n))
  (assert (= n (chain -1)) (string n " branches, none taken"))
  (assert (= (+ (* 3 (dec n))) (chain (dec n))) (string n " branches, last one taken")))
(defn- locals [n]
  (def names (seq [i :range [0 n]] (symbol "v" i)))
  (eval ~(fn [x] ,;(seq [i :range [0 n]] ~(def ,(names i) (+ x ,i))) (if x [,;names]) (+ ,;names))))
(each n [2 31 32 33 200 300 1100]
  (assert (= (/ (* n (dec n)) 2) ((locals n) 0)) (string n " local variables")))
(defn- constants [n]
  (eval ~(fn [] [,;(seq [i :range [0 n]] (string "constant " i))])))
(defn- closures [n]
  (eval ~(fn [] (if nil (fn [] :unused)) [,;(seq [i :range [0 n]] ~(fn [] ,i))])))
(each n [1 32 33 1023 1024 1025 1100]
  (assert (deep= (tuple ;(seq [i :range [0 n]] (string "constant " i))) ((constants n))) (string n " constants")))
(each n [1 32 33 255]
  (assert (deep= (range n) (map |($) ((closures n)))) (string n " closures")))

# Keywords with a meaning for the compiler
(def keyword-env (make-env))
(defn- run-form [form] ((compile form keyword-env "source")))
(defn- entry-keys [name] (sorted (keys (keyword-env name))))
(defn- lint-messages [form]
  (def messages @[])
  (compile form keyword-env "source" messages)
  (map |[($ 0) ($ 3)] messages))
(run-form '(def old :deprecated "text" 1))
(run-form '(def older {:deprecated :strict} 1))
(run-form '(var changing 5))
(run-form '(defmacro form-and-lints [& _] [tuple ~',(dyn *macro-form*) (type (dyn *macro-lints*))]))
(assert (deep= @[:deprecated :doc :source-map :value] (entry-keys 'old)) "keys of def")
(assert (= "text" ((keyword-env 'old) :doc)) "doc of def")
(assert (deep= @[:ref :source-map] (entry-keys 'changing)) "keys of var")
(assert (deep= @[5] ((keyword-env 'changing) :ref)) "ref of var")
(assert (deep= @[:doc :macro :source-map :value] (entry-keys 'form-and-lints)) "keys of macro")
(assert (deep= ['(form-and-lints 7) :nil] (run-form '(form-and-lints 7))) "macro form without lints")
(assert (deep= @[[:normal "old is deprecated"]] (lint-messages 'old)) "deprecated")
(assert (deep= @[[:strict "older is deprecated"]] (lint-messages 'older)) "strictly deprecated")
(assert (deep= @[[:strict "binding x is unused"]] (lint-messages '(fn [] (def x 1) nil))) "unused")
(assert (deep= @[] (lint-messages '(fn [] (def x :unused 1) nil))) "marked as unused")
(assert (deep= @[] (lint-messages '(fn [] (var x :unused 1) nil))) "variable marked as unused")
(assert (deep= @[[:strict "binding x is shadowing a binding"]] (lint-messages '(fn [x] (def x (+ x 1)) x))) "shadowing")
(assert (deep= @[] (lint-messages '(fn [x] (def x :shadow (+ x 1)) x))) "marked as shadowing")
(assert (deep= @[[:normal "macro tag is ignored in inner scopes"]] (lint-messages '(fn [] (def x :macro 1) x))) "macro tag")
(defn- instruction-count [level]
  (put keyword-env :optimize level)
  (length (disasm (compile '(do (def x 1) (def y (+ x 2)) (+ y 3)) keyword-env "source") :bytecode)))
(assert (< (instruction-count 1) (instruction-count 0)) "level of optimization")
(put keyword-env :optimize nil)
(put keyword-env :redef true)
(run-form '(def replaced 1))
(run-form '(defn get-replaced [] replaced))
(run-form '(def replaced 2))
(assert (deep= @[:redef :ref :source-map] (entry-keys 'replaced)) "keys of def that can change")
(assert (= 2 (run-form '(get-replaced))) "function uses the new definition")

(end-suite)
