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

# Objects of all sizes keep their contents while others around them are collected
(defn make-objects [size i]
  (def items (seq [j :range [0 size]] (+ i j)))
  [(tuple/slice items)
   (struct ;(mapcat |[$ (* 2 $)] items))
   (table ;(mapcat |[$ (* 2 $)] items))
   (array/slice items)
   (string/repeat (string/from-bytes (+ 65 (% i 26))) size)
   (buffer/new-filled size (% i 256))
   (keyword "gc-" size "-" i)
   (fn [] (+ size i))])
(defn check-objects [size i [t s table-value a text b k f]]
  (def items (seq [j :range [0 size]] (+ i j)))
  (and (= t (tuple/slice items))
       (= size (length s) (length table-value))
       (all |(= (* 2 $) (s $) (table-value $)) items)
       (deep= a items)
       (= text (string/repeat (string/from-bytes (+ 65 (% i 26))) size))
       (deep= b (buffer/new-filled size (% i 256)))
       (= k (keyword "gc-" size "-" i))
       (= (f) (+ size i))))
(def kept @[])
(each size [0 1 2 3 4 5 6 7 8 13 14 15 16 17 30 60 120 126 130 1 5 3 0 9 2]
  (for i 0 300
    (def objects (make-objects size i))
    (if (zero? (% i 23)) (array/push kept [size i objects])))
  (gccollect)
  (assert (all |(check-objects ;$) kept) (string "objects after a collection at size " size))
  # Objects that are dropped later leave holes between others
  (if (> (length kept) 120)
    (each i (range 60) (put kept i (array/pop kept)))))

# After many are dropped at once, the rest stay valid while memory is used again
(repeat 3
  (var spike (seq [i :range [0 200000]] [i (string "spike" i)]))
  (def survivors (seq [i :range [0 200000 997]] (spike i)))
  (set spike nil)
  (repeat 3 (gccollect))
  (def others (seq [i :range [0 100000]] [i (string "other" i)]))
  (assert (all |(= ($ 1) (string "spike" ($ 0))) survivors) "survivors of many objects")
  (assert (all |(= ($ 1) (string "other" ($ 0))) others) "objects in reused memory"))

# Weak containers
(let [weak-table (table/weak-values 10)
      weak-array (array/weak 10)
      strong @[]]
  (for i 0 2000
    (def value @[i])
    (put weak-table i value)
    (array/push weak-array value)
    (if (zero? (% i 100)) (array/push strong value)))
  (gccollect)
  (def others (seq [i :range [0 5000]] @[(- i)]))
  # Unused stack slots can keep a few more alive
  (assert (<= 20 (length weak-table) 25) "weak table entries")
  (assert (<= 20 (count identity weak-array) 25) "weak array items")
  (assert (all |(= $ (weak-table ($ 0)) (weak-array ($ 0))) strong) "weak references to live objects")
  (assert (= 5000 (length others)) "others"))
(do
  (var older (seq [_ :range [0 100]] (table/weak-keys 1)))
  (def newer (seq [i :range [0 100]] (put (table/weak-values 1) i older)))
  (set older nil)
  (eachp [i t] newer (put t i newer))
  (repeat 3
    (gccollect)
    (def others (seq [i :range [0 1000]] (put (table/weak-values 1) i newer)))
    (assert (every? (seq [[i t] :pairs newer] (= newer (t i)))) "weak tables after older ones are gone")
    (assert (every? (seq [[i t] :pairs others] (= newer (t i)))) "weak tables in reused memory")))

# Every thread has its own memory
(when (dyn 'ev/thread)
  (def results (ev/thread-chan 4))
  (repeat 4
    (ev/spawn-thread
      (def live (seq [i :range [0 20000] :when (zero? (% i 9))] [i (string i)]))
      (gccollect)
      (ev/give results (all |(= ($ 1) (string ($ 0))) live))))
  (repeat 4 (assert (ev/take results) "objects of a thread")))

(end-suite)
