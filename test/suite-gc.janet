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

# Arrays that change their size, compared to tuples. Contents move once there are enough.
(def rng (math/rng 7))
(defn random [n] (math/rng-int rng n))
(defn slice [xs from &opt to] (tuple/slice xs from to))
(def arrays (seq [_ :range [0 60]] @[]))
(def models (array/new-filled 60 []))
(for step 0 20000
  (def i (random 60))
  (def xs (arrays i))
  (def model (models i))
  (def n (length model))
  (put models i
       (case (random 13)
         0 (do (array/push xs step [step]) [;model step [step]])
         1 (do (array/pop xs) (slice model 0 (max 0 (- n 1))))
         2 (do (array/trim xs) model)
         3 (do (array/ensure xs (+ 1 (random 24)) (+ 1 (random 3))) model)
         4 (let [at (random (+ n 1))] (array/insert xs at :a step) [;(slice model 0 at) :a step ;(slice model at)])
         5 (let [at (random (+ n 1)) k (random 5)] (array/remove xs at k) [;(slice model 0 at) ;(slice model (min n (+ at k)))])
         6 (if (< n 20) (do (array/concat xs xs [step]) [;model ;model step]) (do (array/clear xs) []))
         7 (do (array/fill xs step) (tuple ;(map (fn [_] step) model)))
         8 (let [k (random 30)] (if (> k n) (put xs k k)) (if (> k n) [;model ;(array/new-filled (- k n)) k] model))
         9 (do (put arrays i (array/slice xs)) model)
         10 (do (put arrays i (array/new (random 20))) [])
         11 (do (put arrays i (unmarshal (marshal xs))) model)
         12 (do (put arrays i (array ;model)) model)))
  (if (zero? (% step 500)) (gccollect))
  (unless (= (tuple ;(arrays i)) (models i))
    (assert false (string/format "array %q, expected %q" (arrays i) (models i)))
    (break)))
(assert (all = (map tuple/slice arrays) models) "arrays that change their size")

# Tables that change their size, compared to arrays with the value of each key
# Weak tables can lose keys that are copied by unmarshal, which these are not
(def table-keys (tuple ;(range 8) ;(map |(keyword "key" $) (range 10)) true math/pi))
(def key-count (length table-keys))
(def tables (seq [_ :range [0 60]] @{}))
(def table-models (seq [_ :range [0 60]] (array/new-filled key-count)))
(defn same-table? [t model]
  (and (= (length t) (count |(not (nil? $)) model))
       (all (fn [k v] (= v (in t k))) table-keys model)
       (all (fn [k] (not (nil? (in t k)))) (keys t))))
(for step 0 40000
  (def i (random 60))
  (def t (tables i))
  (def model (table-models i))
  (def k (random key-count))
  (case (random 16)
    0 (do (table/clear t) (array/fill model nil))
    1 (put tables i (table/clone t))
    2 (put tables i (merge-into ((in [table/weak table/weak-keys table/weak-values table/new] (random 4)) (random 12)) t))
    3 (put tables i (unmarshal (marshal t)))
    4 (put tables i (merge-into @{} (table/to-struct t)))
    5 (let [j (random 60)]
        (merge-into t (tables j))
        (eachp [k v] (table-models j) (unless (nil? v) (put model k v))))
    6 (put tables i (table/proto-flatten t))
    7 (each k (range k) (put t (table-keys k) nil) (put model k nil))
    8 (do (put t (table-keys k) nil) (put model k nil))
    9 (do (put t (table-keys k) nil) (put model k nil))
    (do (put t (table-keys k) step) (put model k step)))
  (if (zero? (% step 500)) (gccollect))
  (unless (same-table? (tables i) (table-models i))
    (assert false (string/format "table %q, expected %q" (tables i) (table-models i)))
    (break)))
(assert (all same-table? tables table-models) "tables that change their size")
(for size 0 40
  (def content (tabseq [i :range [0 size]] i (string i)))
  (def literal (eval ~(table ,;(mapcat |[$ (string $)] (range size)))))
  (gccollect)
  (assert (all |(deep= content $) [literal (table/clone content) (merge content)]) (string "table with " size " entries")))

# Variables of closures after the function has returned
(defn make-counter [size start]
  (def params (seq [i :range [0 size]] (symbol "v" i)))
  (def bindings (mapcat |[(params $) (+ start $)] (range size)))
  ((eval ~(fn [] (var total 0) (let ,(tuple/brackets ;bindings) (fn [] (+= total (+ 0 ,;params)))))) ))
(def counters (seq [size :range [0 40] _ :range [0 5]] [size (make-counter size size)]))
(for round 1 5
  (gccollect)
  (each [size counter] counters
    (assert (= (counter) (* round (+ (* size size) (/ (* size (- size 1)) 2)))) (string "closure with " size " variables"))))
(let [copies (map (fn [[size counter]] (unmarshal (marshal counter))) counters)]
  (gccollect)
  (assert (all (fn [[_ counter] copy] (= (counter) (copy))) counters copies) "copies of closures"))

# Every thread has its own memory
(when (dyn 'ev/thread)
  (def results (ev/thread-chan 4))
  (repeat 4
    (ev/spawn-thread
      (def live (seq [i :range [0 20000] :when (zero? (% i 9))] [i (string i)]))
      (gccollect)
      (ev/give results (all |(= ($ 1) (string ($ 0))) live))))
  (repeat 4 (assert (ev/take results) "objects of a thread")))

# The names of types are not collected, even if nothing else uses them
(when-let [malloc (dyn 'ffi/malloc)]
  (def pointer ((malloc :value) 8))
  (each f [type (fn [x] (type x))]
    (gccollect)
    (repeat 100 (keyword "type-name" (gensym)))
    (assert (= (string (f pointer)) (string "poi" "nter")) "name of a type after a collection"))
  (((dyn 'ffi/free) :value) pointer))

# Collections skip the core library, except for what has changed. Each value that is only
# referred to by the core library after a change has to survive.
(def compiled? (codegen/supported?))
(defn churn []
  (gccollect)
  (def garbage @[])
  (for i 0 2000
    (array/push garbage @[i i i] @{i i} (string "garbage " i) [i i] (fn [] i)))
  (gccollect))
(defn contents [n] @{:n n :text (string "text " n) :items @[n [n (string n)]]})
(def tracked (table/weak-values 16))
(defn fresh [n] (put tracked n (contents n)) (tracked n))
(defn check [value n message]
  (assert (= value (tracked n)) (string message " is not marked"))
  (assert (deep= (contents n) value) message))

# Values are made in functions that return nil, so that no slot refers to them later.
# Runs a function as it is, and as machine code
(defn each-way [make f]
  (f (make) "")
  (when compiled?
    (f (codegen/compile (make)) " in machine code")))

# Entries of the root environment that existed from the start
(defn core-table [name] (get root-env name))

(each-way (fn [] (fn [t k v] (put t k v) nil))
  (fn [change how]
    (def entry (core-table (if (empty? how) 'map 'juxt)))
    (def original (table/clone entry))
    (churn)
    ((fn [] (change entry :gc-new (fresh 1)) nil))
    (churn)
    (check (entry :gc-new) 1 (string "new key" how))
    ((fn [] (change entry :gc-new (fresh 2)) nil))
    (churn)
    (check (entry :gc-new) 2 (string "second change" how))
    ((fn [] (change entry (string "gc-key" how) (fresh 3)) nil))
    (churn)
    (check (get entry (string "gc-key" how)) 3 (string "new string key" how))
    (change entry :gc-new nil)
    (change entry (string "gc-key" how) nil)
    (churn)
    (assert (deep= original entry) (string "removed keys" how))))

# The first change replaces a value
(each-way (fn [] (fn [t v] (put t :doc v) nil))
  (fn [change how]
    (each name (if (empty? how) '[filter keep find-index] '[reduce mapcat take])
      (def entry (core-table name))
      (def text (entry :doc))
      ((fn [] (change entry (fresh 4)) nil))
      (churn)
      (check (entry :doc) 4 (string "replaced value of " name how))
      (put entry :doc text))))

# Other ways to change a table
(def with-proto (core-table 'keys))
(table/setproto with-proto (fresh 5))
(churn)
(check (table/getproto with-proto) 5 "prototype")
(table/setproto with-proto nil)
(def cleared (core-table 'values))
(def original (table/clone cleared))
(table/clear cleared)
(churn)
(assert (empty? cleared) "cleared")
(merge-into cleared original {:more (fresh 6)})
(churn)
(check (cleared :more) 6 "merged")
(put cleared :more nil)
(assert (deep= original cleared) "merged again")
(def updated (core-table 'pairs))
(update updated :gc-update (fn [_] (fresh 7)))
(churn)
(check (updated :gc-update) 7 "update")
(put updated :gc-update nil)

# The root environment itself
(put root-env 'gc-definition @{:value (fresh 8)})
(churn)
(check (get-in root-env ['gc-definition :value]) 8 "definition")
(put root-env 'gc-definition nil)
(put module/cache "gc-module" @{'x @{:value (fresh 9)}})
(churn)
(check (get-in module/cache ["gc-module" 'x :value]) 9 "module")
(put module/cache "gc-module" nil)

# Arrays can change at any time
((fn [] (array/push module/paths (fresh 11)) nil))
(churn)
(check (last module/paths) 11 "array")
(array/pop module/paths)

# What a change removed is garbage, but not the block itself
(def weak (table/weak-values 1))
((fn [] (def x (fresh 10)) (put weak 1 x) (put (core-table 'map) :gc-weak x)))
(churn)
(check (weak 1) 10 "only the core library refers to it")
(put (core-table 'map) :gc-weak nil)
(churn)
(assert (nil? (weak 1)) "removed from the core library")
(put weak 1 map)
(churn)
(assert (= map (weak 1)) "function of the core library in a weak table")

# Changing many blocks at once
(def bindings (seq [[name binding] :pairs root-env :when (and (symbol? name) (table? binding))] binding))
(assert (< 500 (length bindings)) "number of bindings")
(eachp [i binding] bindings (put binding :gc-many (string "many " i)))
(churn)
(assert (all identity (seq [[i binding] :pairs bindings] (= (string "many " i) (binding :gc-many)))) "many changes")
(each binding bindings (put binding :gc-many nil))
(churn)

# Machine code of functions in the core library remembers which functions they call
(when compiled?
  (for round 0 3
    ((fn []
       (def f (eval ~(fn [x] (+ x ,round))))
       (def g (eval ~(fn [a b] (+ a b ,round))))
       (def [map reduce] [(codegen/compile map) (codegen/compile reduce)])
       (assert (= (sum (range round (+ round 3000))) (sum (map f (range 3000)))) "map")
       (assert (= (+ (* round 3000) 4498500) (reduce g 0 (range 3000))) "reduce")))
    (churn))
  (assert (deep= @[2 3 4] (map inc [1 2 3])) "map after its callees are gone"))

# Breakpoints find functions of the core library
(def {:source source :sourcemap sourcemap} (disasm map))
(def [line column] (first sourcemap))
(debug/break source line column)
(def fiber (fiber/new (fn [] (map inc [1 2 3])) :d))
(resume fiber)
(assert (= :debug (fiber/status fiber)) "breakpoint")
(debug/unbreak source line column)
(assert (deep= @[2 3 4] (resume fiber)) "after the breakpoint")

# Stacks of fibers with other sizes are not used for new fibers
(defn spoil [size]
  (repeat 200
    (def small (unmarshal (marshal (fiber/new (fn [] 1)) make-image-dict) load-image-dict))
    (assert (= 1 (resume small)) "unmarshalled fiber"))
  (def fill (eval ~(fn [x] (fn [] [,;(seq [i :range [0 size]] ~(+ x ,i))]))))
  (gccollect)
  (def fibers (seq [i :range [0 300]] (fiber/new (fill i))))
  (eachp [i f] fibers (assert (= (tuple ;(range i (+ i size))) (resume f)) "values in a new fiber")))
(spoil 20)
(spoil 45)

(end-suite)
