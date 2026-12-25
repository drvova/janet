# Data structures, patterns, and values from the top level

(import ./modules/shapes :as shapes)
(var runs 0)
(def cache @{:made "while compiling"})
(def grammar (peg/compile ~{:main (some (+ (/ (<- :d+) ,scan-number) (<- :a+) 1))}))
(++ runs)
(def raised (map inc [1 2 3]))
(def self-referencing @{:n 1})
(put self-referencing :self self-referencing)

(defn word-counts [text]
  (def counts @{})
  (each word (string/split " " text) (update counts word |(+ 1 (or $ 0))))
  (sorted-by first (pairs counts)))
(defn sieve [n]
  (def marks (array/new-filled n true))
  (for i 2 n (when (marks i) (loop [j :range [(* i i) n i]] (put marks j false))))
  (seq [i :range [2 n] :when (in marks i)] i))
(defn destructure [{:a a :b [b & rest]}] [a b rest])

# Whether garbage is collected in a loop that only calls functions written in C
(defn collects []
  (def seen (table/weak-keys 1))
  (for i 0 200000 (put seen (buffer/new 100) i))
  (< (length seen) 200000))

(defn main [&]
  (++ runs)
  (put cache :added runs)
  (pp [runs (cache :made) (cache :added) raised])
  (pp (get-in self-referencing [:self :self :n]))
  (pp (peg/match grammar "abc 123 def45"))
  (pp (word-counts "a b a c b a"))
  (pp (sieve 60))
  (pp (destructure {:a 1 :b [2 3 4]}))
  (pp (shapes/area (shapes/rectangle 3 4)))
  (pp [(length "abc") (length @"") (length [1 2]) (length {:a 1}) (length @[])])
  (print (try (length 5) ([e] e)))
  (def a @[1 2 3])
  (put a 5 :far)
  (set (a 0) :first)
  (pp a)
  (print (try (put [1] 0 2) ([e] e)))
  (print (try (in [1] 3) ([e] e)))
  (pp [(get [1] 3) (get nil :x) (get "abc" 1) (get @"abc" 9 :default)])
  (pp (match [:point 3 4] [:line] 0 [:point x y] (+ x y)))
  (pp (string/format "%q" {:a [1 "two" :three @[4]]}))
  (pp (sort-by - @[3 1 2]))
  (pp (marshal {:a 1 :b [1 2]}))
  (pp ((unmarshal (marshal sieve make-image-dict) load-image-dict) 20))
  (pp (collects))
  (pp (eval '(+ 1 (* 2 3))))
  (pp (length (seq [i :range [0 20000]] (string "garbage " i)))))
