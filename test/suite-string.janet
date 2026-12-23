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

# 8a346ec
(assert (= (string/join @["one" "two" "three"]) "onetwothree")
        "string/join 1 argument")
(assert (= (string/join @["one" "two" "three"] ", ") "one, two, three")
        "string/join 2 arguments")
(assert (= (string/join @[] ", ") "") "string/join empty array")

(assert (= (string/find "123" "abc123def") 3) "string/find positive")
(assert (= (string/find "1234" "abc123def") nil) "string/find negative")

# String functions
# f41dab8f6
(assert (= 3 (string/find "abc" "   abcdefghijklmnop")) "string/find 1")
(assert (= 0 (string/find "A" "A")) "string/find 2")
(assert (string/has-prefix? "" "foo") "string/has-prefix? 1")
(assert (string/has-prefix? "fo" "foo") "string/has-prefix? 2")
(assert (not (string/has-prefix? "o" "foo")) "string/has-prefix? 3")
(assert (string/has-suffix? "" "foo") "string/has-suffix? 1")
(assert (string/has-suffix? "oo" "foo") "string/has-suffix? 2")
(assert (not (string/has-suffix? "f" "foo")) "string/has-suffix? 3")
(assert (= (string/replace "X" "." "XXX...XXX...XXX")  ".XX...XXX...XXX")
        "string/replace 1")
(assert (= (string/replace-all "X" "." "XXX...XXX...XXX") "...............")
        "string/replace-all 1")
(assert (= (string/replace-all "XX" "." "XXX...XXX...XXX") ".X....X....X")
        "string/replace-all 2")
(assert (= (string/replace "xx" string/ascii-upper "xxyxyxyxxxy")
           "XXyxyxyxxxy") "string/replace function")
(assert (= (string/replace-all "xx" string/ascii-upper "xxyxyxyxxxy")
           "XXyxyxyXXxy") "string/replace-all function")
(assert (= (string/replace "x" 12 "xyx") "12yx")
        "string/replace stringable")
(assert (= (string/replace-all "x" 12 "xyx") "12y12")
        "string/replace-all stringable")
(assert (= (string/ascii-lower "ABCabc&^%!@:;.") "abcabc&^%!@:;.")
        "string/ascii-lower")
(assert (= (string/ascii-upper "ABCabc&^%!@:;.") "ABCABC&^%!@:;.")
        "string/ascii-lower")
(assert (= (string/reverse "") "") "string/reverse 1")
(assert (= (string/reverse "a") "a") "string/reverse 2")
(assert (= (string/reverse "abc") "cba") "string/reverse 3")
(assert (= (string/reverse "abcd") "dcba") "string/reverse 4")
(assert (= (string/join @["one" "two" "three"] ",") "one,two,three")
        "string/join 1")
(assert (= (string/join @["one" "two" "three"] ", ") "one, two, three")
        "string/join 2")
(assert (= (string/join @["one" "two" "three"]) "onetwothree")
        "string/join 3")
(assert (= (string/join @[] "hi") "") "string/join 4")
(assert (= (string/trim " abcd ") "abcd") "string/trim 1")
(assert (= (string/trim "abcd \t\t\r\f") "abcd") "string/trim 2")
(assert (= (string/trim "\n\n\t abcd") "abcd") "string/trim 3")
(assert (= (string/trim "") "") "string/trim 4")
(assert (= (string/triml " abcd ") "abcd ") "string/triml 1")
(assert (= (string/triml "\tabcd \t\t\r\f") "abcd \t\t\r\f")
        "string/triml 2")
(assert (= (string/triml "abcd ") "abcd ") "string/triml 3")
(assert (= (string/trimr " abcd ") " abcd") "string/trimr 1")
(assert (= (string/trimr "\tabcd \t\t\r\f") "\tabcd") "string/trimr 2")
(assert (= (string/trimr " abcd") " abcd") "string/trimr 3")
(assert (deep= (string/split "," "one,two,three") @["one" "two" "three"])
        "string/split 1")
(assert (deep= (string/split "," "onetwothree") @["onetwothree"])
        "string/split 2")
(assert (deep= (string/find-all "e" "onetwothree") @[2 9 10])
        "string/find-all 1")
(assert (deep= (string/find-all "," "onetwothree") @[])
        "string/find-all 2")

# b26a7bb22
(assert-error "string/find error 1" (string/find "" "abcd"))
(assert-error "string/split error 1" (string/split "" "abcd"))
(assert-error "string/replace error 1" (string/replace "" "." "abcd"))
(assert-error "string/replace-all error 1"
              (string/replace-all "" "." "abcdabcd"))
(assert-error "string/find-all error 1" (string/find-all "" "abcd"))

# String bugs
# bcba0c027
(assert (deep= (string/find-all "qq" "qqq") @[0 1]) "string/find-all 1")
(assert (deep= (string/find-all "q" "qqq") @[0 1 2]) "string/find-all 2")
(assert (deep= (string/split "qq" "1qqqqz") @["1" "" "z"]) "string/split 1")
(assert (deep= (string/split "aa" "aaa") @["" "a"]) "string/split 2")

# some tests for string/format
# 0f0c415
(assert (= (string/format "pi = %6.3f" math/pi) "pi =  3.142") "%6.3f")
(assert (= (string/format "pi = %+6.3f" math/pi) "pi = +3.142") "%6.3f")
(assert (= (string/format "pi = %40.20g" math/pi)
           "pi =                     3.141592653589793116") "%6.3f")

(assert (= (string/format "🐼 = %6.3f" math/pi) "🐼 =  3.142") "UTF-8")
(assert (= (string/format "π = %.8g" math/pi) "π = 3.1415927") "π")
(assert (= (string/format "\xCF\x80 = %.8g" math/pi) "\xCF\x80 = 3.1415927")
        "\xCF\x80")

# String check-set
# b4e25e559
(assert (string/check-set "abc" "a") "string/check-set 1")
(assert (not (string/check-set "abc" "z")) "string/check-set 2")
(assert (string/check-set "abc" "abc") "string/check-set 3")
(assert (string/check-set "abc" "") "string/check-set 4")
(assert (not (string/check-set "" "aabc")) "string/check-set 5")
(assert (not (string/check-set "abc" "abcdefg")) "string/check-set 6")

# Trim empty string
# issue #174 - 9b605b27b
(assert (= "" (string/trim " ")) "string/trim regression")

# Keyword and Symbol slice
# e9911fee4
(assert (= :keyword (keyword/slice "some_keyword_slice" 5 12))
        "keyword slice")
(assert (= 'symbol (symbol/slice "some_symbol_slice" 5 11)) "symbol slice")

# Check string formatting, #1600
(assert (= "" (string/format "%.99s" @"")) "string/format %s buffer")

# A replacement callback that grows the text or pattern buffer used to leave
# string/replace and string/replace-all reading freed memory.
(def str-grow-buf @"aXbXcXd")
(assert (= "aZbZcZd"
           (string/replace-all "X"
                               (fn [_]
                                 (buffer/push str-grow-buf (string/repeat "y" 100000))
                                 "Z")
                               str-grow-buf))
        "string/replace-all callback resizing text buffer")
(def str-grow-buf2 @"aXbXcXd")
(assert (= "aZbXcXd"
           (string/replace "X"
                           (fn [_]
                             (buffer/push str-grow-buf2 (string/repeat "y" 100000))
                             "Z")
                           str-grow-buf2))
        "string/replace callback resizing text buffer")
(def str-grow-patt @"X")
(assert (= "aZbZcZ"
           (string/replace-all str-grow-patt
                               (fn [_]
                                 (buffer/push str-grow-patt (string/repeat "y" 100000))
                                 "Z")
                               "aXbXcX"))
        "string/replace-all callback resizing pattern buffer")

# The search skips what cannot be the start of a match. Compare with a simple search.
(defn- positions [patt text start]
  (seq [i :range [start (+ 1 (- (length text) (length patt)))]
        :when (= patt (string/slice text i (+ i (length patt))))] i))
(defn- split-at-each [patt text start limit]
  (def out @[])
  (var from 0)
  (each i (positions patt text start)
    (if (= (length out) (- limit 1)) (break))
    (when (or (empty? out) (>= i from))
      (array/push out (string/slice text from i))
      (set from (+ i (length patt)))))
  (array/push out (string/slice text from)))
(each text ["" "," "a" ",," "a,b" ",a," "a,,b" "abc" "\0" "a\0b\0" "\xff,\xff" (string/repeat "," 40)
            (string/repeat "0123456789," 30) (string (string/repeat "x" 100) ",") (string "," (string/repeat "x" 100))
            "aaab" "aabaab" "a a ab a" "abababac" "xxab" "xxa" (string (string/repeat "ab " 20) "aab") (string (string/repeat "aac" 20) "aab")]
  (each patt ["," "a" "\0" "\xff" "x" "ab" "aab" "a," "x," "\0b" "89," "aaab" "abac"]
    (each start [0 1 2 3 40 101 1000]
      (def expected (positions patt text start))
      (def name (string/format " of %q in %q from %d" patt text start))
      (assert (= (get expected 0) (string/find patt text start)) (string "string/find" name))
      (assert (deep= expected (string/find-all patt text start)) (string "string/find-all" name))
      (when (<= start (length text))
        (assert (= (string/join (split-at-each patt text start math/inf) "<>") (string/replace-all patt "<>" text start))
                (string "string/replace-all" name))
        (assert (= (string/join (split-at-each patt text start 2) "<>") (string/replace patt "<>" text start))
                (string "string/replace" name)))
      (each limit [1 2 3 100]
        (assert (deep= (split-at-each patt text start limit) (string/split patt text start limit))
                (string "string/split" name))))))
(assert (deep= @["a" "b" ""] (string/split "," @"a,b,")) "string/split of a buffer")
(assert (deep= @[""] (string/split "," @"")) "string/split of an empty buffer")
(let [full (buffer/new-filled 64 97)]
  (put full 62 120)
  (assert (deep= @[62] (string/find-all "x" full)) "string/find-all in a buffer without space"))

# Separators of one byte, with other bytes that differ in one bit or by one
(defn- byte-positions [c text] (seq [i :range [0 (length text)] :when (= c (in text i))] i))
(defn- pieces [c text]
  (def ends [;(byte-positions c text) (length text)])
  (var start 0)
  (seq [end :in ends] (def piece (string/slice text start end)) (set start (inc end)) piece))
(defn- check-byte [c text]
  (def sep (string/from-bytes c))
  (def expected (pieces c text))
  (assert (deep= (byte-positions c text) (string/find-all sep text)) (string/format "find-all %q in %q" sep text))
  (assert (= (first (byte-positions c text)) (string/find sep text)) (string/format "find %q in %q" sep text))
  (assert (deep= expected (string/split sep text)) (string/format "split %q by %q" text sep))
  (assert (= (string/join expected "<>") (string (string/replace-all sep "<>" text))) (string/format "replace-all %q in %q" sep text)))
(for size 0 42
  (for at 0 size
    (def text (buffer/new-filled size (chr "b")))
    (put text at (chr "a"))
    (check-byte (chr "a") (string text))
    (if (< (inc at) size) (put text (inc at) (chr "`")))
    (check-byte (chr "a") text))
  (check-byte (chr "a") (string/repeat "b" size))
  (check-byte (chr "a") (string/repeat "a" size)))
(def rng (math/rng 40))
(for c 0 256
  (def near [c (bxor c 1) (bxor c 128) (% (+ c 1) 256) (% (+ c 255) 256) 0 255])
  (repeat 12
    (check-byte c (string/from-bytes ;(seq [_ :range [0 (math/rng-int rng 60)]] (in near (math/rng-int rng 7)))))))
(for size 0 40
  (def text (string/from-bytes ;(range 1 (inc size))))
  (def copies (string/split "\0" (string/repeat (string text "\0") 3)))
  (assert (deep= @[text text text ""] copies) (string "copies of " size " bytes"))
  (assert (= (hash text) (hash (first copies))) (string "hash of " size " bytes")))
(assert (deep= @["a" "b" "c d e"] (string/split " " "a b c d e" 0 3)) "limit")
(assert (deep= @["a b" "c"] (string/split " " "a b c" 2)) "start")

(end-suite)

