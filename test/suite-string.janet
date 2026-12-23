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

# Formats of numbers, with the results of the C library
(each [fmt x expected] (partition 3 [
  "%.0f" 0.5 "0"   "%.0f" 1.5 "2"   "%.0f" 2.5 "2"   "%.1f" 0.25 "0.2"   "%.1f" 0.35 "0.3"
  "%.2f" 1.005 "1.00"   "%.2f" 2.675 "2.67"   "%.2f" 0.125 "0.12"   "%.2f" 0.375 "0.38"
  "%.2f" 999.995 "1000.00"   "%.2f" 9.999 "10.00"   "%f" 1234.5 "1234.500000"   "%f" 0 "0.000000"
  "%.2f" -0.001 "-0.00"   "%.3f" (* -1 0) "-0.000"   "%.1f" 0.05 "0.1"
  "%.10f" 0.1 "0.1000000000"   "%.19f" 0.1 "0.1000000000000000056"
  "%.19f" 1.5 "1.5000000000000000000"   "%.20f" 0.1 "0.10000000000000000555"
  "%.19f" 0.999 "0.9989999999999999991"   "%.f" 3.7 "4"   "%.2f" 1e-300 "0.00"
  "%.2f" 5e-324 "0.00"   "%.0f" 9007199254740992 "9007199254740992"
  "%.0f" 9007199254740991 "9007199254740991"   "%.0f" 1e18 "1000000000000000000"
  "%.0f" 12345678901234567000 "12345678901234567168"   "%.2f" 1e16 "10000000000000000.00"
  "%.2f" 1e17 "100000000000000000.00"   "%.2f" 1e22 "10000000000000000000000.00"
  "%.2f" 4503599627370497.5 "4503599627370498.00"   "%8.2f" 3.14159 "    3.14"
  "%-8.2f|" 3.14159 "3.14    |"   "%08.2f" -3.14159 "-0003.14"   "%-08.2f|" -3.14159 "-3.14   |"
  "%+.1f" 2 "+2.0"   "% .1f" 2 " 2.0"   "%+ .1f" 2 "+2.0"   "% +.1f" 2 "+2.0"   "% .1f" -2 "-2.0"
  "%+08.1f" 2 "+00002.0"   "%#.0f" 2 "2."   "%2.3f" 123.4567 "123.457"
  "%-+8.1f|" 2.25 "+2.2    |"   "%g" 0.1 "0.1"   "%g" 100000 "100000"   "%g" 999999 "999999"
  "%g" 1000000 "1e+06"   "%g" 999999.5 "1e+06"   "%g" 123456.5 "123456"   "%g" 0.0001 "0.0001"
  "%g" 0.00001 "1e-05"   "%g" 0 "0"   "%g" (* -1 0) "-0"   "%.0g" 5 "5"   "%.0g" 12 "1e+01"
  "%.1g" 0.25 "0.2"   "%.3g" 1234 "1.23e+03"   "%.3g" 99.95 "100"
  "%.17g" 0.1 "0.10000000000000001"   "%.18g" 0.1 "0.100000000000000006"   "%8g|" 1.5 "     1.5|"
  "%-8g|" 1.5 "1.5     |"   "%08g" -1.5 "-00001.5"   "%#g" 1.5 "1.50000"
  "%.17g" 12345678901234567890 "1.2345678901234567e+19"   "%8g" math/inf "     inf"
  "%08g" math/-inf "    -inf"   "%08.1f" math/inf "     inf"   "%d" 0 "0"   "%5d" -42 "  -42"
  "%-5d|" -42 "-42  |"   "%05d" -42 "-0042"   "%+d" 42 "+42"   "% d" 42 " 42"   "%+d" -42 "-42"
  "%2d" 12345 "12345"   "%i" 7 "7"   "%5i" 7 "    7"   "%.3d" 7 "007"   "%8.3d" -7 "    -007"
  "%d" 9007199254740991 "9007199254740991"   "%-05d|" 42 "42   |"   "%x" 255 "ff"   "%X" 255 "FF"
  "%x" 0 "0"   "%4x" 255 "  ff"   "%04x" 255 "00ff"   "%-4x|" 255 "ff  |"   "%#x" 255 "0xff"
  "%x" 16 "10"   "%x" 4886718345 "123456789"   "%.4x" 255 "00ff"   "%u" 4000000000 "4000000000"
  "%8u" 42 "      42"   "%o" 8 "10"   "%5o" 8 "   10"])
  (assert (= expected (string/format fmt x)) (string "format " fmt " of " x ", expected " expected)))
(assert (= "50000000000000000000 5000000000000000000.0" (string/format "%.0f %.1f" 5e19 5e18)) "numbers above 64 bits")
(assert (= "ff FF 0.2 2" (string/format "%+x % X %.0g %.0g" 255 255 0.25 2.5)) "unusual formats")
(assert (= (string (string/repeat " " 96) "1.0") (string/format "%99.1f" 1)) "largest width")
(assert (= (string "0.5" (string/repeat "0" 98)) (string/format "%.99f" 0.5)) "largest precision")
(assert (= "a%1.50b  7" (string/format "a%%%.2fb%3d" 1.5 7)) "text around numbers")
(assert (= "1.50 7" (string (buffer/format @"" "%.2f %d" 1.5 7))) "buffer/format")
(assert (= 100 (length (reduce (fn [b i] (buffer/format b "%4d" i)) @"" (range 25)))) "growing buffer")
(assert (= "-9223372036854775808" (string/format "%d" (int/s64 "-9223372036854775808"))) "smallest integer")
(assert (= "ffffffffffffffff" (string/format "%x" (int/u64 "18446744073709551615"))) "largest integer in hexadecimal")
(assert (= " 18446744073709551615" (string/format "%21u" (int/u64 "18446744073709551615"))) "largest integer")
(assert-error "%d of fraction" (string/format "%d" 1.5))
(assert-error "%x of negative number" (string/format "%x" -1))
(assert-error "%f of string" (string/format "%.2f" "1"))
(assert-error "missing number" (string/format "%.2f"))
(each fmt ["%------d" "%123d" "%.123f" "%5" "%.2y"]
  (assert-error (string "invalid format " fmt) (string/format fmt 1)))

# Every byte at every position of strings with up to 20 bytes
(defn swap-slowly [text letter]
  (string/from-bytes ;(map |(if (<= letter $ (+ letter 25)) (bxor $ 0x20) $) text)))
(for size 0 21
  (for start 0 256
    (def text (string/from-bytes ;(seq [i :range [0 size]] (% (+ start (* i 13)) 256))))
    (assert (= (swap-slowly text (chr "a")) (string/ascii-upper text)) (string/format "ascii-upper %q" text))
    (assert (= (swap-slowly text (chr "A")) (string/ascii-lower text)) (string/format "ascii-lower %q" text))))
(assert (= "KEY" (string/ascii-upper :key) (string/ascii-upper 'key) (string/ascii-upper @"key")) "ascii-upper of other types")

# Strings in formats
(def long-text (string/repeat "abc" 100))
(each [expected fmt & args]
  [["abc" "%s" "abc"] ["" "%s" ""] ["key" "%s" :key] ["sym" "%s" 'sym] ["buf" "%s" @"buf"]
   [long-text "%s" long-text] [(string "<" long-text ">") "<%s>" (buffer long-text)]
   ["   ab|ab   |" "%5s|%-5s|" "ab" "ab"] ["abc" "%2s" "abc"] ["ab" "%.2s" "abc"] ["abc" "%.9s" "abc"] ["" "%.0s" "abc"] ["" "%.s" "abc"]
   ["   ab" "%5.2s" "abc"] ["ab   " "%-5.2s" "abc"] ["   ab" "%5.2s" @"abc"]
   [(string/slice long-text 0 99) "%.99s" long-text] [(string/repeat " " 99) "%99s" ""]
   ["a%b" "a%%b"] ["%" "%%"] ["%%" "%%%%"] [" % " " %% "] ["" ""] ["x" "x"] ["xy" "xy"] ["1 2" "%d %d" 1 2] ["1, 2." "%d, %d." 1 2] ["1x" "%dx" 1]
   ["  -7|-7  |-0007" "%4d|%-4d|%05d" -7 -7 -7] ["           123456789|123456789           " "%20d|%-20d" 123456789 123456789]
   ["0.00 0.01 -0.50 10.00 9.99" "%.2f %.2f %.2f %.2f %.2f" 0 0.005000001 -0.5 9.999 9.99] ["0 1 -0.0 0.05" "%.0f %.0f %.1f %.2f" 0.5 0.51 -0.01 0.05]]
  (assert (= expected (string/format fmt ;args)) (string/format "format %q" fmt)))
(assert (= "   ab" (string/format "%+5s" "ab")) "sign for a string")
(for precision 1 22
  (assert (= (string "-0.5" (string/repeat "0" (dec precision))) (string/format (string "%." precision "f") -0.5)) "half with every precision")
  (assert (= (string "1.25" (string/repeat "0" precision)) (string/format (string "%." (+ 2 precision) "f") 1.25)) "digits with every precision"))
(each fmt ["%s" "%5s" "%.1s" "%-5s"]
  (assert-error (string "embedded zero " fmt) (string/format fmt "a\0b"))
  (assert-error (string "number for " fmt) (string/format fmt 1))
  (assert-error (string "nothing for " fmt) (string/format fmt)))
(each fmt ["%5s" "%-5s"]
  (assert (= (string/repeat "a" 255) (string/format fmt (string/repeat "a" 255))) "longest string with a width")
  (assert-error "too long with a width" (string/format fmt (string/repeat "a" 256))))
(let [self @"abc"]
  (buffer/format self "%s%s%5s" self self self)
  (assert (= "abcabcabcabcabcabcabcabc" (string self)) "buffer/format on self"))

# Formatting leaves the memory after a buffer from elsewhere alone
(when-let [pointer-buffer (get-in root-env ['ffi/pointer-buffer :value])
           malloc (get-in root-env ['ffi/malloc :value])]
  (def memory (malloc 64))
  (def whole (pointer-buffer memory 64 64))
  (each [expected fmt x] [["7" "%d" 7] ["  7" "%3d" 7] ["7  " "%-3d" 7] ["007" "%03d" 7] ["ab" "%s" "ab"] ["1.50" "%.2f" 1.5]]
    (buffer/fill whole (chr "."))
    (buffer/format (pointer-buffer memory 64 0) fmt x)
    (assert (= (string expected (string/repeat "." (- 64 (length expected)))) (string whole)) (string "memory after " fmt)))
  # and needs no more of it than the text
  (assert (= "123" (string (buffer/format (pointer-buffer memory 4 0) "%d" 123))) "small buffer from elsewhere")
  ((get-in root-env ['ffi/free :value]) memory))

# Formats that are used again
(defn format-again [fmt & args]
  (def first-time (string/format fmt ;args))
  (assert (= first-time (string/format fmt ;args) (string/format (string fmt) ;args) (string (buffer/format @"" fmt ;args)))
          (string/format "format %q again" fmt))
  (def buf @"")
  (xprintf buf fmt ;args)
  (assert (= (string first-time "\n") (string buf)) (string/format "xprintf %q" fmt))
  first-time)
(each [expected fmt & args]
  [["" ""] ["%" "%%"] ["%%" "%%%%"] ["a%b" "a%%b"] ["%1" "%%%d" 1] ["1%" "%d%%" 1] ["%d" "%%d"] ["1%2" "%d%%%d" 1 2]
   ["a 1 b 2.50 c" "a %d b %.2f c" 1 2.5] ["1(2 3)4" "%d%q%d" 1 '(2 3) 4] ["\"a\" 4" "%v %d" "a" 4]
   ["1 2 3 4 5 6 7 8" "%d %d %d %d %d %d %d %d" 1 2 3 4 5 6 7 8] ["1 2 3 4 5 6 7 8 9 x" "%d %d %d %d %d %d %d %d %d %s" 1 2 3 4 5 6 7 8 9 "x"]
   ["1 2 3 4 5 6 7 8." "%d %d %d %d %d %d %d %d." 1 2 3 4 5 6 7 8] ["% % % % % % % % % %" "%% %% %% %% %% %% %% %% %% %%"]
   ["x 1.500000e+00 y 2 z" "x %e y %d z" 1.5 2] ["a|b |  c" "%s|%-2s|%3s" "a" @"b" :c] ["1e+20 7" "%g %d" 1e20 7]
   ["   +5|+5   |+0005|    5" "%+5d|%-+5d|%+05d|% 5d" 5 5 5 5] ["-0.50|-0.50 |-00.50" "%5.2f|%-6.2f|%06.2f" -0.5 -0.5 -0.5]]
  (assert (= expected (format-again fmt ;args)) (string/format "format %q" fmt)))
(each [message fmt & args]
  [["not enough values for format" "%d %d" 1] ["not enough values for format" "a %s"] ["not enough values for format" "%d %v" 1]]
  (repeat 2 (assert (= message (last (protect (string/format fmt ;args)))) message)))
(each fmt ["%d %" "%d %z" "%d %123d" "%d %-----+d" "%5%"]
  (repeat 2 (assert (not (first (protect (string/format fmt 1 2)))) (string/format "invalid format %q" fmt))))
(let [buf @"" fmt "ab%dcd%d"]
  (repeat 2 (protect (buffer/format buf fmt 1 "x")))
  (assert (= "ab1cdab1cd" (string buf)) "text before an error"))
# After a garbage collection, other formats can have the same addresses. Use few of them, as the others
# would replace what is remembered.
(for round 0 300
  (def size (% round 8))
  (def [before after] [(string/repeat "a" size) (string/repeat "b" (- 8 size))])
  (def formats (seq [i :range [0 50]] (string before "%d" after (+ 10 i))))
  (each i [0 (% round 50) 25 49]
    (assert (= (string before round after (+ 10 i)) (string/format (in formats i) round)) "format made for one call"))
  (gccollect))

(end-suite)

