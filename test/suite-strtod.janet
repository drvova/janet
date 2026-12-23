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

# Scan number
# 798c88b4c
(assert (= 1 (scan-number "1")) "scan-number 1")
(assert (= -1 (scan-number "-1")) "scan-number -1")
(assert (= 1.3e4 (scan-number "1.3e4")) "scan-number 1.3e4")

# Issue #183 - just parse it :)
# 688d297a1
1e-4000000000000000000000

# For undefined behavior sanitizer
# c876e63
0xf&1fffFFFF

# Short decimal numbers are read in another way than those with a radix or an exponent
(defn check-scan [text]
  (def expected (scan-number (string text "e0")))
  (each other [text (string "+" text) (string "10r" text) (string "0000000000000000000000" text)]
    (assert (= (string/format "%.17g" expected) (string/format "%.17g" (scan-number other))) (string "scan-number " other)))
  (assert (= (string/format "%.17g" (- expected)) (string/format "%.17g" (scan-number (string "-" text)))) (string "scan-number -" text))
  (assert (= expected (scan-number text 10)) (string "scan-number with base " text)))
(each [text number]
  [["0" 0] ["00" 0] ["0.0" 0] ["7" 7] ["007" 7] ["7." 7] [".5" (/ 1 2)] ["0.5" (/ 1 2)] ["00.250" (/ 1 4)] ["12.75" (/ 51 4)] ["0.1" (/ 1 10)]
   ["9007199254740991" (- (math/exp2 53) 1)] ["9007199254740992" (math/exp2 53)] ["9007199254740993" (+ (math/exp2 53) 2)]
   ["9007199254740994" (+ (math/exp2 53) 2)] ["9223372036854775807" (math/exp2 63)] ["9999999999999999999" 1e19] ["18446744073709551616" (math/exp2 64)]
   ["100000000000000000000" 1e20] [".000000000000000001" 1e-18] ["0.00000000000000001" 1e-17] ["0.000000000000000000001" 1e-21]]
  (assert (= number (scan-number text)) (string "scan-number " text))
  (check-scan text))
(assert (= "-0" (string/format "%.17g" (scan-number "-0"))) "negative zero")
(assert (= "-0" (string/format "%.17g" (scan-number "-0.00"))) "negative zero with point")
(each text ["" "+" "-" "." "-." "+." ".." "1..2" "1.2.3" "1-" "--1" "+-1" "1 " " 1" "1a" "a" "1/" "1:" "_1" "1e" "\xb1" "1\0" "٣"]
  (assert (nil? (scan-number text)) (string/format "scan-number of %q" text)))
(assert (= 1000.5 (scan-number "1_000.5")) "separators")
(assert (= 5 (scan-number "101" 2) (scan-number "2r101") (scan-number "0x5")) "radix")
(assert (= 35 (scan-number "z" 36) (scan-number "36rz")) "largest radix")
(def rng (math/rng 77))
(repeat 3000
  (def digits (string/format "%.0f" (math/floor (* (math/rng-uniform rng) (math/pow 10 (math/rng-int rng 19))))))
  (def point (math/rng-int rng (inc (length digits))))
  (check-scan digits)
  (check-scan (string (string/slice digits 0 point) "." (string/slice digits point)))
  (check-scan (string "0." (string/repeat "0" (math/rng-int rng 6)) digits)))
(repeat 3000
  (def x (/ (math/rng-int rng 2000000000) (math/pow 10 (math/rng-int rng 10))))
  (assert (= x (scan-number (string x))) (string/format "%.17g is the same again" x)))

(end-suite)
