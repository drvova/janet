# Copyright (c) 2026 Calvin Rose & contributors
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

# Appending buffer to self
# 6b76ac3d1
(with-dyns [:out @""]
  (prin "abcd")
  (prin (dyn :out))
  (prin (dyn :out))
  (assert (deep= (dyn :out) @"abcdabcdabcdabcd") "print buffer to self"))

# Buffer self blitting, check for use after free
# bbcfaf128
(def buf1 @"1234567890")
(buffer/blit buf1 buf1 -1)
(buffer/blit buf1 buf1 -1)
(buffer/blit buf1 buf1 -1)
(buffer/blit buf1 buf1 -1)
(assert (= (string buf1) (string/repeat "1234567890" 16))
        "buffer blit against self")

# Check for bugs with printing self with buffer/format
# bbcfaf128
(def buftemp @"abcd")
(assert (= (string (buffer/format buftemp "---%p---" buftemp))
           `abcd---@"abcd"---`) "buffer/format on self 1")
(def buftemp2 @"abcd")
(assert (= (string (buffer/format buftemp2 "---%p %p---" buftemp2 buftemp2))
           `abcd---@"abcd" @"abcd"---`) "buffer/format on self 2")

# 5c364e0
(defn check-jdn [x]
  (assert (true? (first (protect (deep= (parse (string/format "%j" x)) x))))
          (string/format "round trip jdn: %n" x)))

(check-jdn 0)
(check-jdn nil)
(check-jdn [])
(check-jdn @[[] [] 1231 9.123123 -123123 0.1231231230001])
(check-jdn -0.123123123123)
(check-jdn 12837192371923)
(check-jdn "a string")
(check-jdn @"a buffer")
# Issue 1899
(check-jdn -258:s)
(check-jdn 3_141_592:u)

# Issue 1899
(assert-error "non-inttype abstract should fail"
              (string/format "%j" (peg/compile 1)))

# Issue 1737
(assert (deep= "@[]" (string/format "%M" @[])))
(assert (deep= " @[]" (string/format " %M" @[])))
(assert (deep= "  @[]" (string/format "  %M" @[])))
(assert (deep= "   @[]" (string/format "   %M" @[])))
(assert (deep= "    @[]" (string/format "    %M" @[])))
(assert (deep= "     @[]" (string/format "     %M" @[])))
(assert (deep= "@[1]" (string/format "%m" @[1])))
(assert (deep= " @[2]" (string/format " %m" @[2])))
(assert (deep= "  @[3]" (string/format "  %m" @[3])))
(assert (deep= "   @[4]" (string/format "   %m" @[4])))
(assert (deep= "    @[5]" (string/format "    %m" @[5])))
(assert (deep= "     @[6]" (string/format "     %m" @[6])))

# Test multiline pretty specifiers
(let [tup [:keyword "string" @"buffer"]
      tab @{true (table/setproto @{:bar tup
                                   :baz 42}
                                 @{:_name "Foo"})}]
  (set (tab tup) tab)
  (assert (= (string/format "%67m" {tup @[tup tab] 'symbol tup})
          `
{symbol (:keyword "string" @"buffer")
 (:keyword
  "string"
  @"buffer") @[(:keyword "string" @"buffer")
               @{true @Foo{:bar (:keyword "string" @"buffer")
                           :baz 42}
                 (:keyword "string" @"buffer") <cycle 2>}]}`))
  (assert (= (string/format "%67p" {(freeze (zipcoll (range 42)
                                                     (range -42 0))) tab})
             `
{{0 -42
  1 -41
  2 -40
  3 -39
  4 -38
  5 -37
  6 -36
  7 -35
  8 -34
  9 -33
  10 -32
  11 -31
  12 -30
  13 -29
  14 -28
  15 -27
  16 -26
  17 -25
  18 -24
  19 -23
  20 -22
  21 -21
  22 -20
  23 -19
  24 -18
  25 -17
  26 -16
  27 -15
  28 -14
  29 -13
  ...} @{true @Foo{:bar (:keyword "string" @"buffer") :baz 42}
         (:keyword "string" @"buffer") <cycle 1>}}`)))

# Issue 1737
(def capture-buf @"")
(with-dyns [*err* capture-buf]
  (peg/match ~(* (constant @[]) (??)) "a"))
(assert (deep= ```
               ?? at [a] (index 0)
               stack [1]:
                 [0]: @[]

               ```
               (string capture-buf)))

(assert (=
         (string/format "?? at [bc] (index 2)\nstack [5]:\n  [0]: %m\n  [1]: %m\n  [2]: %m\n  [3]: %m\n  [4]: %m\n" "a" 1 true {} @[])
         "?? at [bc] (index 2)\nstack [5]:\n  [0]: \"a\"\n  [1]: 1\n  [2]: true\n  [3]: {}\n  [4]: @[]\n")
        "pretty format should not eat explicit newlines")

# Numbers have the same text as from printf in C, which formats with a width still use
(defn check-number [x]
  (def whole (and (= x (math/floor x)) (<= (math/abs x) 9007199254740992)))
  (def short (string/format (if whole "%1.0f" "%1.15g") (+ x 0)))
  (def long (string/format (if whole "%1.0f" "%1.17g") x))
  (assert (= short (string x)) (string/format "string of %.17g" x))
  (assert (= long (string/format "%j" x)) (string/format "jdn of %.17g" x))
  (assert (= x (scan-number long)) (string/format "scanned %.17g" x))
  (when whole
    (assert (= (string/format "%1d" x) (string/format "%d" x)) (string/format "integer %.17g" x))))

(each x [0 1 9 10 11 99 100 101 999 1000 9999 10000 10001 99999999 100000000 123456789012 9007199254740991 9007199254740992
         9007199254740994 1e15 1e16 1e17 1e21 1e300 5e-324 0.5 0.1 0.25 1.5 3.14 0.3 (+ 0.1 0.2) (/ 1 3) (/ 2 3) 100.25 1234.5 0.001 0.0001
         0.00012345 0.0001000000000000001 0.00009999999999999999 0.00001 1e-7 0.99999999999999989 0.9999999999999995 9.9999999999999982 9.99999999999999
         99999.999999999985 999999999999999.5 999999999999999.375 99999999999999.95 100000000000000.5 1000000000000000.5 4503599627370495.5
         # Halfway between two numbers of 15 digits
         1.000000000000005 1000000000000.125 1000000000000.375 10000000000000.25 10000000000000.75 100000000000000.5 100000000000001.5]
  (check-number x)
  (if-not (zero? x) (check-number (- x))))
(assert (= "0" (string (* -1 0))) "no negative zero")
(assert (= "-0" (string/format "%j" (* -1 0))) "negative zero in jdn")
(each x [math/nan math/inf (- math/inf)] (assert (= (string/format "%1.15g" x) (string x)) "not finite"))
(def rng (math/rng 1234))
(repeat 2000
  (def x (* (math/rng-uniform rng) (math/pow 10 (- (math/rng-int rng 24) 6))))
  (check-number x)
  (check-number (- (/ (math/round (* 1000 x)) 1000)))
  (check-number (/ (math/rng-int rng 2000000000) (blshift 1 (math/rng-int rng 31))))
  (check-number (math/floor x)))
(when (get root-env 'int/s64)
  (each text ["0" "7" "-1" "9223372036854775807" "-9223372036854775808" "-10000000000"]
    (assert (= text (string (int/s64 text))) text))
  (each text ["0" "100" "18446744073709551615" "10000000000000000000"]
    (assert (= text (string (int/u64 text))) text)))

(end-suite)
