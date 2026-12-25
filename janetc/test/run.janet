# Compiles each program with janetc, and compares the executable with what janet does with it.
# Run from the root of the repository.

(def janet "./build/janet")
(def janetc "./build/janetc")
(def directory "janetc/test/programs/")

(defn without-addresses
  "They differ between runs"
  [output]
  (string (peg/replace-all '(* "0x" (some :h)) "ADDRESS" (or output ""))))

(defn output-of
  "Exit code, output, and first line of the errors of a command"
  [& args]
  (def process (os/spawn args : {:out :pipe :err :pipe}))
  (def [out err code]
    (ev/gather (ev/read (process :out) :all) (ev/read (process :err) :all) (os/proc-wait process)))
  [code (without-addresses out) (first (string/split "\n" (without-addresses err)))])

(defn first-difference
  "The first part of two results that is not the same"
  [[code-a out-a err-a] [code-b out-b err-b]]
  (def differs (fn [[a b]] (not= a b)))
  (or (find differs [[code-a code-b] [err-a err-b]])
      (find differs (map tuple (string/split "\n" out-a) (string/split "\n" out-b)))
      [(length out-a) (length out-b)]))

(var checks 0)
(var failures 0)
(defn check [name good &opt expected actual]
  (++ checks)
  (unless good
    (++ failures)
    (eprintf "FAILED %s\nexpected %q\ngot      %q" name expected actual)))

(def executable (string "./build/janetc-test-" (os/getpid)))

(defn compare-program [name & arguments]
  (def source (string directory name ".janet"))
  (def [code _ err] (output-of janetc source "-o" executable))
  (check (string name " compiles") (= 0 code) 0 err)
  (when (= 0 code)
    (each args [[] ;arguments]
      (def expected (output-of janet source ;args))
      (def actual (output-of executable ;args))
      (def good (and (deep= expected actual) (< (first expected) 128))) # Not killed by a signal
      (check (string name " " (string/join args " ")) good
             ;(if good [] (first-difference expected actual))))))

(defn check-refused [name message]
  (def [code _ err] (output-of janetc (string directory name ".janet") "-o" executable))
  (check (string name " is refused") (and (not= 0 code) (string/find message err)) message err))

(defer (when (os/stat executable) (os/rm executable))
  (compare-program "numbers")
  (compare-program "variables")
  (compare-program "calls" ["a" "b c" "\xC3\xA9"])
  (compare-program "fibers")
  (compare-program "data")
  (compare-program "debugger")
  (compare-program "failure" ["exit"] ["reason"])
  (check-refused "no-main" "has no main function")
  (check-refused "does-not-compile" "undefined-function"))

(printf "janetc: %d of %d tests passed" (- checks failures) checks)
(when (pos? failures) (os/exit 1))
