# Breakpoints and stepping work in compiled functions

(defn step-by-step [x]
  (var total x)
  (+= total 1)
  (+= total 10)
  (+= total 100)
  total)
# Sets a breakpoint at its own last instruction, which it still has to reach
(defn breaks-itself [n]
  (var total 0)
  (for i 0 n
    (when (= i 2) (debug/fbreak breaks-itself (- (length (disasm breaks-itself :bytecode)) 1)))
    (+= total i))
  total)

(defn main [&]
  (debug/fbreak step-by-step 0)
  (def f (fiber/new (fn [] (step-by-step 1000)) :d))
  (resume f)
  (pp (fiber/status f))
  (pp (get (first (debug/stack f)) :pc))
  (debug/unfbreak step-by-step 0)
  (repeat 3 (debug/step f) (pp (get (first (debug/stack f)) :pc)))
  (pp (resume f))
  (pp (step-by-step 5))
  (def g (fiber/new (fn [] (+ 1 (breaks-itself 4))) :d))
  (resume g)
  (pp (fiber/status g))
  (pp (> (get (first (debug/stack g)) :pc) 0))
  (pp (resume g))
  (def traced (fn traced [x] (* x 2)))
  (trace traced)
  (pp (traced 4))
  (untrace traced)
  (pp (traced 5)))
