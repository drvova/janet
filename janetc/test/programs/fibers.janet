# Fibers, signals, errors and the event loop

(defn numbers [n] (coro (for i 0 n (yield i))))
(defn nested [n] (coro (each x (numbers n) (yield (* x x)))))
(defn failing [n] (if (= n 0) (error {:code 7}) (+ 1 (failing (- n 1)))))
(defn with-cleanup [log]
  (try
    (defer (array/push log :cleaned)
      (edefer (array/push log :failed)
        (array/push log :started)
        (failing 3)))
    ([e f] (array/push log (e :code) (fiber/status f)))))
(defn worker [in out] (forever (def x (ev/take in)) (if (= x :stop) (break)) (ev/give out (* 2 x))) (ev/give out :end))

(defn spin [] (var i 0) (while true (++ i)))
(defn spin-calls [n] (spin-calls (+ n 1)))

(defn main [&]
  (pp (seq [x :in (nested 6)] x))
  (def g (numbers 3))
  (pp [(resume g) (resume g) (resume g) (resume g) (fiber/status g)])
  (def talk (fiber/new (fn [a] (def b (yield (+ a 1))) (def c (yield (* b 2))) (string a b c)) :y))
  (pp [(resume talk 1) (resume talk 10) (resume talk 100)])
  (pp (with-cleanup @[]))
  (def signals (fiber/new (fn [] (signal :user6 :six) (signal :user5 :five) :end) :a))
  (pp [(resume signals) (fiber/status signals) (resume signals) (fiber/status signals) (resume signals) (fiber/status signals)])
  (def cancelled (fiber/new (fn [] (try (yield 1) ([e] [:caught e]))) :y))
  (resume cancelled)
  (pp (cancel cancelled :stop))
  (pp (try (propagate :again (fiber/new (fn [] (error 1)) :e)) ([e] e)))
  (def inner (fiber/new (fn [] (error :inner)) :e))
  (resume inner)
  (pp (try (propagate (fiber/last-value inner) inner) ([e] e)))
  (setdyn :level 1)
  (pp (with-dyns [:level 2] (dyn :level)))
  (pp (label done (each x (range 10) (if (> x 4) (return done x)))))
  (def [in out] [(ev/chan) (ev/chan)])
  (ev/spawn (worker in out))
  (each x [1 2 3] (ev/give in x) (pp (ev/take out)))
  (ev/give in :stop)
  (pp (ev/take out))
  (ev/sleep 0.01)
  # Loops can be interrupted even though they never call anything
  (each f [spin |(spin-calls 0)]
    (def fiber (ev/spawn (try (do (ev/deadline 0.05 nil (fiber/current) true) (f)) ([e] (print "interrupted: " e)))))
    (ev/sleep 0.2)))
