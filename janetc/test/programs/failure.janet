# An error that nothing catches, and an exit code
(defn inner [x] (if (= x "exit") (os/exit 3) (error (string "failed with " x))))
(defn main [_ &opt how] (print "before") (+ 1 (inner how)))
