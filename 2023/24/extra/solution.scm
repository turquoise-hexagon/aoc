(import
  (chicken io)
  (chicken string)
  (chicken process))

(define (import-input)
  (map
    (lambda (i)
      (string-split i "@"))
    (read-lines)))

(define (generate-minizinc input)
  (print "N = " (length input) ";")
  (print "COORDS =     [|" (string-intersperse (map  car input) "|") "|];")
  (print "VELOCITIES = [|" (string-intersperse (map cadr input) "|") "|];"))

(let ((input (import-input)))
  (with-output-to-pipe "         \
    minizinc                     \
        -p8 --solver cp -f       \
        --no-output-comments     \
        --solution-separator  '' \
        --search-complete-msg '' \
        solution.mzn -"
   (lambda () (generate-minizinc input))))
