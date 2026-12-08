(import
  (chicken io)
  (chicken string)
  (chicken process)
  (srfi 69)
  (matchable))

(define (import-input)
  (let ((model (make-hash-table)))
    (for-each
      (lambda (i)
        (for-each
          (lambda (i)
            (hash-table-set! model (apply string-append i) #t))
          (match (string-split i " ,")
            ((a "is" "at" x y)
             `(("var float: " ,a "_x;")
               ("var float: " ,a "_y;")
               ("constraint " ,a "_x = " ,x ";")
               ("constraint " ,a "_y = " ,y ";")))
            ((a "is" x y "from" b)
             `(("var float: " ,a "_x;")
               ("var float: " ,a "_y;")
               ("var float: " ,b "_x;")
               ("var float: " ,b "_y;")
               ("constraint " ,a "_x = " ,b "_x + " ,x ";")
               ("constraint " ,a "_y = " ,b "_y + " ,y ";")))
            ((a "is" "between" b "and" c)
             `(("var float: " ,a "_x;")
               ("var float: " ,a "_y;")
               ("var float: " ,b "_x;")
               ("var float: " ,b "_y;")
               ("var float: " ,c "_x;")
               ("var float: " ,c "_y;")
               ("constraint " ,a "_x * 2 = " ,b "_x + " ,c "_x;")
               ("constraint " ,a "_y * 2 = " ,b "_y + " ,c "_y;"))))))
      (read-lines))
    model))

(define (generate-minizinc model a b)
  (for-each print (hash-table-keys model))
  (print
    "output[show(round(" a "_x)) ++ \",\" ++ show(round(" a "_y))];"
    "output[\"\\n\"];"
    "output[show(round(" b "_x)) ++ \",\" ++ show(round(" b "_y))];"))

(let ((input (import-input)))
  (with-output-to-pipe "         \
    minizinc                     \
        -p8 --solver float -f    \
        --no-output-comments     \
        --solution-separator  '' \
        --search-complete-msg '' \
        -"
    (lambda () (generate-minizinc input "SHOVEL" "X"))))
