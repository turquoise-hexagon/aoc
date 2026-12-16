(import
  (chicken io)
  (chicken string)
  (chicken process))

(define (list-pad lst n value)
  (let loop ((lst lst) (n n))
    (if (= n 0) '()
      (if (null? lst)
        (cons value (loop lst (- n 1)))
        (cons (car lst) (loop (cdr lst) (- n 1)))))))

(define (import-input)
  (map
    (lambda (line)
      (map
        (lambda (data)
          (string-split data "(){},"))
        (reverse (cdr (string-split line " ")))))
    (read-lines)))

(define (make-B B NB_Js)
  (let ((acc (make-vector NB_Js "0,")))
    (for-each (lambda (i) (vector-set! acc (string->number i) "1,")) B)
    (vector->list acc)))

(define (make-J J NB_Js)
  (list-pad (map (lambda (i) (string-append i ",")) J) NB_Js "0,"))

(define (process-Bs Bs NB_Js NB_Bs)
  (apply string-append
    (flatten
      (map
        (lambda (i)
          (list-pad (map (lambda (i) (make-B i NB_Js)) i) NB_Bs (make-B '() NB_Js)))
        Bs))))

(define (process-Js Js NB_Js)
  (apply string-append (flatten (map (lambda (i) (make-J i NB_Js)) Js))))

(define (generate-minizinc input)
  (let* ((Js (map car input))
         (Bs (map cdr input))
         (NB_Js (apply max (map length Js)))
         (NB_Bs (apply max (map length Bs))))
    (print
      "NB_PBs=" (length input) ";"
      "NB_Js=" NB_Js ";"
      "NB_Bs=" NB_Bs ";"
      "_Js=[" (process-Js Js NB_Js)       "];"
      "_Bs=[" (process-Bs Bs NB_Js NB_Bs) "];")))

(let ((input (import-input)))
  (with-output-to-pipe "         \
    minizinc                     \
        -p8 --solver cp -f       \
        --no-output-comments     \
        --solution-separator  '' \
        --search-complete-msg '' \
        solution.mzn -"
    (lambda () (generate-minizinc input))))
