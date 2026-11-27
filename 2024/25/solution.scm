(import
  (chicken io)
  (euler)
  (srfi 1))

(define (lock? array)
  (char=? (array-ref array '(0 0)) #\.))

(define (import-input)
  (partition lock?
    (map list->array
      (foldl
        (lambda (acc i)
          (if (string=? i "") (cons '() acc)
            (cons (cons (string->list i) (car acc)) (cdr acc))))
        '(()) (read-lines)))))

(define (overlap? l k)
  (every
    (lambda (i)
      (or (and (char=? (array-ref k i) #\#)
               (char=? (array-ref l i) #\.))
          (char=? (array-ref k i) #\.)))
    (array-indexes k)))

(define (solve ls ks)
  (count
    (lambda (i)
      (apply (lambda (l k) (overlap? l k)) i))
    (product ls ks)))

(let-values (((ls ks) (import-input)))
  (let ((part (solve ls ks)))
    (print part) (assert (= part 3608))))
