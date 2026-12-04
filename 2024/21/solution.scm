(import
  (chicken io)
  (euler)
  (euler-syntax)
  (srfi 1)
  (srfi 69))

(define-constant NUM-KEYPAD
  '("789"
    "456"
    "123"
    " 0A"))

(define-constant DIR-KEYPAD
  '(" ^A"
    "<v>"))

(define (->table lst)
  (let ((acc (make-hash-table)) (_ (list->array (map string->list lst))))
    (for-each
      (lambda (i)
        (hash-table-set! acc (array-ref _ i) i))
      (array-indexes _))
    acc))

(define (->number lst)
  (string->number (list->string (filter char-numeric? lst))))

(define num-table (->table NUM-KEYPAD))
(define dir-table (->table DIR-KEYPAD))

(define (import-input)
  (map string->list (read-lines)))

(define (compute table lst increment)
  (let ((acc (make-hash-table #:initial 0)))
    (bind (xa ya xb yb)
      (append
        (hash-table-ref table #\A)
        (hash-table-ref table #\ ))
      (let loop ((lst lst) (xa xa) (ya ya))
        (if (null? lst)
          acc
          (bind (nxa nya) (hash-table-ref table (car lst))
            (hash-table-update! acc
              (list
                (- nxa xa)
                (- nya ya)
                (or (and (= nxa xb) (= ya yb))
                    (and (= nya yb) (= xa xb))))
              (lambda (_) (+ _ increment)))
            (loop (cdr lst) nxa nya)))))))

(define (solve input n)
  (let loop ((input input) (acc 0))
    (if (null? input)
      acc
      (let subloop ((i 0) (subacc (compute num-table (car input) 1)))
        (if (> i n)
          (loop (cdr input) (+ acc (* (apply + (hash-table-values subacc)) (->number (car input)))))
          (let ((next (make-hash-table #:initial 0)))
            (hash-table-walk subacc
              (lambda (key value)
                (bind (x y flag) key
                  (let* ((_ (append
                              (make-list (- y) #\<)
                              (make-list (+ x) #\v)
                              (make-list (- x) #\^)
                              (make-list (+ y) #\>)))
                         (_ (append (if flag (reverse _) _) '(#\A))))
                    (hash-table-walk (compute dir-table _ value)
                      (lambda (key value)
                        (hash-table-update! next key (lambda (_) (+ _ value)))))))))
            (subloop (+ i 1) next)))))))

(let* ((input (import-input))
       (part/1 (solve input 2))
       (part/2 (solve input 25)))
  (print part/1) (assert (= part/1 162740))
  (print part/2) (assert (= part/2 203640915832208)))
