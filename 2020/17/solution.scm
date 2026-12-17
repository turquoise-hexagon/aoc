(import
  (chicken io)
  (euler)
  (srfi 1)
  (srfi 69))

(define (import-input)
  (list->array (map string->list (read-lines))))

(define (list-pad lst n value)
  (let loop ((lst lst) (n n))
    (if (null? lst)
      (let loop ((n n))
        (if (= n 0)
          '()
          (cons value (loop (- n 1)))))
      (cons (car lst) (loop (cdr lst) (- n 1))))))

(define (offsets dimensions)
  (delete-first (power '(-1 0 1) dimensions) (list-pad '() dimensions 0) equal?))

(define (neighbors table offsets)
  (let ((acc (make-hash-table #:initial 0)))
    (for-each
      (lambda (coords)
        (for-each
          (lambda (offsets)
            (hash-table-update! acc (map + coords offsets) add1))
          offsets))
      (hash-table-keys table))
    acc))

(define (iterate table offsets)
  (let ((acc (make-hash-table)))
    (hash-table-for-each (neighbors table offsets)
      (lambda (coords count)
        (when (or      (= count 3)
                  (and (= count 2)
                       (hash-table-exists? table coords)))
          (hash-table-set! acc coords #t))))
    acc))

(define (solve input dimensions iterations)
  (let ((acc (make-hash-table)) (offsets (offsets dimensions)))
    (for-each
      (lambda (coords)
        (when (char=? (array-ref input coords) #\#)
          (hash-table-set! acc (list-pad coords dimensions 0) #t)))
      (array-indexes input))
    (let loop ((i 0) (acc acc))
      (if (= i iterations)
        (hash-table-size acc)
        (loop (+ i 1) (iterate acc offsets))))))

(let* ((input (import-input))
       (part/1 (solve input 3 6))
       (part/2 (solve input 4 6)))
  (print part/1) (assert (= part/1 267))
  (print part/2) (assert (= part/2 1812)))
