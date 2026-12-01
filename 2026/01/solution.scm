(import
  (chicken io)
  (chicken sort)
  (srfi 1)
  (srfi 69))

(define (import-input)
  (let ((acc (make-hash-table #:initial 0)))
    (for-each
      (lambda (i)
        (hash-table-update! acc i add1))
      (read-lines))
    (sort (hash-table-keys acc)
      (lambda (a b)
        (> (hash-table-ref acc a)
           (hash-table-ref acc b))))))

(define (solve input)
  (apply * (map string->number (take input 3))))

(let* ((input (import-input))
       (part/1 (solve input))
       (part/2 (solve (reverse input))))
    (print part/1) (assert (= part/1 66505852))
    (print part/2) (assert (= part/2 192262290)))
