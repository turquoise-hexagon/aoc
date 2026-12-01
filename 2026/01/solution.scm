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
    acc))

(define (solve input proc)
  (apply *
    (map string->number
      (take
        (sort (hash-table-keys input)
          (lambda (a b)
            (proc
              (hash-table-ref input a)
              (hash-table-ref input b))))
        3))))

(let ((input (import-input)))
  (let ((part/1 (solve input >)))
    (print part/1) (assert (= part/1 66505852)))
  (let ((part/2 (solve input <)))
    (print part/2) (assert (= part/2 192262290))))
