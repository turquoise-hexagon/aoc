(import
  (chicken io)
  (chicken sort)
  (chicken string)
  (euler)
  (euler-syntax)
  (srfi 1)
  (srfi 69))

(define-constant coords-1 '(47 30))
(define-constant coords-2 '(29 59))
(define-constant coords-3 '(56 35))

(define (connect! table m n)
  (hash-table-update!/default table m
    (lambda (subtable)
      (hash-table-set! subtable n #t)
      subtable)
    (make-hash-table)))

(define (corners table)
  (filter
    (lambda (node)
      (= (hash-table-size (hash-table-ref table node)) 2))
    (hash-table-keys table)))

(define (distances table node)
  (let ((acc (make-hash-table node)))
    (hash-table-set! acc node 0)
    (let loop ((nodes `(,node)) (distance 1))
      (set! next '())
      (for-each
        (lambda (node)
          (for-each
            (lambda (node)
              (unless (hash-table-exists? acc node)
                (hash-table-set! acc node distance)
                (set! next (cons node next))))
            (hash-table-keys (hash-table-ref table node))))
        nodes)
      (if (null? next) acc (loop next (+ distance 1))))))

(define (convert table)
  (bind (a . corners) (corners table)
    (let ((distances-a (distances table a)))
      (bind (b c _)
        (sort corners
          (lambda (m n)
            (< (hash-table-ref distances-a m)
               (hash-table-ref distances-a n))))
        (let* ((distances-b (distances table b))
               (distances-c (distances table c))
               (n (hash-table-ref distances-a b)) (acc (make-array `(,(+ n 1) ,(+ n 1)) #f)))
          (hash-table-walk distances-a
            (lambda (node distance-a)
              (array-set! acc
                `(,(quotient (- (+ distance-a (hash-table-ref distances-b node)) n) 2)
                  ,(quotient (- (+ distance-a (hash-table-ref distances-c node)) n) 2))
                node)))
          acc)))))

(define (import-input)
  (let ((table (make-hash-table)))
    (for-each
      (lambda (str)
        (bind (m . nodes) (map string->number (string-split str "-,"))
          (for-each
            (lambda (n)
              (connect! table m n)
              (connect! table n m))
            nodes)))
      (read-lines))
    (convert table)))

(define (solve/1 input)
  (bind (h w) (array-dimensions input)
    (array-ref input
      `(,(quotient h 2)
        ,(quotient w 2)))))

(define (f lst)
  (map reverse lst))

(define (r lst)
  (apply map list (reverse lst)))

(define (generate array)
  (let* ((a (array->list array))
         (b (r a))
         (c (r b))
         (d (r c))
         (e (f d))
         (f (r e))
         (g (r f))
         (h (r g)))
    (map list->array (list a b c d e f g h))))

(define (locate array value)
  (find
    (lambda (coords)
      (= (array-ref array coords) value))
    (array-indexes array)))

(define (solve/2 input)
  (let loop ((arrays (generate input)))
    (bind (array . arrays) arrays
      (let* ((diff (map - (locate array 1) coords-1))
             (b (map + diff coords-2))
             (c (map + diff coords-3)))
        (if (and (array-exists? array b) (= (array-ref array b) 2)
                 (array-exists? array c) (= (array-ref array c) 3))
          (bind (x y) (map - (locate array 2026) diff)
            (string-append
              (number->string x) ","
              (number->string y)))
          (loop arrays))))))

(let* ((input (import-input))
       (part/1 (solve/1 input))
       (part/2 (solve/2 input)))
  (print part/1) (assert (= part/1 1538))
  (print part/2) (assert (string=? part/2 "43,38")))
