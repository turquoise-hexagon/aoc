(import
  (chicken io)
  (chicken string)
  (euler)
  (euler-syntax)
  (srfi 1)
  (srfi 69))

(define-constant U '(-1  0))
(define-constant L '( 0 -1))
(define-constant R '( 0  1))
(define-constant D '( 1  0))

(define-constant DIRECTIONS (list U L R D))

(define (parse-room lst)
  (list->array (map (lambda (i) (string-chop i 1)) lst)))

(define (_import-input)
  (foldr
    (lambda (i acc)
      (if (string=? i "")
        (if (null? (car acc)) acc (cons '() acc))
        (cons (cons i (car acc)) (cdr acc))))
    '(()) (read-lines)))

(define (import-input)
  (let ((acc/rec (make-hash-table))
        (acc/mun (make-hash-table)))
    (for-each
      (lambda (i)
        (bind (name rec mun) i
          (bind (_ name _) (string-split (car name) "\"")
            (hash-table-set! acc/rec name (parse-room rec))
            (hash-table-set! acc/mun name (parse-room mun)))))
      (chop (_import-input) 3))
    (values acc/rec acc/mun)))

(define (_compute doors cache)
  (alist->hash-table
    (hash-table-fold doors
      (lambda (directions positions acc)
        (let ((id (list (map - directions) (map + positions directions))))
          (if (hash-table-exists? cache id)
            (cons (cons directions (hash-table-ref cache id)) acc)
            acc))) '())))

(define (compute room doors steps directions)
  (let ((cache (make-hash-table)))
    (let loop ((lst (list (list 0 directions (hash-table-ref doors directions)))))
      (if (null? lst)
        (_compute doors cache)
        (bind (distance directions positions) (car lst)
          (let ((id (list directions positions)))
            (if (hash-table-exists? cache id)
              (loop (cdr lst))
              (begin
                (hash-table-set! cache id distance)
                (loop
                  (if (and (array-exists? room positions) (not (string=? (array-ref room positions) "#")))
                    (hash-table-fold (hash-table-ref (hash-table-ref steps (array-ref room positions)) directions)
                      (lambda (directions value lst)
                        (cons (list (+ distance value) (map - directions) (map + positions directions)) lst))
                      (cdr lst))
                    (cdr lst)))))))))))

(define (_doors direction dimension)
  (case direction
    ((-1) 0) ((1) (- dimension 1))
    ((0) (quotient dimension 2))))

(define (doors room)
  (let ((acc (make-hash-table)) (dimensions (array-dimensions room)))
    (for-each
      (lambda (directions)
        (hash-table-set! acc directions (map _doors directions dimensions)))
      DIRECTIONS)
    acc))

(define (_solve steps table doors)
  (alist->hash-table
    (hash-table-map table
      (lambda (name room)
        (cons name
          (alist->hash-table
            (map
              (lambda (directions)
                (cons directions (compute room doors steps directions)))
              DIRECTIONS)))))))

(define STEPS
  (alist->hash-table
    (list
      (cons "."
        (alist->hash-table
          (map
            (lambda (m)
              (cons m (alist->hash-table (filter-map (lambda (n) (if (equal? m n) #f (cons n 1))) DIRECTIONS))))
            DIRECTIONS))))))

(define (solve table/rec table/mun n)
  (let ((doors (doors (car (hash-table-values table/rec)))))
    (- (foldl hash-table-ref
         (foldl
           (lambda (acc i)
             (_solve acc i doors))
           STEPS (cons table/mun (make-list (+ n 1) table/rec)))
         (list "T" L R))
       1)))

(let-values (((table/rec table/mun) (import-input)))
  (let ((part (solve table/rec table/mun 8)))
    (print part) (assert (= part 897762800925882))))
