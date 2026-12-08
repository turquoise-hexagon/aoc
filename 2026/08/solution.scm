(import
  (chicken io)
  (chicken string)
  (euler))

(define (import-input)
  (apply
    (lambda (_ seed _ _ a _ _ b)
      (values seed
        (string->number a)
        (string->number b)))
    (string-split (read-string))))

(define (compute seed len i)
  (do ((i i (let* ((m (- i len)) (n (quotient (+ (fxsqrt (+ (* 8 m) 1)) 1) 2)))
              (- (* 2 n) (- m (quotient (* n (- n 1)) 2)) 2))))
    ((< i len) (string-ref seed i))))

(define (solve seed a b)
  (let ((lim (- (+ a b) 1)) (len (string-length seed)))
    (do ((i (- a 1) (+ i 1))
         (acc '() (cons (compute seed len i) acc)))
      ((= i lim) (list->string (reverse acc))))))

(let-values (((seed a b) (import-input)))
  (let ((part/1 (solve seed (+ a #e0e14) b))
        (part/2 (solve seed (+ a #e1e14) b)))
    (print part/1) (assert (string=? part/1 "qrchgnvjnqjhgnqr"))
    (print part/2) (assert (string=? part/2 "hgqnvjrchhjqrchg"))))
