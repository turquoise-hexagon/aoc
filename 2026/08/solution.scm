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
  (do ((i i (let* ((i (- i len)) (_ (inexact->exact (round (sqrt (* 2 i))))))
              (+ (- (quotient (* _ (+ _ 1)) 2) i) _))))
    ((<= i len) (string (string-ref seed (- i 1))))))

(define (solve seed a b)
  (let ((lim (+ a b)) (len (string-length seed)))
    (do ((a a (+ a 1))
         (acc "" (string-append acc (compute seed len a))))
      ((= a lim) acc))))

(let-values (((seed a b) (import-input)))
  (let ((part/1 (solve seed (+ a #e0e14) b))
        (part/2 (solve seed (+ a #e1e14) b)))
    (print part/1) (assert (string=? part/1 "qrchgnvjnqjhgnqr"))
    (print part/2) (assert (string=? part/2 "hgqnvjrchhjqrchg"))))
