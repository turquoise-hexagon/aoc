(import
  (chicken io)
  (chicken string)
  (euler-syntax)
  (srfi 1))

(define (import-input)
  (map
    (lambda (i)
      (map
        (lambda (i)
          (let ((_ (string->number i))) (if _ _ i)))
        (string-split i)))
    (read-lines)))

(define (solve/1 input n)
  (foldl
    (lambda (acc i)
      (bind (_ _ a operator b . comparison) i
        (let ((nxt (if (string? a)
                     (+ acc b)
                     (- a acc))))
          (if (null? comparison) nxt
            (bind (_ _ comparator c) comparison
              (if (string=? comparator ">")
                (if (> acc c) nxt acc)
                (if (< acc c) nxt acc)))))))
    n input))

(define (compute lst)
  (let loop ((lst lst) (flag #t) (a 0) (b 0))
    (if (null? lst)
      (- a b)
      (if flag
        (loop (cdr lst) (not flag) a (+ b (car lst)))
        (loop (cdr lst) (not flag) (+ a (car lst)) b)))))

(define (solve/2 input n)
  (compute
    (foldl
      (lambda (acc i)
        (bind (_ _ a operator b . comparison) i
          (let ((nxt (if (string? a)
                       (map (lambda (i) (+ (- i b) 0)) (identity acc))
                       (map (lambda (i) (+ (- a i) 1)) (reverse  acc)))))
            (if (null? comparison) nxt
              (bind (_ _ comparator c) comparison
                (bind (l r tmp)
                  (if (string=? comparator ">")
                    (list acc nxt (+ c 1))
                    (list nxt acc (+ c 0)))
                  (let* ((l (filter (lambda (i) (< i tmp)) l))
                         (r (filter (lambda (i) (> i tmp)) r))
                         (m (append l r)))
                    (append l (if (even? (length m)) '() (list tmp)) r))))))))
      (list n (+ n 1)) (reverse input))))

(let* ((input (import-input))
       (part/1 (solve/1 input 2026))
       (part/2 (solve/2 input 2026)))
  (print part/1) (assert (= part/1 21287311))
  (print part/2) (assert (= part/2 163773742155016)))
