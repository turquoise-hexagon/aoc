(import
  (chicken io))

(define (import-input)
  (read-lines))

(define (test? str n)
  (let ((len (string-length str)))
    (let loop ((i 0))
      (if (= i n)
        #t
        (let subloop ((j i) (prv (string-ref str i)))
          (if (< j len)
            (let ((cur (string-ref str j)))
              (cond
                ((char=? cur #\?) (subloop (+ j n) prv))
                ((char=? cur prv) (subloop (+ j n) prv))
                ((char=? prv #\?) (subloop (+ j n) cur))
                (else #f)))
            (loop (+ i 1))))))))

(define (compute str)
  (let loop ((i 1))
    (if (test? str i)
      i
      (loop (+ i 1)))))

(define (solve input)
  (apply + (map compute input)))

(let* ((input/1 (import-input)) (input/2 (list (apply string-append input/1)))
       (part/1 (solve input/1))
       (part/2 (solve input/2)))
  (print part/1) (assert (= part/1 7995))
  (print part/2) (assert (= part/2 1813)))
