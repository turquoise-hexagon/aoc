(import
  (chicken io))

(define (import-input)
  (read-lines))

(define (test? str n)
  (let ((len (string-length str)))
    (let loop ((i 0))
      (if (= i n)
        #t
        (if (let loop ((i i) (prv (string-ref str i)))
              (if (< i len)
                (let ((cur (string-ref str i)))
                  (cond
                    ((char=? cur #\?) (loop (+ i n) prv))
                    ((char=? cur prv) (loop (+ i n) prv))
                    ((char=? prv #\?) (loop (+ i n) cur))
                    (else #f)))
                #t))
          (loop (+ i 1))
          #f)))))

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
