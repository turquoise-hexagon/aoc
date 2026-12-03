(import
  (chicken io)
  (euler))

(define (import-input)
  (list->array (map string->list (read-lines))))

(define (check? array i j k l)
  (let* ((dx (- i k))
         (dy (- j l))
         (a (list (- i dy) (+ j dx)))
         (b (list (- k dy) (+ l dx))))
    (and (array-exists? array a)
         (array-exists? array b)
         (char=? (array-ref array a) #\#)
         (char=? (array-ref array b) #\#))))

(define (solve input)
  (set! acc/1 0)
  (set! acc/2 0)
  (apply
    (lambda (h w)
      (do ((i 0 (+ i 1))) ((= i h))
        (do ((j 0 (+ j 1))) ((= j w))
          (when (char=? (array-ref input (list i j)) #\#)
            (do ((k i (+ k 1))) ((= k h))
              (do ((l j (+ l 1))) ((= l w))
                (when (char=? (array-ref input (list k l)) #\#)
                  (when (< j l)
                    (cond
                      ((and (= i k) (check? input i j k l)) (set! acc/1 (+ acc/1 1)))
                      ((and (< i k) (check? input i j k l)) (set! acc/2 (+ acc/2 1))))))))))))
    (array-dimensions input))
  (values acc/1 (+ acc/1 acc/2)))

(let ((input (import-input)))
  (let-values (((part/1 part/2) (solve input)))
    (print part/1) (assert (= part/1 303))
    (print part/2) (assert (= part/2 1147))))
