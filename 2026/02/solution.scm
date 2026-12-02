(import
  (chicken io)
  (chicken sort)
  (srfi 13))

(define-constant waypoints "roygbv")

(define-constant default
  (string-ref waypoints 0))

(define-constant waypoints-length
  (string-length waypoints))

(define (import-input)
  (string->list (read-line)))

(define (distance a b)
  (let ((_ (modulo (- (string-index waypoints a)
                      (string-index waypoints b))
                   waypoints-length)))
    (if (zero? _) waypoints-length _)))

(define waypoints_
  (list->string
    (sort (string->list waypoints)
      (lambda (a b)
        (< (distance a default)
           (distance b default))))))

(define (reorganize input)
  (sort input
    (lambda (a b)
      (> (string-index waypoints_ a)
         (string-index waypoints_ b)))))

(define (solve input)
  (let loop ((input input) (i default) (acc 0))
    (if (null? input)
      acc
      (let ((_ (car input)))
        (loop (cdr input) _ (+ acc (distance _ i)))))))

(let* ((input/1 (import-input)) (input/2 (reorganize input/1))
       (part/1 (solve input/1))
       (part/2 (solve input/2)))
  (print part/1) (assert (= part/1 3686))
  (print part/2) (assert (= part/2 5995)))
