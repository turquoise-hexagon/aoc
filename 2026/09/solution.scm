(import
  (chicken fixnum)
  (chicken io)
  (euler)
  (srfi 69))

(define-constant U 1)
(define-constant D 2)
(define-constant L 4)
(define-constant R 8)

(define-constant E 0)
(define-constant B (fxnot (foldl fxior 0 `(,U ,D ,L ,R))))
(define-constant M (+ U D L R))

(define TILES
  (alist->hash-table
    `((#\. . ,E)
      (#\# . ,B)
      (#\| . ,(fxior U D))
      (#\- . ,(fxior L R))
      (#\F . ,(fxior D R))
      (#\7 . ,(fxior D L))
      (#\L . ,(fxior U R))
      (#\J . ,(fxior U L)))))

(define TIMES
  (alist->hash-table
    `((,E . 0)
      (,B . 0)
      (,(fxior U D) . 2)
      (,(fxior L R) . 3)
      (,(fxior D R) . 5)
      (,(fxior D L) . 7)
      (,(fxior U R) . 11)
      (,(fxior U L) . 13))))

(define FLIP
  (alist->hash-table
    `((,U . ,D)
      (,D . ,U)
      (,L . ,R)
      (,R . ,L))))

(define DIRECTIONS
  (alist->hash-table
    `((,U . (-1  0))
      (,D . ( 1  0))
      (,L . ( 0 -1))
      (,R . ( 0  1)))))

(define (import-input)
  (list->array
    (map
      (lambda (i)
        (map (lambda (i) (hash-table-ref TILES i)) (string->list i)))
      (read-lines))))

(define (total array)
  (apply +
    (map
      (lambda (i)
        (* (apply + 1 (map * '(1 1000) i)) (hash-table-ref TIMES (array-ref array i))))
      (array-indexes array))))

(define (navigate array coords allowed)
  (let loop ((next coords) (allowed allowed))
    (let ((next (map + next (hash-table-ref DIRECTIONS allowed))))
      (let ((tile (array-ref array next)))
        (if (zero? tile)
          (let loop ((directions (hash-table-keys DIRECTIONS)))
            (if (null? directions)
              0
              (let ((direction  (car directions))
                    (directions (cdr directions)))
                (if (equal? next (map + coords (hash-table-ref DIRECTIONS direction)))
                  direction
                  (loop directions)))))
          (loop next (fxxor tile (hash-table-ref FLIP allowed))))))))

(define (fill! array part-2)
  (do ()
    ((foldl
       (lambda (flag coords)
         (if (zero? (array-ref array coords))
           (let loop
             ((directions (hash-table-keys DIRECTIONS))
              (part-2 part-2)
              (count-blocked 0)
              (count-allowed 0)
              (blocked 0)
              (allowed 0))
             (if (null? directions)
               (cond
                 ((and part-2 (= count-blocked count-allowed 1))
                  (let ((result (navigate array coords allowed)))
                    (if (zero? result)
                      (loop directions #f count-blocked count-allowed blocked allowed)
                      (loop directions #f 2 count-allowed (fxior blocked result) allowed))))
                 ((= count-allowed 2) (array-set! array coords allowed) #f)
                 ((= count-blocked 2) (array-set! array coords (fxxor M blocked)) #f)
                 (else flag))
               (let* ((direction  (car directions))
                      (directions (cdr directions))
                      (next (map + coords (hash-table-ref DIRECTIONS direction))))
                 (let ((tile (if (array-exists? array next) (array-ref array next) B)))
                   (if (zero? tile)
                     (loop directions part-2 count-blocked count-allowed blocked allowed)
                     (if (zero? (fxand tile (hash-table-ref FLIP direction)))
                       (loop directions part-2 (+ count-blocked 1) count-allowed (fxior blocked direction) allowed)
                       (loop directions part-2 count-blocked (+ count-allowed 1) blocked (fxior allowed direction))))))))
           flag))
       #t (array-indexes array)))))

(define (solve! input part-2)
  (fill! input part-2)
  (total input))

(let* ((input (import-input))
       (part/1 (solve! input #f))
       (part/2 (solve! input #t)))
  (print part/1) (assert (= part/1 7954081123))
  (print part/2) (assert (= part/2 8755180881)))
