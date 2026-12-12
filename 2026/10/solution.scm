(import
  (chicken fixnum)
  (chicken io)
  (chicken string)
  (euler)
  (srfi 1)
  (srfi 69))

(define-constant OFFSETS
  '((-1  0)
    ( 0 -1)
    ( 0  1)
    ( 1  0)))

(define-constant _# (char->integer #\#))
(define-constant _. (char->integer #\.))
(define-constant _@ (char->integer #\@))
(define-constant _S (char->integer #\S))

(define (coords+ a b)
  (list (fx+ (car  a) (car  b))
        (fx+ (cadr a) (cadr b))))

(define (cantor coords)
  (let* ((x (car  coords))
         (y (cadr coords))
         (_ (fx+ x y)))
    (fx+ (fx/ (fx* _ (fx+ _ 1)) 2) y)))

(define (manhattan-distance a b)
  (fx+ (fxabs (fx- (car  a) (car  b)))
       (fxabs (fx- (cadr a) (cadr b)))))

(define (import-input)
  (map list->array
    (foldr
      (lambda (i acc)
        (if (string=? i "")
          (cons '() acc)
          (cons (cons (map char->integer (string->list i)) (car acc)) (cdr acc))))
      '(()) (read-lines))))

(define (find-coords array value)
  (filter
    (lambda (coords)
      (fx= (array-ref array coords) value))
    (array-indexes array)))

(define (_distances! array acc robot)
  (let loop ((coords robot) (distance 0))
    (unless (fx= (array-ref array coords) _#)
      (when (fx< distance (array-ref acc coords))
        (array-set! acc coords distance)
        (let ((next (fx+ distance 1)))
          (for-each
            (lambda (offsets)
              (loop (coords+ coords offsets) next))
            OFFSETS))))))

(define (distances array)
  (let ((acc (make-array (array-dimensions array) #e1e6)))
    (for-each
      (lambda (robot)
        (_distances! array acc robot))
      (find-coords array _@))
    acc))

(define (_compare? shelters robots)
  (let loop ((shelters shelters) (robots robots) (acc 0))
    (if (null? shelters)
      acc
      (loop (cdr shelters) (cdr robots)
        (fxmax acc
          (manhattan-distance
            (car shelters)
            (car robots)))))))

(define (compare? shelters a b)
  (fx< (fx+ (car a) (_compare? shelters (cdr a)))
       (fx+ (car b) (_compare? shelters (cdr b)))))

(define (_next array distance robots offsets)
  (cons distance
    (let loop ((robots robots))
      (if (null? robots)
        '()
        (let* ((robot (car robots)) (next (coords+ robot offsets)))
          (cons
            (if (fx= (array-ref array next) _#)
              robot
              next)
            (loop (cdr robots))))))))

(define (next array distance robots)
  (let ((distance (fx+ distance 1)))
    (let loop ((OFFSETS OFFSETS) (acc '()))
      (if (null? OFFSETS)
        acc
        (loop (cdr OFFSETS) (cons (_next array distance robots (car OFFSETS)) acc))))))

(define (id robots)
  (string-intersperse
    (map
      (lambda (robot)
        (number->string (cantor robot)))
      robots)
    " "))

(define (A* array)
  (let* ((cache (make-hash-table))
         (robots   (find-coords array _@))
         (shelters (find-coords array _S)))
    (let loop ((queue (priority-queue-insert (priority-queue (lambda (a b) (compare? shelters a b))) (cons 0 robots))))
      (let* ((_ (priority-queue-first queue))
             (distance (car _))
             (robots   (cdr _)))
        (if (every (lambda (robot) (fx= (array-ref array robot) _S)) robots)
          distance
          (loop
            (foldl
              (lambda (queue next)
                (let* ((distance (car next))
                       (robots   (cdr next))
                       (id (id robots)))
                  (if (fx< distance (hash-table-ref/default cache id #e1e6))
                    (begin
                      (hash-table-set! cache id distance)
                      (priority-queue-insert queue next))
                    queue)))
              (priority-queue-rest queue) (next array distance robots))))))))

(define (solve/1 input)
  (apply *
    (map
      (lambda (array distances)
        (apply +
          (map
            (lambda (shelter)
              (array-ref distances shelter))
            (find-coords array _S))))
      input (map distances input))))

(define (solve/2 input)
  (apply * (map A* input)))

(let* ((input (import-input))
       (part/1 (solve/1 input))
       (part/2 (solve/2 input)))
  (print part/1) (assert (= part/1 29684121600))
  (print part/2) (assert (= part/2 655672320)))
