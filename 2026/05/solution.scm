(import
  (chicken fixnum)
  (chicken io)
  (chicken irregex)
  (chicken string)
  (srfi 69))

(define (parse str)
  (cond
    ((irregex-match "([0-9]+)->([0-9]+)" str) =>
     (lambda (match)
       (let ((a (string->number (irregex-match-substring match 1)))
             (b (string->number (irregex-match-substring match 2))))
         (lambda (n) (replace n a b)))))
    ((irregex-match "[/]([0-9]+)" str) => (lambda (match) (let ((a (string->number (irregex-match-substring match 1)))) (lambda (n) (fx/ n a)))))
    ((irregex-match "[*]([0-9]+)" str) => (lambda (match) (let ((a (string->number (irregex-match-substring match 1)))) (lambda (n) (fx* n a)))))
    ((irregex-match?  "oct" str) (lambda (n) (octal n)))
    ((irregex-match? "bksp" str) (lambda (n) (fx/ n 10)))
    (else (let ((a (string->number str))) (lambda (n) (fx+ (fx* n 10) a))))))

(define (import-input)
  (map parse (string-split (read-line) " []")))

(define (replace n digit replacement)
  (if (fx= n 0)
    replacement
    (let loop ((n n) (mul 1) (acc 0))
      (if (fx= n 0)
        acc
        (loop (fx/ n 10) (fx* mul 10)
          (let ((_ (fxmod n 10)))
            (fx+ acc (fx* mul (if (fx= _ digit) replacement _)))))))))

(define (octal n)
  (let loop ((n n) (mul 1) (acc 0))
    (if (fx= n 0)
      acc
      (loop (fx/ n 8) (fx* mul 10) (fx+ acc (fx* mul (fxmod n 8)))))))

(define (solve/1 input n)
  (let ((acc (make-hash-table)))
    (let loop ((i 0) (value 0))
      (unless (fx> i n)
        (hash-table-set! acc value #t)
        (for-each
          (lambda (instruction)
            (loop (fx+ i 1) (instruction value)))
          input)))
    (apply + (hash-table-keys acc))))

(define (solve/2 input)
  (let ((acc (make-hash-table)))
    (let loop ((value 0))
      (unless (fx> value 9999)
        (hash-table-set! acc value #t)
        (for-each
          (lambda (instruction)
            (let ((_ (instruction value)))
              (unless (hash-table-exists? acc _)
                (loop _))))
          input)))
    (apply + (hash-table-keys acc))))

(let* ((input (import-input))
       (part/1 (solve/1 input 3))
       (part/2 (solve/2 input)))
  (print part/1) (assert (= part/1 22644))
  (print part/2) (assert (= part/2 39659180)))
