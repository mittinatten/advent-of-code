(import srfi-69) ; hash-tables
(import srfi-132) ; sort libraries
(import srfi-1 test (chicken io))

(define sample-input '(57 57 55 57 76 78 57 45 43 78 43 76 43 78 57 45 57 76 43 43 76))
; read input from stdin
(define puzzle-input (map string->number (read-lines)))


(define (get-frequencies input)
  (let* ((counts (make-hash-table))
         (inc-counts (lambda (id)
                       (hash-table-update! counts id
                                           (lambda (c) (+ c 1))
                                           (lambda () 0)))))
    (for-each inc-counts input)
    (list-sort (lambda (p1 p2) (> (cdr p1) (cdr p2))) (hash-table->alist counts))))

(define (get-answer input)
  (let* ((top-3-pairs (take (get-frequencies input) 3))
         (top-3 (map car top-3-pairs)))
        (foldr * 1 top-3)))

(define (get-answer-2 input)
  (let* ((last-3-pairs (take (reverse (get-frequencies input)) 3))
         (last-3 (map car last-3-pairs)))
        (foldr * 1 last-3)))

(test '() (get-frequencies '()))
(test '((1 . 1)) (get-frequencies '(1)))
(test '((1 . 2)) (get-frequencies '(1 1)))
(test '((1 . 1) (2 . 1)) (get-frequencies '(1 2)))
(test '((1 . 3) (2 . 2) (6 . 1)) (get-frequencies '(1 2 1 1 2 6)))

(test 6 (get-answer '(1 2 3)))
(test 6 (get-answer '(1 1 1 2 3)))
(test 186276 (get-answer sample-input))

(test 193050 (get-answer-2 sample-input))

(newline)
(display "Part 1: ")
(display (get-answer puzzle-input))
(newline)

(newline)
(display "Part 2: ")
(display (get-answer-2 puzzle-input))
(newline)
