(import test (chicken io) (chicken sort))
(import srfi-13) ; Strings

(define field "roygbv")
(define field-size (string-length field))

(define (pos-in-field field instr)
  (string-index field (lambda (f) (equal? instr f))))

(: distance-to-next (integer list --> . (integer)))
(define (distance-to-next d-travelled remaining-program)
  (assert (not (null? remaining-program))) ;; handled by calling code, sanity check
  (let* ((field-pos (modulo d-travelled field-size))
         (instr (car remaining-program))
         (next-pos (pos-in-field field instr)))
    (if (< field-pos next-pos) (- next-pos field-pos)
        (+ (- field-size field-pos) next-pos))))

(: step (integer list --> . (integer)))
(define (step d remaining-program)
  (if (null? remaining-program) d
      (let ((d-next (distance-to-next d remaining-program)))
        (step (+ d d-next) (cdr remaining-program)))))

(define (distance program)
  (step 0 (string->list program)))

(define (maximize program)
  (let* ((pl (string->list program))
         (sort-field "rvbgyo")
         (sorted (sort
                  pl
                  (lambda (i1 i2) (<
                                   (pos-in-field sort-field i1)
                                   (pos-in-field sort-field i2))))))
    (string-join (map string sorted) "")))

(define (max-distance program)
  (distance (maximize program)))

;;; Tests ;;;
;(test 0 (distance-to-next 0 '()))
(test 6 (distance-to-next 0 (string->list "r")))
(test 1 (distance-to-next 0 (string->list "o")))

(test 0 (distance ""))
(test 1 (distance "o"))
(test 16 (distance "obbvb"))
(test 11 (distance "roygbv"))
(test 30 (distance "vbgyor"))
(test 35 (distance "vvvvvv"))

(test "r" (maximize "r"))
(test "rby" (maximize "ryb"))
(test "rrbbyy" (maximize "rybryb"))
(test "rvvvbg" (maximize "vrvbvg"))

(test 0 (max-distance ""))
(test 6 (max-distance "r"))
(test 32 (max-distance "rybryb"))
(test 33 (max-distance "vrvbvg"))
(test 55 (max-distance "groovyyoyo"))
(test 103 (max-distance "roygbvroygbvroygbv"))

;;; Answers ;;;
(define puzzle-input (car (read-lines)))
(define (get-answer-1) (distance puzzle-input))
(define (get-answer-2) (max-distance puzzle-input))

(newline)
(display "Part 1: ")
(display (get-answer-1))
(newline)

(newline)
(display "Part 2: ")
(display (get-answer-2))
(newline)
