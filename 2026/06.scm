(import test srfi-1 (chicken string) (chicken format) (chicken io) digraph)

(define sample '("7-8"
                 "6-9,8"
                 "1-4,6"
                 "5-7,6,2"
                 "9-2,4"
                 "3-1"
                 "8-3"))

(: parse-line (string --> . ((list integer (list-of integer)))))
(define (parse-line line)
  (let* ((parts (string-split line "-"))
         (source (string->number (car parts)))
         (targets (map string->number (string-split (cadr parts) ","))))
    (list source targets)))

(test '(1 (2)) (parse-line "1-2"))
(test '(8 (1 2)) (parse-line "8-1,2"))

(: generate-graph ((list-of string) --> . ((struct digraph))))
(define (generate-graph lines)
  (let ((specs (map parse-line lines))
        (g (make-digraph 'grid "Light grid")))
   (define (add-spec spec)
     (let ((source (car spec))
           (destinations (cadr spec)))
       (add-node! g source source)
       (for-each (lambda (d) (add-node! g d d)) destinations)
       (for-each
        (lambda (dest)
          (add-edge! g (list dest source (format "~A->~A" source dest)))
          (add-edge! g (list source dest (format "~A->~A" dest source))))
        destinations)))

   (for-each add-spec specs)
   g))

(test-group "generate-graph"
            (define g (generate-graph sample))
            (test #t (has-edge g 7 8))
            (test #t (has-edge g 9 6))
            (test #t (has-edge g 6 9))
            (test #f (has-edge g 5 3))
            (test 4 (length (in-edges g 6)))
            (test '() (roots g)))

(define (strip-outer-layer! g)
  (define (is-outer node)
    (let ((n-out (length (out-edges g (car node)))))
      (or (= n-out 2) (= n-out 3))))

  (define (remove node) (remove-node! g (car node)))

  (for-each remove (filter is-outer (nodes g))))

(define (find-center g)
  (if (< (length (nodes g)) 2) (car (nodes g))
      (begin (strip-outer-layer! g)
             (find-center g))))

(define (get-answer-1 input)
  (car (find-center (generate-graph input))))

(test 6 (get-answer-1 sample))

(define puzzle-input (read-lines))

(newline)
(display "Part 1: ")
(display (get-answer-1 puzzle-input))
(newline)
