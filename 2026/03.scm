(import test srfi-1 (chicken time) (chicken io))

(define-record-type <position>
  (pos x y)
  pos?
  (x pos-x)
  (y pos-y))

(define-type position (struct position))
(: pos (fixnum fixnum --> . (position)))
(: pos-x (position --> . (fixnum)))
(: pos-y (position --> . (fixnum)))

;; helpers for debugging and tests
(: position->string (position --> . (string)))
(define (position->string pos)
  (string-append "pos(" (number->string (pos-x pos)) "," (number->string (pos-y pos)) ")"))

(: position->list (position --> . ((list-of integer))))
(define (position->list pos)
  (list (pos-x pos) (pos-y pos)))

(: pos+ (position position --> . (position)))
(define (pos+ p1 p2)
  (let ((x1 (pos-x p1)) (y1 (pos-y p1))
        (x2 (pos-x p2)) (y2 (pos-y p2)))
    (pos (+ x1 x2) (+ y1 y2))))

(define-type tree-map (vector-of (vector-of boolean)))

(: tree-at (tree-map position --> . (boolean)))
(define (tree-at? map pos)
  (let ((x (pos-x pos)) (y (pos-y pos)) (dim (matrix-dimensions map)))
    (cond ((or (< x 0) (< y 0)) #f)
          ((<= (second dim) y) #f)
          (else (let ((row (vector-ref map y)))
                  (if (<= (first dim) x) #f
                      (vector-ref row x)))))))

(: read-tree-map ((list-of string) --> . (tree-map)))
(define (read-tree-map input)
  (let* ((tree? (lambda (c) (equal? c #\#)))
         (rows (map string->list input))
         (map-row (lambda (row) (list->vector (map tree? row)))))
    (list->vector (map map-row rows))))

(define-type matrix (forall (a) (vector-of (vector-of a))))
(: matrix-dimensions (matrix --> . ((list fixnum fixnum))))
(define (matrix-dimensions matrix)
  (let* ((y (vector-length matrix))
         (x (if (< y 1) 0
                (vector-length (vector-ref matrix 0)))))
    (list x y)))

(define-type square (list position position position position))
(: make-square (position fixnum #!optional fixnum --> . (square)))
(define (make-square p side-1 . side-2)
  (let* ((t (optional side-2 0))
         (s side-1)
         (p1 p)
         (p2 (pos+ p1 (pos s t)))
         (p3 (pos+ p2 (pos (* -1 t) s)))
         (p4 (pos+ p3 (pos (* -1 s) (* -1 t)))))
  (list p1 p2 p3 p4)))

(: tree-square? (tree-map square --> . (boolean)))
(define (tree-square? tree-map square)
  (foldr (lambda (p acc) (and (tree-at? tree-map p) acc)) #t square))

(define-type square-finder (tree-map position --> . ((list-of square))))

(: tree-squares-for-pos square-finder)
(define (tree-squares-for-pos tree-map pos)
  (if (< (vector-length tree-map) 1) '()
      (let* ((x (pos-x pos))
             (y (pos-y pos))
             (dim (matrix-dimensions tree-map))
             (dx (- (first dim) x))
             (dy (- (second dim) y))
             (side (min dx dy))
             (range (iota side 1))
             (potential-squares (map (lambda (side) (make-square pos side)) range)))
        (filter (lambda (s) (tree-square? tree-map s))
                        potential-squares))))

(: rotated-tree-squares-for-pos square-finder)
(define (rotated-tree-squares-for-pos tree-map pos)
  (if (< (vector-length tree-map) 1) '()
      (let* ((x (pos-x pos))
             (y (pos-y pos))
             (dim (matrix-dimensions tree-map))
             (dx (- (first dim) x))
             (dy (- (second dim) y))
             (side (max dx dy))
             (range-1 (iota side 1))
             (range-2 (iota (+ (min side x) 1)))
             (keep? (lambda (s1 s2) (tree-square? tree-map (make-square pos s1 s2))))
             (squares (map (lambda (s1)
                             (filter identity
                                     (map (lambda (s2) (keep? s1 s2))
                                          (filter (lambda (s2) (<= (+ s2 s1) dy))
                                                  range-2))))
                           range-1)))
        (concatenate squares))))

(: count-squares-for-pos (tree-map position square-finder --> . (integer)))
(define (count-squares-for-pos tree-map pos square-finder)
  (length (square-finder tree-map pos)))

(: get-all-positions (tree-map --> . ((list-of position))))
(define (get-all-positions tree-map)
   (let ((dim (matrix-dimensions tree-map)))
     (flatten
      (map (lambda (y)
             (map (lambda (x) (pos x y)) (iota (second dim))))
       (iota (first dim))))))

(: count-all-squares (tree-map square-finder --> . (integer)))
(define (count-all-squares tree-map square-finder)
  (let ((positions (get-all-positions tree-map))
        (count (lambda (p) (count-squares-for-pos tree-map p square-finder))))
    (apply + (map count positions))))


;;; Tests ;;;
(test #t (equal? (pos 1 2) (pos 1 2)))
(test #f (equal? (pos 1 1) (pos 1 2)))
(test (pos 1 2) (pos+ (pos 0 0) (pos 1 2)))

(test '((1 0) (4 1) (3 4) (0 3)) (map position->list (make-square (pos 1 0) 3 1)))
(test '((2 0) (4 2) (2 4) (0 2)) (map position->list (make-square (pos 2 0) 2 2)))
(test '((4 0) (6 4) (2 6) (0 2)) (map position->list (make-square (pos 4 0) 2 4)))

(test #f (tree-at? #() (pos 1 2)))
(test #f (tree-at? #(#()) (pos 1 2)))
(test #f (tree-at? #(#(#f #f)) (pos 1 2)))
(test #f (tree-at? #(#(#f #f) #(#f #f)) (pos 1 2)))
(test #t (tree-at? #(#(#t #f) #(#f #f)) (pos 0 0)))
(test #f (tree-at? #(#(#t #f) #(#f #f)) (pos 0 1)))

(test #t (tree-square? #(#(#t #t) #(#t #t)) (make-square (pos 0 0) 1)))
(test #t (tree-square? #(#(#t #f #t) #(#f #f #f) #(#t #f #t)) (make-square (pos 0 0) 2)))
(test #f (tree-square? #(#(#t #f #t) #(#f #f #f) #(#t #f #f)) (make-square (pos 0 0) 2)))
(test #f (tree-square? #(#(#t #f #t) #(#f #f #f) #(#f #f #t)) (make-square (pos 0 0) 2)))
(test #f (tree-square? #(#(#f #f #t) #(#f #f #f) #(#t #f #t)) (make-square (pos 0 0) 2)))
(test #f (tree-square? #(#(#t #f #t) #(#f #f #f) #(#t #f #f)) (make-square (pos 0 0) 1)))
(test #t (tree-square? #(#(#t #t #t) #(#t #t #f) #(#t #f #f)) (make-square (pos 0 0) 1)))
(test #f (tree-square? #(#(#t #f #t) #(#f #f #f) #(#t #f #t)) (make-square (pos 1 1) 1)))
(test #t (tree-square? #(#(#f #f #t) #(#f #t #t) #(#t #t #t)) (make-square (pos 1 1) 1)))

(test 0 (count-squares-for-pos #() (pos 1 2) tree-squares-for-pos))
(test 0 (count-squares-for-pos #(#(#f)) (pos 0 0) tree-squares-for-pos))
(test 0 (count-squares-for-pos #(#(#t)) (pos 0 0) tree-squares-for-pos))
(test 1 (count-squares-for-pos #(#(#t #t) #(#t #t)) (pos 0 0) tree-squares-for-pos))
(test 2 (count-squares-for-pos #(#(#t #t #t) #(#t #t #t) #(#t #t #t)) (pos 0 0) tree-squares-for-pos))
(test 1 (count-squares-for-pos #(#(#t #t #t) #(#f #f #f) #(#t #t #t)) (pos 0 0) tree-squares-for-pos))
(test 0 (count-squares-for-pos #(#(#t #t #t) #(#f #f #f) #(#f #t #t)) (pos 0 0) tree-squares-for-pos))

(define sample-1 '("#...#" "....." "....." "....." "#...#"))
(define sample-2 '("#.###" ".##.#" "##.##" ".#.#." ".##.#"))
(define sample-3 '(".#..#" "....." "....." ".#..#" "....."))
(define sample-4 '("#..#" ".##." ".##." "#..#"))
(define sample-10 '("#####" "#####" "#####" "#####" "#####"))

(test 1 (count-all-squares (read-tree-map sample-1) tree-squares-for-pos))
(test 1 (count-all-squares (read-tree-map sample-2) tree-squares-for-pos))
(test 1 (count-all-squares (read-tree-map sample-3) tree-squares-for-pos))
(test 2 (count-all-squares (read-tree-map sample-4) tree-squares-for-pos))
(test 30 (count-all-squares (read-tree-map sample-10) tree-squares-for-pos))

(define sample-5 '(".#..." "....#" "....." "#...." "...#."))
(define sample-6 '("#.###" ".##.#" "##.##" ".#.#." ".##.#"))
(define sample-7 '("#..#..#" "......." "......." "#..#..#" "......." "......." "#..#..#"))
(define sample-8 '("..#...." "....#.." ".#....#" "...#..." "#....#." "..#...." "....#.."))
(define sample-9 '("#######" "#######" "#######" "#######" "#######" "#######" "#######"))
(test 1 (count-all-squares (read-tree-map sample-1) rotated-tree-squares-for-pos))
(test 1 (count-all-squares (read-tree-map sample-5) rotated-tree-squares-for-pos))
(test 5 (count-all-squares (read-tree-map sample-6) rotated-tree-squares-for-pos))
(test 6 (count-all-squares (read-tree-map sample-7) rotated-tree-squares-for-pos))
(test 6 (count-all-squares (read-tree-map sample-8) rotated-tree-squares-for-pos))
(test 196 (count-all-squares (read-tree-map sample-9) rotated-tree-squares-for-pos))


;;; Puzzle ;;;
(define puzzle-input (read-tree-map (read-lines)))
(define (get-answer-1) (count-all-squares puzzle-input tree-squares-for-pos))
(define (get-answer-2) (count-all-squares puzzle-input rotated-tree-squares-for-pos))

(newline)
(display "Part 1: ")
(display (get-answer-1))
(newline)

(newline)
(display "Part 2: ")
(display (get-answer-2))
(newline)
