(import test srfi-1 (chicken io))

(define-record-type <position>
  (pos x y)
  pos?
  (x pos-x)
  (y pos-y))

(define-type position (struct position))
(: position->string (position --> . (string)))
(define (position->string pos)
  (string-append "pos(" (number->string (pos-x pos)) "," (number->string (pos-y pos)) ")"))

(: position->list (position --> . ((list-of integer))))
(define (position->list pos)
  (list (pos-x x) (pos-y y)))

(: pos+ (position position --> . (position)))
(define (pos+ p1 p2)
  (let ((x1 (pos-x p1)) (y1 (pos-y p1))
        (x2 (pos-x p2)) (y2 (pos-y p2)))
    (pos (+ x1 x2) (+ y1 y2))))

(define-type tree-map (vector-of (vector-of boolean)))

(: tree-at (tree-map position --> . (boolean)))
(define (tree-at? map pos)
  (let ((x (pos-x pos)) (y (pos-y pos)))
    (if (<= (vector-length map) y) #f
        (let ((row (vector-ref map y)))
          (if (<= (vector-length row) x) #f
              (vector-ref row x))))))

(: read-tree-map ((list-of string) --> . (tree-map)))
(define (read-tree-map input)
  (let* ((tree? (lambda (c) (equal? c #\#)))
         (rows (map string->list input))
         (map-row (lambda (row) (list->vector (map tree? row)))))
    (list->vector (map map-row rows))))

(: tree-map-dimensions (tree-map --> . ((list fixnum fixnum))))
(define (tree-map-dimensions tree-map)
  (let* ((y (vector-length tree-map))
         (x (if (< y 1) 0
                (vector-length (vector-ref tree-map 0)))))
    (list x y)))

(define-type square (list position position position position))
(: make-square (position integer --> . (square)))
(define (make-square p side)
  (list p
        (pos+ p (pos 0 side))
        (pos+ p (pos side 0))
        (pos+ p (pos side side))))

(: tree-square? (tree-map square --> . (boolean)))
(define (tree-square? tree-map square)
  (foldr (lambda (p acc) (and (tree-at? tree-map p) acc)) #t square))

(: tree-squares-for-pos (tree-map position --> . ((list-of square))))
(define (tree-squares-for-pos tree-map pos)
  (if (< (vector-length tree-map) 1) '()
      (let* ((x (pos-x pos))
             (y (pos-y pos))
             (dim (tree-map-dimensions tree-map))
             (dx (- (first dim) x))
             (dy (- (second dim) y))
             (side (min dx dy))
             (range (iota side 1))
             (potential-squares (map (lambda (side) (make-square pos side)) range)))
        (filter (lambda (s) (tree-square? tree-map s))
                        potential-squares))))


(: count-squares-for-pos (tree-map position --> . (integer)))
(define (count-squares-for-pos tree-map pos)
  (length (tree-squares-for-pos tree-map pos)))

(: get-all-positions (tree-map --> . ((list-of position))))
(define (get-all-positions tree-map)
   (let ((dimensions (tree-map-dimensions tree-map)))
     (flatten
      (map
       (lambda (y)
         (map (lambda (x) (pos x y)) (iota (second dimensions))))
       (iota (first dimensions))))))

(: count-all-squares (tree-map --> . (integer)))
(define (count-all-squares tree-map)
  (let ((positions (get-all-positions tree-map))
        (count (lambda (p) (count-squares-for-pos tree-map p))))
    (apply + (map count positions))))


;;; Tests ;;;
(test #t (equal? (pos 1 2) (pos 1 2)))
(test #f (equal? (pos 1 1) (pos 1 2)))
(test (pos 1 2) (pos+ (pos 0 0) (pos 1 2)))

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

(test 0 (count-squares-for-pos #() (pos 1 2)))
(test 0 (count-squares-for-pos #(#(#f)) (pos 0 0)))
(test 0 (count-squares-for-pos #(#(#t)) (pos 0 0)))
(test 1 (count-squares-for-pos #(#(#t #t) #(#t #t)) (pos 0 0)))
(test 2 (count-squares-for-pos #(#(#t #t #t) #(#t #t #t) #(#t #t #t)) (pos 0 0)))
(test 1 (count-squares-for-pos #(#(#t #t #t) #(#f #f #f) #(#t #t #t)) (pos 0 0)))
(test 0 (count-squares-for-pos #(#(#t #t #t) #(#f #f #f) #(#f #t #t)) (pos 0 0)))

(define sample-1 '("#...#" "....." "....." "....." "#...#"))
(define sample-2 '("#.###" ".##.#" "##.##" ".#.#." ".##.#"))
(define sample-3 '(".#..#" "....." "....." ".#..#" "....."))
(define sample-4 '("#..#" ".##." ".##." "#..#"))
(define sample-10 '("#####" "#####" "#####" "#####" "#####"))

(test 1 (count-all-squares (read-tree-map sample-1)))
(test 1 (count-all-squares (read-tree-map sample-2)))
(test 1 (count-all-squares (read-tree-map sample-3)))
(test 2 (count-all-squares (read-tree-map sample-4)))
(test 30 (count-all-squares (read-tree-map sample-10)))


;;; Puzzle ;;;
(define puzzle-input (read-tree-map (read-lines)))
(define (get-answer-1) (count-all-squares puzzle-input))

(newline)
(display "Part 1: ")
(display (get-answer-1))
(newline)
