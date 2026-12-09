(import test srfi-1
        (scheme base)
        (chicken string)
        (chicken number-vector)
        srfi-113
        srfi-128
        (sequences utils))

(define-type button
  (or (list 'insert integer)
      (list '* integer)
      (list '/ integer)
      (list '-> integer integer)
      (list 'oct)
      (list 'bksp)))

(: press-button (integer button --> . (integer)))
(define (press-button current-value button)
  (let* ((n current-value)
         (v (cdr button))
         (n-string (number->string n)))
    (case (car button)
      ('insert
       (if (= n 0) (car v)
       (+ (* 10 n) (car v))))
      ('* (* n (car v)))
      ('/ (quotient n (car v)))
      ('->
       (string->number
        (string-translate n-string
                          (number->string (car v))
                          (number->string (cadr v)))))
      ('oct (string->number (number->string n 8)))
      ('bksp (let ((len (string-length n-string)))
               (if (< len 2)
                   0
                   (string->number (substring n-string 0 (- len 1)))))))))

(test-group "press-button"
            (test 1 (press-button 0 '(insert 1)))
            (test 11 (press-button 1 '(insert 1)))
            (test 0 (press-button 0 '(* 9)))
            (test 9 (press-button 1 '(* 9)))
            (test 0 (press-button 1 '(/ 9)))
            (test 5 (press-button 25 '(/ 5)))
            (test 1 (press-button 0 '(-> 0 1)))
            (test 111 (press-button 101 '(-> 0 1)))
            (test 173 (press-button 123 '(oct)))
            (test 255 (press-button 173 '(oct)))
            (test 0 (press-button 2 '(bksp)))
            (test 25 (press-button 255 '(bksp))))

(define (parse-button input)
  (let ((op (string-translate* input '(("[" . "") ("]" . "")))))
    (cond
     ((string->number op) (list 'insert (string->number op)))
     ((char=? (string-ref op 0) #\*) (list '* (string->number (substring op 1))))
     ((char=? (string-ref op 0) #\/) (list '/ (string->number (substring op 1))))
     ((substring=? op "->" 1 0 2)
      (let* ((numbers (map string->number (string-split op "->"))))
             ;(v ((car numbers) . (cdr numbers))))
        (cons '-> numbers)))
     ((string=? op "oct") '(oct))
     ((string=? op "bksp") '(bksp)))))

(test-group "parse-button"
            (test '(insert 9) (parse-button "[9]"))
            (test '(* 5) (parse-button "[*5]"))
            (test '(/ 3) (parse-button "[/3]"))
            (test '(-> 1 2) (parse-button "[1->2]"))
            (test '(oct) (parse-button "[oct]"))
            (test '(bksp) (parse-button "[bksp]")))

(define (gen-combinations alphabet depth)
  (if (= depth 0) (map list alphabet)
      (let* ((combinations (gen-combinations alphabet (- depth 1)))
             (new-comb (foldr
                        (lambda (a acc)
                          (append acc
                                  (map (lambda (b) (cons a b)) combinations)))
                        '()
                        alphabet)))
        (append combinations new-comb))))

(test '((a) (b)) (gen-combinations '(a b) 0))
(test '((a) (b) (b a) (b b) (a a) (a b)) (gen-combinations '(a b) 1))

(define (get-buttons input)
  (map parse-button (string-split input " ")))

(test '() (get-buttons ""))
(test '((oct) (bksp)) (get-buttons "[oct] [bksp]"))

(define (sum-button-outputs buttons)
  (let* ((button-combinations (gen-combinations buttons 2))
         (enter-combo (lambda (bc) (foldr (flip press-button) 0 bc)))
         (results (map enter-combo button-combinations))
         (unique-results (unique (sort results <))))
    (fold + 0 unique-results)))

(test 0 (sum-button-outputs '()))

(define max-number 10000)

;; includes mutations
(define (sum-button-outputs-2 buttons max-depth)
  (letrec*
      ((values (make-u8vector max-number 0)) ;; state
       (range (iota max-number))
       (can-press
        (lambda (button i)
          (or (= i 0)
              (= (u8vector-ref values i) 1))))
       (press
        (lambda (button i)
          (let ((v (press-button i button)))
            (and (< v max-number)
                 (u8vector-set! values v 1)))))
       (try-all-buttons
        (lambda (depth)
          (if (> depth max-depth) values
              (begin
                (for-each
                 (lambda (button)
                   (for-each
                    (lambda (i)
                      (and (can-press button i)
                           (press button i)))
                    range))
                 buttons)
                (try-all-buttons (+ depth 1)))))))
    (try-all-buttons 0)
    (foldr
     (lambda (i sum)
       (if (= 1 (u8vector-ref values i)) (+ i sum) sum))
     0
     range)))

(test 0 (sum-button-outputs-2 '() 1))
(test (+ 1 11 111 1111) (sum-button-outputs-2 '((insert 1)) 4))

(define sample "[9] [*9] [/2] [1->9] [oct] [bksp]")
(test 4268 (sum-button-outputs (get-buttons sample)))
(test 35332647 (sum-button-outputs-2 (get-buttons sample) 6))

(define puzzle-input "[*5] [6] [0->9] [/3] [1->9] [bksp] [oct] [*6] [7]")

(newline)
(display "Part 1: ")
(display (sum-button-outputs (get-buttons puzzle-input)))
(newline)

(newline)
(display "Part 2: ")
(display (sum-button-outputs-2 (get-buttons puzzle-input) 6))
(newline)
