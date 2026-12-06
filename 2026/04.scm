(import test (chicken io) srfi-1 (scheme base))
(import srfi-13) ; string library
(import streams)

(: fill-with-pattern (string fixnum --> . (string)))
(define (fill-with-pattern pattern length)
  (do ((result "" (string-append result pattern)))
      ((> (string-length result) length)
       (substring (string-append result pattern) 0 length))))

(test-group "fill-with-pattern"
            (test "" (fill-with-pattern "abc" 0))
            (test "a" (fill-with-pattern "abc" 1))
            (test "ab" (fill-with-pattern "abc" 2))
            (test "abc" (fill-with-pattern "abc" 3))
            (test "abcabc" (fill-with-pattern "abc" 6))
            (test "abcabcab" (fill-with-pattern "abc" 8))
            (test "abcabcabc" (fill-with-pattern "abc" 9)))

(: wildcard (char --> . (boolean)))
(define (wildcard? c) (equal? c #\?))

(: compare (char char --> . (boolean)))
(define (compare-instructions c1 c2)
  (if (wildcard? c1) #t (char=? c1 c2)))

(: match-with-fragment (string string --> . (boolean)))
(define (match-with-fragment fragment attempt)
  (if (not (= (string-length fragment) (string-length attempt))) #f
      (every
       identity
       (map compare-instructions (string->list fragment) (string->list attempt)))))

(test-group "match-with-fragment"
            (test #t (match-with-fragment "" ""))
            (test #t (match-with-fragment "a" "a"))
            (test #f (match-with-fragment "a" "b"))
            (test #t (match-with-fragment "?" "b"))
            (test #f (match-with-fragment "a" "?"))
            (test #t (match-with-fragment "a?" "ab"))
            (test #t (match-with-fragment "???b??a" "abababa")))

(: valid-instruction? (string (or string boolean) --> . (boolean)))
(define (valid-instruction? fragment instr)
  (if (or (not instr) (string-null? instr)) #f
      (let ((attempt (fill-with-pattern instr (string-length fragment))))
        (match-with-fragment fragment attempt))))

(: fragment-chunks (string fixnum --> . ((list-of string))))
(define (fragment-chunks fragment length)
  (unfold
   (lambda (c) (= (string-length c) 0))
   (lambda (f) (if (< (string-length f) length) (string-pad-right f length #\?) (string-take f length)))
   (lambda (f) (string-drop f (min length (string-length f))))
   fragment))

(test-group "fragment-chunks"
            (test '("ab") (fragment-chunks "ab" 2))
            (test '("a" "b") (fragment-chunks "ab" 1))
            (test '("ab" "c?") (fragment-chunks "abc" 2))
            (test '("ab" "cd") (fragment-chunks "abcd" 2)))

(: merge-chunks ((or string boolean) (or string boolean) --> . ((or string boolean))))
(define (merge-chunks prev next)
  (if (or (not prev) (not next)) #f
      (let ((merged
             (map
              (lambda (p n)
                (cond
                 ((wildcard? p) n)
                 ((wildcard? n) p)
                 ((char=? p n) p)
                 (else #f)))
              (string->list prev)
              (string->list next))))
        (if (every char? merged) (list->string merged)
            #f))))

(test-group "merge-chunks"
            (test #f (merge-chunks #f "a"))
            (test #f (merge-chunks "a" "b"))
            (test "a" (merge-chunks "a" "a"))
            (test "a" (merge-chunks "?" "a"))
            (test "a" (merge-chunks "a" "?"))
            (test "ab" (merge-chunks "a?" "?b"))
            (test #f (merge-chunks "a?c" "b?c")))

(: fold-chunks ((list-of string) --> . ((or string boolean))))
(define (fold-chunks chunks)
  (fold merge-chunks (car chunks) (cdr chunks)))

(test-group "fold-chunks"
            (test "a" (fold-chunks '("a")))
            (test "a" (fold-chunks '("a" "a")))
            (test "a" (fold-chunks '("a" "a" "?")))
            (test "aa" (fold-chunks '("aa" "?a")))
            (test "aa" (fold-chunks '("?a" "a?")))
            (test "?a" (fold-chunks '("?a" "?a"))))


(: generate-instruction (string fixnum --> . (string)))
(define (generate-instruction fragment length)
  (let* ((chunks (fragment-chunks fragment length))
         (instr (fold-chunks chunks)))
    (if (not instr) instr
        (string-map
         (lambda (c) (if (wildcard? c) #\r c))
         instr))))

(test-group "generate-instruction"
            (test "a" (generate-instruction "aa?" 1))
            (test "aa" (generate-instruction "aa?" 2))
            (test "aar" (generate-instruction "aa?" 3))
            (test "vr" (generate-instruction "?rv" 2))
            (test "abc" (generate-instruction "ab?abc" 3)))


(: search (string --> . (string)))
(define (search fragment)
  (stream-car
   (stream-drop-while
    (lambda (instr) (not (valid-instruction? fragment instr)))
    (stream-map
     (lambda (l) (generate-instruction fragment l))
     (list->stream (iota (string-length fragment) 1))))))

(define (sum-instruction-lengths fragments)
  (foldr + 0 (map (lambda (f) (string-length (search f))) fragments)))

(test-group "search"
            (test "r" (search "r"))
            (test "o" (search "o"))
            (test "r" (search "?"))
            (test "rgb" (search "rgbrgbrgbr"))
            (test "vr" (search "?rv"))
            (test "b" (search "??b?????")))

(define sample-1 '("rgbrgbrgbr"
                   "?rv"
                   "o??v???y"
                   "??bg?v??"
                   "??b?????"
                   "???"))
(test 16 (sum-instruction-lengths sample-1))

(define sample-2 '("rro???g?g?????r???????g???yy?v?o???vb?g???y??v?or????r?o????????r??v?r"))

(test 16 (sum-instruction-lengths sample-2))

(define puzzle-input (read-lines))

(newline)
(display "Part 1: ")
(display (sum-instruction-lengths puzzle-input))
(newline)

(define part-2-input (list (foldr string-append "" puzzle-input)))

(newline)
(display "Part 2: ")
(display (sum-instruction-lengths part-2-input))
(newline)
