(import test (chicken io) srfi-1 (scheme base))
(import srfi-13) ; string library
(import streams (streams derived) (streams utils)) ; streams

(: fill-with-pattern (string integer --> . (string)))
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

(: match-with-fragment (string string --> . (boolean)))
(define (match-with-fragment fragment attempt)
  (let ((compare (lambda (c1 c2)
                   (if (wildcard? c1) #t (char=? c1 c2)))))
    (if (not (= (string-length fragment) (string-length attempt))) #f
        (every
         identity
         (map compare (string->list fragment) (string->list attempt))))))

(test-group "match-with-fragment"
            (test #t (match-with-fragment "" ""))
            (test #t (match-with-fragment "a" "a"))
            (test #f (match-with-fragment "a" "b"))
            (test #t (match-with-fragment "?" "b"))
            (test #f (match-with-fragment "a" "?"))
            (test #t (match-with-fragment "a?" "ab"))
            (test #t (match-with-fragment "???b??a" "abababa")))

(: correct-instruction? (string string --> . (boolean)))
(define (correct-instruction? fragment instr)
  (if (string-null? instr) #f
      (let ((attempt (fill-with-pattern instr (string-length fragment))))
        (match-with-fragment fragment attempt))))

(: alphabet (list-of string))
(define alphabet (string->list "roygbv"))

;; stream of all strings made from the alphabet
(define suggestions
  (stream-cons
   ""
   (apply stream-merge
          (lambda (s1 s2) (< (string-length s1) (string-length s2)))
          (map
           (lambda (c)
             (stream-map (lambda (s) (string-append s (string c))) suggestions))
           alphabet))))


(: search (string --> . (string)))
(define (search fragment)
  ;; brute-force search over all instruction permutations
  (stream-car
   (stream-drop-while
    (lambda (s) (not (correct-instruction? fragment s)))
    suggestions)))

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

;; Event the sample takes too long with the brute force method
;(test 16 (sum-instruction-lengths sample-2))


(define puzzle-input (read-lines))

(newline)
(display "Part 1: ")
(display (sum-instruction-lengths puzzle-input))
(newline)

;(define part-2-input (list (foldr string-append "" puzzle-input)))

;; this should work, but prohibitively heavy (exponential in input size)
;(newline)
;(display "Part 2: ")
;(display (sum-instruction-lengths part-2-input))
;(newline)
