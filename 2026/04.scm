(import test (chicken io) srfi-1 (scheme base))
(import srfi-13) ; string library
(import streams)

(: fill-with-pattern (string fixnum --> . (string)))
;;; Create string witg repeating pattern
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
;;; Check if an attempt at an instruction matches the fragment
(define (matches-fragment? fragment attempt)
  (let ((compare (lambda (c1 c2) (if (wildcard? c1) #t (char=? c1 c2)))))
    (if (not (= (string-length fragment) (string-length attempt))) #f
        (every
         identity
         (map compare (string->list fragment) (string->list attempt))))))

(test-group "matches-fragment?"
            (test #t (matches-fragment? "" ""))
            (test #t (matches-fragment? "a" "a"))
            (test #f (matches-fragment? "a" "b"))
            (test #t (matches-fragment? "?" "b"))
            (test #f (matches-fragment? "a" "?"))
            (test #t (matches-fragment? "a?" "ab"))
            (test #t (matches-fragment? "???b??a" "abababa")))

(: valid-instruction? (string (or string boolean) --> . (boolean)))
;; Check if an instruction is valid for a given fragment
(define (valid-instruction? fragment instr)
  (if (or (not instr) (string-null? instr)) #f
      (let ((attempt (fill-with-pattern instr (string-length fragment))))
        (matches-fragment? fragment attempt))))

(: fragment->chunks (string fixnum --> . ((list-of string))))
;;; Split a fragment into chunks of given length, pad with '?' in the last chunk, if necessary
(define (fragment->chunks fragment length)
  (unfold
   (lambda (c) (= (string-length c) 0))
   (lambda (f) (if (< (string-length f) length) (string-pad-right f length #\?) (string-take f length)))
   (lambda (f) (string-drop f (min length (string-length f))))
   fragment))

(test-group "fragment->chunks"
            (test '("ab") (fragment->chunks "ab" 2))
            (test '("a" "b") (fragment->chunks "ab" 1))
            (test '("ab" "c?") (fragment->chunks "abc" 2))
            (test '("ab" "cd") (fragment->chunks "abcd" 2)))

(: chunks->instruction ((list-of string) --> . ((or string boolean))))
;;; Construct an instrucion based on a bunch of chunks
;;; returns #f if chunks incompatible
(define (chunks->instruction chunks)
  (let ((merge
         (lambda (prev next)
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
                     #f))))))
    (fold merge (car chunks) (cdr chunks))))

(test-group "chunks->instruction"
            (test "a" (chunks->instruction '("a")))
            (test "a" (chunks->instruction '("a" "a")))
            (test "a" (chunks->instruction '("a" "a" "?")))
            (test "aa" (chunks->instruction '("aa" "?a")))
            (test "aa" (chunks->instruction '("?a" "a?")))
            (test "?a" (chunks->instruction '("?a" "?a"))))


(: generate-instruction (string fixnum --> . (string)))
;;; Try to generate an instruction of given length for a fragment
;;; Returns instruction or #f if not possible
(define (generate-instruction fragment length)
  (let* ((chunks (fragment->chunks fragment length))
         (instr (chunks->instruction chunks)))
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
;;; Find the shortest instruction that could construct the given fragment
(define (search fragment)
  (stream-car
   (stream-drop-while
    (lambda (instr) (not (valid-instruction? fragment instr)))
    (stream-map
     (lambda (l) (generate-instruction fragment l))
     (list->stream (iota (string-length fragment) 1))))))

;;; Sum length of instructions for list of fragments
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
