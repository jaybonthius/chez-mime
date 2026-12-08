(import (chezscheme) (test) (mime))

(define (repeat n s)
  (call-with-string-output-port
    (lambda (port) (do ([k 0 (fx+ k 1)]) ((fx= k n)) (put-string port s)))))

(define (distinct-ideographs n)
  (let ([s (make-string n)])
    (do ([k 0 (fx+ k 1)]) ((fx= k n) s)
      (string-set! s k (integer->char (fx+ #x4E00 (fxmod k 20000)))))))

;; CPU time outside the collector, whose share grows with the heap and
;; would hide whether the library's own work is linear.
(define (best-seconds thunk repeats)
  (define (seconds time) (+ (time-second time) (/ (time-nanosecond time) 1e9)))
  (let loop ([k 0] [best #f])
    (if (fx= k 3)
        best
        (begin
          (collect (collect-maximum-generation))
          (let ([before (statistics)])
            (do ([r 0 (fx+ r 1)]) ((fx= r repeats)) (thunk))
            (let* ([used (sstats-difference (statistics) before)]
                   [t (- (seconds (sstats-cpu used)) (seconds (sstats-gc-cpu used)))])
              (loop (fx+ k 1) (if best (min best t) t))))))))

;; Enough repeats that the small input takes 5 ms, well above the clock's
;; resolution.
(define (repeats-for thunk)
  (let loop ([repeats 1])
    (if (or (>= (best-seconds thunk repeats) 0.005) (fx>= repeats 4096))
        repeats
        (loop (fx* repeats 2)))))

(define (refused-or-built thunk)
  (guard (c [(invalid-mime-value? c) #f]) (thunk)))

;; Input sixteen times as large takes less than 64 times as long: linear time
;; takes about 16 times, quadratic about 256, and 64 leaves a factor of four
;; each way for noise and for the large input outgrowing the processor's
;; caches.
(define (check-linear name build make-input n)
  (let* ([small (make-input n)]
         [large (make-input (* 16 n))]
         [repeats (repeats-for (lambda () (refused-or-built (lambda () (build small)))))]
         [small-seconds (best-seconds (lambda () (refused-or-built (lambda () (build small)))) repeats)]
         [large-seconds (best-seconds (lambda () (refused-or-built (lambda () (build large)))) repeats)]
         [ratio (/ large-seconds small-seconds)])
    (unless (< ratio 64)
      (printf "~a: ~a chars in ~,4f s, ~a chars in ~,4f s, ~a times each\n"
        name (string-length small) small-seconds (string-length large) large-seconds repeats))
    (check (< ratio 64))))

(define (subject text) (make-text-header "Subject" text))

(define (address-domain domain) (make-mailbox #f (string-append "a@" domain)))

(define (display-name name) (make-address-header "To" (list (make-mailbox name "a@example.com"))))

(define required-headers
  (list (make-address-header "From" (list (make-mailbox #f "a@example.com")))
        (make-text-header "Date" (date->rfc5322-string (make-date 0 0 0 0 1 1 2000 0)))))

(define (attachment-named filename)
  (build-message required-headers (make-attachment "text/plain" filename (bytevector))))

(define n 5000)

(test "long subjects"
  (check-linear "non-ASCII words" subject (lambda (k) (repeat k "\xE9; ")) n)
  (check-linear "ASCII words" subject (lambda (k) (repeat k "a ")) n)
  (check-linear "one long non-ASCII word" subject (lambda (k) (repeat k "\xE9;")) n)
  (check-linear "a white-space run before a non-ASCII word"
    subject (lambda (k) (string-append "a" (repeat k " ") "\xE9;")) n)
  (check-linear "a white-space run before an ASCII word"
    subject (lambda (k) (string-append "a" (repeat k " ") "b")) n))

(test "long domains"
  (check-linear "many labels" address-domain (lambda (k) (string-append (repeat k "a.") "com")) n)
  (check-linear "many non-ASCII labels" address-domain (lambda (k) (string-append (repeat k "\xE9;.") "com")) n)
  (check-linear "a long label of distinct characters" address-domain
    (lambda (k) (string-append (distinct-ideographs k) ".com")) n))

(test "long display names and filenames"
  (check-linear "non-ASCII words" display-name (lambda (k) (repeat k "\xE9; ")) n)
  (check-linear "quoted characters" display-name (lambda (k) (repeat k "\\")) n)
  (check-linear "a filename" attachment-named (lambda (k) (repeat k "\xE9;")) n))
