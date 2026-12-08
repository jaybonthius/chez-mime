(define arguments (command-line-arguments))
(define level (string->number (car arguments)))
(define base64-source (cadr arguments))
(define url-source (caddr arguments))
(define object-root (format "build/bench/o~a" level))

(define (ensure-directory d)
  (unless (or (string=? d "") (file-directory? d))
    (ensure-directory (path-parent d))
    (mkdir d)))

(ensure-directory (string-append object-root "/src"))
(ensure-directory (string-append object-root "/base64"))
(ensure-directory (string-append object-root "/url"))
(optimize-level level)
(library-directories
  (list (cons "src" (string-append object-root "/src"))
        (cons base64-source (string-append object-root "/base64"))
        (cons url-source (string-append object-root "/url"))))
(compile-imported-libraries #t)
(compile-file-message #f)

(import (mime))

(define (now-seconds)
  (let ([t (current-time 'time-monotonic)])
    (+ (time-second t) (/ (time-nanosecond t) 1e9))))

(define (random-bytevector n)
  (let ([bv (make-bytevector n)])
    (do ([i 0 (fx+ i 1)]) ((fx= i n) bv)
      (bytevector-u8-set! bv i (random 256)))))

(define (median-seconds thunk)
  (define (run)
    (collect (collect-maximum-generation))
    (let ([t0 (now-seconds)])
      (thunk)
      (- (now-seconds) t0)))
  (run)
  (list-ref (sort < (list (run) (run) (run) (run) (run))) 2))

(define date (make-date 0 5 4 15 7 12 2026 3600))

(define body-text
  (apply string-append
    (make-list 8 "Grüße aus München. The quick brown fox jumps over the lazy dog, again and again.\n")))

(define (small-message i)
  (build-message
    (list (make-address-header "From" (list (make-mailbox "Jörg Müller" "joerg@bücher.example")))
          (make-address-header "To" (list (make-mailbox "Mary Smith" "mary@example.net")))
          (make-text-header "Subject" (format "Réunion numéro ~a: ordre du jour" i))
          (make-text-header "Date" (date->rfc5322-string date))
          (make-message-id-header "Message-ID" (list (make-message-id "bücher.example"))))
    (make-text-part "plain" body-text)))

(define attachment (random-bytevector (* 10 1024 1024)))

(define (large-message)
  (build-message
    (list (make-address-header "From" (list (make-mailbox "Jörg Müller" "joerg@bücher.example")))
          (make-text-header "Date" (date->rfc5322-string date)))
    (make-multipart "mixed"
      (list (make-text-part "plain" body-text)
            (make-attachment "application/octet-stream" "données.bin" attachment)))))

(random-seed 2045)
(printf "optimize-level ~a; median of 5 runs after one warm-up run\n\n" level)
(printf "| Workload | Seconds | Rate |\n|---|---|---|\n")
(let ([s (median-seconds large-message)])
  (printf "| one message with a 10 MB attachment | ~,3f | ~,1f MB/s of attachment |\n"
    s (/ (bytevector-length attachment) s 1e6)))
(flush-output-port)
(let ([s (median-seconds (lambda () (do ([i 0 (fx+ i 1)]) ((fx= i 10000)) (small-message i))))])
  (printf "| 10,000 small messages | ~,3f | ~a messages/s |\n" s (exact (round (/ 10000 s)))))
(printf "\nsmall message: ~a bytes\n" (bytevector-length (small-message 0)))
