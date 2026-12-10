(import (chezscheme) (mime))

(define cases-file (car (command-line-arguments)))
(define results-file (cadr (command-line-arguments)))

(define (header spec)
  (case (car spec)
    [(text) (make-text-header (cadr spec) (caddr spec))]
    [(address)
     (make-address-header (cadr spec)
       (map (lambda (m) (make-mailbox (car m) (cadr m))) (caddr spec)))]
    [(message-ids) (make-message-id-header (cadr spec) (caddr spec))]
    [(new-message-id) (make-message-id-header (cadr spec) (list (make-message-id (caddr spec))))]
    [(date)
     (let ([instant (caddr spec)])
       (make-date-header (cadr spec)
         (time-utc->date (make-time 'time-utc (car instant) (cadr instant)) (caddr instant))))]
    [else (errorf 'header "unknown header spec ~s" spec)]))

(define (body spec)
  (case (car spec)
    [(text) (make-text-part (cadr spec) (caddr spec))]
    [(attachment) (make-attachment (cadr spec) (caddr spec) (cadddr spec))]
    [(multipart) (make-multipart (cadr spec) (map body (caddr spec)))]
    [(message)
     (if (caddr spec)
         (make-message-part (cadr spec) (caddr spec))
         (make-message-part (cadr spec)))]
    [(built) (make-message-part (build (cadr spec)) (caddr spec))]
    [else (errorf 'body "unknown body spec ~s" spec)]))

(define (build spec) (build-message (map header (car spec)) (body (cadr spec))))

(define (condition->string c)
  (format "~a|~a|~s"
    (cond [(invalid-mime-value? c) "invalid"] [(assertion-violation? c) "assertion"] [else "other"])
    (if (message-condition? c) (condition-message c) "")
    (if (irritants-condition? c) (condition-irritants c) '())))

(define (put-record port kind bytes)
  (put-bytevector port (string->utf8 (format "~a ~a\n" kind (bytevector-length bytes))))
  (put-bytevector port bytes))

(call-with-port (open-file-output-port results-file (file-options no-fail))
  (lambda (port)
    (for-each
      (lambda (spec)
        (guard (c [#t (put-record port "err" (string->utf8 (condition->string c)))])
          (put-record port "eml" (build spec))))
      (call-with-input-file cases-file read))))
