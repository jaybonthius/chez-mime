(library (mime punycode)
  (export string->punycode)
  (import (chezscheme))

  (define base 36)
  (define tmin 1)
  (define tmax 26)
  (define skew 38)
  (define damp 700)
  (define initial-bias 72)
  (define initial-n 128)

  (define (adapt delta numpoints first?)
    (let loop ([delta (let ([d (quotient delta (if first? damp 2))])
                        (+ d (quotient d numpoints)))]
               [k 0])
      (if (> delta (quotient (* (- base tmin) tmax) 2))
          (loop (quotient delta (- base tmin)) (+ k base))
          (+ k (quotient (* (+ (- base tmin) 1) delta) (+ delta skew))))))

  (define (digit->char d)
    (integer->char (if (< d 26) (+ d 97) (+ d 22))))

  (define (threshold k bias)
    (cond
      [(<= k bias) tmin]
      [(>= k (+ bias tmax)) tmax]
      [else (- k bias)]))

  (define (put-variable-length-integer out q bias)
    (let loop ([q q] [k base])
      (let ([t (threshold k bias)])
        (if (< q t)
            (put-char out (digit->char q))
            (begin
              (put-char out (digit->char (+ t (mod (- q t) (- base t)))))
              (loop (div (- q t) (- base t)) (+ k base)))))))

  ;; Generic arithmetic, so a long input cannot overflow (RFC 3492 section 6.4).
  (define (string->punycode s)
    (unless (string? s) (assertion-violationf 'string->punycode "~s is not a string" s))
    (let* ([points (map char->integer (string->list s))]
           [total (length points)]
           [basic (filter (lambda (c) (< c initial-n)) points)]
           [b (length basic)])
      (call-with-string-output-port
        (lambda (out)
          (for-each (lambda (c) (put-char out (integer->char c))) basic)
          (when (> b 0) (put-char out #\-))
          (let next-point ([n initial-n] [delta 0] [bias initial-bias] [h b])
            (when (< h total)
              (let* ([m (fold-left (lambda (m c) (if (and (>= c n) (< c m)) c m))
                                   #x110000 points)]
                     [delta (+ delta (* (- m n) (+ h 1)))])
                (let scan ([cs points] [delta delta] [bias bias] [h h])
                  (cond
                    [(null? cs) (next-point (+ m 1) (+ delta 1) bias h)]
                    [(< (car cs) m) (scan (cdr cs) (+ delta 1) bias h)]
                    [(= (car cs) m)
                     (put-variable-length-integer out delta bias)
                     (scan (cdr cs) 0 (adapt delta (+ h 1) (= h b)) (+ h 1))]
                    [else (scan (cdr cs) delta bias h)])))))))))
)
