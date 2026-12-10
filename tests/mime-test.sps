(import (chezscheme) (test) (base64) (mime))

;; Decoders written here from the RFCs, independently of the library, so that
;; a round trip cannot hide one mistake made twice.

(define (hex-value c)
  (let ([n (char->integer (char-upcase c))])
    (if (<= 48 n 57) (- n 48) (+ 10 (- n 65)))))

(define (split-lines s)
  (let loop ([i 0] [start 0] [lines '()])
    (cond
      [(>= (+ i 1) (string-length s))
       (reverse (if (< start (string-length s)) (cons (substring s start (string-length s)) lines) lines))]
      [(and (char=? (string-ref s i) #\return) (char=? (string-ref s (+ i 1)) #\newline))
       (loop (+ i 2) (+ i 2) (cons (substring s start i) lines))]
      [else (loop (+ i 1) start lines)])))

(define (quoted-printable-decode s)
  (let-values ([(out extract) (open-bytevector-output-port)])
    (let loop ([i 0])
      (when (< i (string-length s))
        (let ([c (string-ref s i)])
          (cond
            [(and (char=? c #\=) (char=? (string-ref s (+ i 1)) #\return)) (loop (+ i 3))]
            [(char=? c #\=)
             (put-u8 out (+ (* 16 (hex-value (string-ref s (+ i 1)))) (hex-value (string-ref s (+ i 2)))))
             (loop (+ i 3))]
            [else (put-u8 out (char->integer c)) (loop (+ i 1))]))))
    (extract)))

(define (q-decode s)
  (let-values ([(out extract) (open-bytevector-output-port)])
    (let loop ([i 0])
      (when (< i (string-length s))
        (let ([c (string-ref s i)])
          (cond
            [(char=? c #\_) (put-u8 out 32) (loop (+ i 1))]
            [(char=? c #\=)
             (put-u8 out (+ (* 16 (hex-value (string-ref s (+ i 1)))) (hex-value (string-ref s (+ i 2)))))
             (loop (+ i 3))]
            [else (put-u8 out (char->integer c)) (loop (+ i 1))]))))
    (extract)))

(define (encoded-word? w)
  (let ([n (string-length w)])
    (and (> n 12)
         (string=? (substring w 0 8) "=?UTF-8?")
         (string=? (substring w (- n 2) n) "?=")
         (memv (string-ref w 8) '(#\Q #\B))
         (char=? (string-ref w 9) #\?))))

(define (decode-encoded-word w)
  (let ([text (substring w 10 (- (string-length w) 2))])
    (if (char=? (string-ref w 8) #\Q) (q-decode text) (base64->bytevector text))))

(define (unfold s)
  (let loop ([lines (split-lines s)] [acc ""])
    (if (null? lines) acc (loop (cdr lines) (string-append acc (car lines))))))

;; RFC 2047 section 6.2: white space between two encoded words is dropped.
(define (decode-unstructured value)
  (let loop ([i 0] [acc ""] [after-encoded? #f] [pending ""])
    (if (= i (string-length value))
        (string-append acc pending)
        (let* ([space-end (let skip ([j i])
                            (if (and (< j (string-length value)) (memv (string-ref value j) '(#\space #\tab)))
                                (skip (+ j 1)) j))]
               [word-end (let skip ([j space-end])
                           (if (and (< j (string-length value)) (not (memv (string-ref value j) '(#\space #\tab))))
                               (skip (+ j 1)) j))]
               [space (substring value i space-end)]
               [word (substring value space-end word-end)])
          (cond
            [(string=? word "") (loop word-end acc after-encoded? (string-append pending space))]
            [(encoded-word? word)
             (loop word-end
                   (string-append acc (if after-encoded? "" (string-append pending space))
                     (utf8->string (decode-encoded-word word)))
                   #t "")]
            [else (loop word-end (string-append acc pending space word) #f "")])))))

(define (field-value field)
  (let ([colon (let loop ([i 0]) (if (char=? (string-ref field i) #\:) i (loop (+ i 1))))])
    (unfold (substring field (+ colon 1) (string-length field)))))

(define (message-fields message)
  (let loop ([lines (split-lines (utf8->string message))] [fields '()])
    (cond
      [(or (null? lines) (string=? (car lines) "")) (reverse fields)]
      [(memv (string-ref (car lines) 0) '(#\space #\tab))
       (loop (cdr lines) (cons (string-append (car fields) "\r\n" (car lines)) (cdr fields)))]
      [else (loop (cdr lines) (cons (car lines) fields))])))

(define (field-named message name)
  (find (lambda (f) (and (> (string-length f) (string-length name))
                         (string-ci=? (substring f 0 (+ (string-length name) 1))
                                      (string-append name ":"))))
        (message-fields message)))

(define (lines-within? s limit)
  (for-all (lambda (line) (<= (string-length line) limit)) (split-lines s)))

(define (crlf-only? bv)
  (let ([n (bytevector-length bv)])
    (let loop ([i 0])
      (or (= i n)
          (let ([b (bytevector-u8-ref bv i)])
            (cond
              [(= b 13) (and (< (+ i 1) n) (= (bytevector-u8-ref bv (+ i 1)) 10) (loop (+ i 2)))]
              [(= b 10) #f]
              [else (loop (+ i 1))]))))))

(define (raised thunk) (guard (c [#t c]) (thunk) #f))

(define (rejected? thunk)
  (let ([c (raised thunk)])
    (and c (invalid-mime-value? c) (error? c))))

(define date (make-date 0 6 55 9 21 11 1997 -21600))

(define from (make-address-header "From" (list (make-mailbox "John Doe" "jdoe@machine.example"))))
(define date-header (make-date-header "Date" date))

(define (header-field header-maker . arguments)
  (let ([message (build-message (list from date-header (apply header-maker arguments))
                                (make-text-part "plain" ""))])
    (list-ref (message-fields message) 2)))

(define (random-element items) (list-ref items (random (length items))))

(define subject-pieces
  '("a" "Re:" "word" "café" "naïve" "日本語" "\x1F600;" "=?" "?=" "_" "x_y" "a=b" "\"q\"" "(c)"
    "Ölçü" "ЖЖЖЖЖЖЖЖЖЖ" "e\x301;" "lllllllllllllllllllllllllllllllllllllllllllllllllllllllllllllllllllllllllllllllll"))

(define (split-on-space s)
  (let loop ([i 0] [start 0] [words '()])
    (cond
      [(= i (string-length s)) (reverse (cons (substring s start i) words))]
      [(char=? (string-ref s i) #\space) (loop (+ i 1) (+ i 1) (cons (substring s start i) words))]
      [else (loop (+ i 1) start words)])))

(define (random-qp-input)
  (let ([bv (make-bytevector (random 400))])
    (do ([i 0 (+ i 1)]) ((= i (bytevector-length bv)) bv)
      (bytevector-u8-set! bv i
        (case (random 8)
          [(0) 32] [(1) 9] [(2) 10] [(3) 13] [(4) 61] [(5) (random 256)]
          [else (+ 97 (random 26))])))))

(define (line-ends->crlf bv)
  (let-values ([(out extract) (open-bytevector-output-port)])
    (let loop ([i 0])
      (when (< i (bytevector-length bv))
        (let ([b (bytevector-u8-ref bv i)])
          (cond
            [(= b 10) (put-u8 out 13) (put-u8 out 10) (loop (+ i 1))]
            [(and (= b 13) (< (+ i 1) (bytevector-length bv)) (= (bytevector-u8-ref bv (+ i 1)) 10))
             (put-u8 out 13) (put-u8 out 10) (loop (+ i 2))]
            [else (put-u8 out b) (loop (+ i 1))]))))
    (extract)))

(define (string-every-char pred s)
  (for-all pred (string->list s)))

(define (body-of message)
  (let ([s (utf8->string message)])
    (let loop ([i 0])
      (if (string=? (substring s i (+ i 4)) "\r\n\r\n") (substring s (+ i 4) (string-length s)) (loop (+ i 1))))))

(define (rfc-2231-filename field)
  (let* ([value (field-value field)]
         [parameters (map (lambda (p) (trim p)) (cdr (split-on-char value #\;)))])
    (if (and (= (length parameters) 1) (string-prefix? "filename=" (car parameters)))
        (let ([v (substring (car parameters) 9 (string-length (car parameters)))])
          (if (char=? (string-ref v 0) #\")
              (unquote-string v)
              v))
        (let ([joined (apply string-append
                        (map (lambda (p) (substring p (+ 1 (index-of p #\=)) (string-length p))) parameters))])
          (check (string-prefix? "UTF-8''" joined))
          (utf8->string (percent-decode (substring joined 7 (string-length joined))))))))

(define (index-of s c)
  (let loop ([i 0]) (if (char=? (string-ref s i) c) i (loop (+ i 1)))))

(define (string-prefix? prefix s)
  (and (<= (string-length prefix) (string-length s))
       (string=? prefix (substring s 0 (string-length prefix)))))

(define (split-on-char s c)
  (let loop ([i 0] [start 0] [parts '()] [quoted? #f])
    (cond
      [(= i (string-length s)) (reverse (cons (substring s start i) parts))]
      [(char=? (string-ref s i) #\") (loop (+ i 1) start parts (not quoted?))]
      [(and (char=? (string-ref s i) #\\) quoted?) (loop (+ i 2) start parts quoted?)]
      [(and (not quoted?) (char=? (string-ref s i) c)) (loop (+ i 1) (+ i 1) (cons (substring s start i) parts) quoted?)]
      [else (loop (+ i 1) start parts quoted?)])))

(define (trim s)
  (let* ([start (let loop ([i 0]) (if (and (< i (string-length s)) (char=? (string-ref s i) #\space)) (loop (+ i 1)) i))])
    (substring s start (string-length s))))

(define (trim-right s)
  (let loop ([end (string-length s)])
    (if (and (> end 0) (char=? (string-ref s (- end 1)) #\space)) (loop (- end 1)) (substring s 0 end))))

(define (unquote-string v)
  (let loop ([i 1] [acc '()])
    (cond
      [(char=? (string-ref v i) #\") (list->string (reverse acc))]
      [(char=? (string-ref v i) #\\) (loop (+ i 2) (cons (string-ref v (+ i 1)) acc))]
      [else (loop (+ i 1) (cons (string-ref v i) acc))])))

(define (percent-decode s)
  (let-values ([(out extract) (open-bytevector-output-port)])
    (let loop ([i 0])
      (when (< i (string-length s))
        (if (char=? (string-ref s i) #\%)
            (begin
              (put-u8 out (+ (* 16 (hex-value (string-ref s (+ i 1)))) (hex-value (string-ref s (+ i 2)))))
              (loop (+ i 3)))
            (begin (put-u8 out (char->integer (string-ref s i))) (loop (+ i 1))))))
    (extract)))

(define (disposition-of filename)
  (field-named (build-message (list from date-header) (make-attachment "application/octet-stream" filename (bytevector 1 2 3)))
               "Content-Disposition"))

(define (string-index-of s pattern)
  (let loop ([i 0])
    (and (<= (+ i (string-length pattern)) (string-length s))
         (if (string=? (substring s i (+ i (string-length pattern))) pattern) i (loop (+ i 1))))))

(define (find-boundary field)
  (let* ([start (+ (string-length "boundary=\"") (let loop ([i 0]) (if (string-prefix? "boundary=\"" (substring field i (string-length field))) i (loop (+ i 1)))))]
         [end (let loop ([i start]) (if (char=? (string-ref field i) #\") i (loop (+ i 1))))])
    (substring field start end)))

(define (string-suffix? suffix s)
  (and (<= (string-length suffix) (string-length s))
       (string=? suffix (substring s (- (string-length s) (string-length suffix)) (string-length s)))))

(random-seed 5322)

(test "RFC 5322 appendix A.1.1"
  (let ([message
         (build-message
           (list (make-address-header "From" (list (make-mailbox "John Doe" "jdoe@machine.example")))
                 (make-address-header "To" (list (make-mailbox "Mary Smith" "mary@example.net")))
                 (make-text-header "Subject" "Saying Hello")
                 (make-date-header "Date" date)
                 (make-message-id-header "Message-ID" (list "<1234@local.machine.example>")))
           (make-text-part "plain" "This is a message just to say hello.\nSo, \"Hello\".\n"))])
    (check-equal?
      (string-append
        "From: John Doe <jdoe@machine.example>\r\n"
        "To: Mary Smith <mary@example.net>\r\n"
        "Subject: Saying Hello\r\n"
        "Date: Fri, 21 Nov 1997 09:55:06 -0600\r\n"
        "Message-ID: <1234@local.machine.example>\r\n"
        "MIME-Version: 1.0\r\n"
        "Content-Type: text/plain; charset=UTF-8\r\n"
        "Content-Transfer-Encoding: quoted-printable\r\n"
        "\r\n"
        "This is a message just to say hello.\r\n"
        "So, \"Hello\".\r\n")
      (utf8->string message))))

(test "RFC 2047 section 8 name, in UTF-8"
  (check-equal? "Reply-To: =?UTF-8?Q?Keld_J=C3=B8rn_Simonsen?= <keld@dkuug.dk>"
    (header-field make-address-header "Reply-To" (list (make-mailbox "Keld Jørn Simonsen" "keld@dkuug.dk"))))
  (check-equal? "To: =?UTF-8?Q?Andr=C3=A9_Pirard?= <PIRARD@vm1.ulg.ac.be>"
    (header-field make-address-header "To" (list (make-mailbox "André Pirard" "PIRARD@vm1.ulg.ac.be")))))

(test "display names"
  (define (to name) (header-field make-address-header "To" (list (make-mailbox name "a@example.com"))))
  (check-equal? "To: Mary Smith <a@example.com>" (to "Mary Smith"))
  (check-equal? "To: \"Smith, Mary\" <a@example.com>" (to "Smith, Mary"))
  (check-equal? "To: \"John Q. Public\" <a@example.com>" (to "John Q. Public"))
  (check-equal? "To: \"say \\\"hi\\\" \\\\ there\" <a@example.com>" (to "say \"hi\" \\ there"))
  (check-equal? "To: \"two  spaces\" <a@example.com>" (to "two  spaces"))
  (check-equal? "To: Mary <a@example.com>" (to "  Mary  "))
  (check-equal? "To: a@example.com" (to #f))
  (check-equal? "To: a@example.com" (to "   "))
  (check-equal? "To: =?UTF-8?Q?Andr=C3=A9?= <a@example.com>" (to "André"))
  (check-equal? "To: =?UTF-8?B?5bGx55Sw5aSq6YOO?= <a@example.com>" (to "山田太郎")))

(test "a name that looks like an encoded word is itself encoded"
  (check-equal? "To: =?UTF-8?B?PT9VVEYtOD9RP3g/PQ==?= <a@example.com>"
    (header-field make-address-header "To" (list (make-mailbox "=?UTF-8?Q?x?=" "a@example.com")))))

(test "address lists fold after commas"
  (let* ([mailboxes (map (lambda (i) (make-mailbox (format "Person Number ~a" i) (format "person~a@example.com" i)))
                         (iota 8))]
         [field (header-field make-address-header "Cc" mailboxes)])
    (check (lines-within? field 76))
    (check-equal?
      (apply string-append "Cc:"
        (map (lambda (i) (format " Person Number ~a <person~a@example.com>~a" i i (if (= i 7) "" ",")))
             (iota 8)))
      (unfold field))))

(test "long and non-ASCII names fold into encoded words of whole characters"
  (for-each
    (lambda (name)
      (let ([field (header-field make-address-header "Reply-To" (list (make-mailbox name "a@example.com")))])
        (check (lines-within? field 76))
        (let* ([value (field-value field)]
               [angle (let loop ([i (- (string-length value) 1)]) (if (char=? (string-ref value i) #\<) i (loop (- i 1))))])
          (check-equal? (string-append " " (trim-right name)) (decode-unstructured (substring value 0 (- angle 1)))))))
    (list (apply string-append (make-list 20 "Ünïcödé "))
          (make-string 90 #\x)
          (apply string-append (make-list 20 "a,b."))
          (apply string-append (make-list 30 "日本語"))
          (apply string-append (make-list 30 "\x1F600;"))
          (make-string 73 #\\)
          (make-string 70 #\"))))

(test "a field folds before its first token when the token does not fit"
  (let ([field (header-field make-text-header (string-append "X-" (make-string 60 #\L)) "se\xF1;or")])
    (check (lines-within? field 76))
    (check-equal? " se\xF1;or" (decode-unstructured (field-value field))))
  (let ([field (header-field make-text-header "Subject" (make-string 75 #\a))])
    (check (lines-within? field 76))
    (check-equal? (string-append "Subject: " (make-string 75 #\a)) (unfold field)))
  (let ([field (header-field make-address-header "Reply-To" (list (make-mailbox (make-string 74 #\a) "a@example.com")))])
    (check (lines-within? field 76))
    (check-equal? (string-append "Reply-To: " (make-string 74 #\a) " <a@example.com>") (unfold field)))
  (check (rejected? (lambda () (make-text-header (make-string 76 #\X) ""))))
  (check (lines-within? (header-field make-text-header (make-string 75 #\X) "x") 76)))

(test "white space too wide for a line goes inside an encoded word"
  (for-each
    (lambda (text)
      (let ([field (header-field make-text-header "Subject" text)])
        (check (lines-within? field 76))
        (check-equal? (string-append " " text) (decode-unstructured (field-value field)))))
    (list (string-append "a" (make-string 60 #\space) "\xE9;")
          (string-append "a" (make-string 1000 #\space) "\xE9;")
          (string-append "a" (make-string 1000 #\space) "b")
          (string-append "\xE9;" (make-string 100 #\tab) "b")
          (string-append "a" (make-string 70 #\space) "bbbbb c"))))

(test "subjects"
  (define (subject text) (header-field make-text-header "Subject" text))
  (check-equal? "Subject: Saying Hello" (subject "Saying Hello"))
  (check-equal? "Subject:" (subject ""))
  (check-equal? "Subject: =?UTF-8?Q?=C3=9Cber?= alles" (subject "Über alles"))
  (check-equal? "Subject: Re: =?UTF-8?Q?caf=C3=A9_cr=C3=A8me?= (draft)" (subject "Re: café crème (draft)"))
  (check-equal? "Subject: =?UTF-8?Q?=3D=3Fnot=3F=3D?= encoded" (subject "=?not?= encoded"))
  (check-equal? "Subject: a\tb" (subject "a\tb"))
  (check-equal? "Subject: =?UTF-8?Q?=C3=85ngstr=C3=B6m=5Funit=3F?=" (subject "Ångström_unit?")))

(test "long ASCII subjects fold at white space and unfold to the same text"
  (let* ([text (apply string-append "Re:" (map (lambda (i) (format " word~a" i)) (iota 40)))]
         [field (header-field make-text-header "Subject" text)])
    (check (lines-within? field 76))
    (check (> (length (split-lines field)) 3))
    (check-equal? (string-append "Subject: " text) (unfold field))))

(test "random subjects stay within 76 columns and decode to the trimmed text"
  (do ([i 0 (+ i 1)]) ((= i 500))
    (let* ([words (map (lambda (k) (random-element subject-pieces)) (iota (+ 1 (random 25))))]
           [text (fold-left (lambda (s w) (string-append s (random-element '(" " "  " "\t")) w))
                            (car words) (cdr words))]
           [field (header-field make-text-header "Subject" text)])
      (check (lines-within? field 76))
      (check (for-all (lambda (w) (or (not (encoded-word? w)) (<= (string-length w) 75)))
                      (apply append (map (lambda (line) (split-on-space line)) (split-lines field)))))
      (check-equal? text (decode-unstructured (substring (unfold field) 9 (string-length (unfold field))))))))

(test "header injection raises"
  (for-each
    (lambda (bad)
      (check (rejected? (lambda () (make-text-header "Subject" bad))))
      (check (rejected? (lambda () (make-mailbox bad "a@example.com"))))
      (check (rejected? (lambda () (make-mailbox "Name" (string-append "a@example.com" bad)))))
      (check (rejected? (lambda () (make-attachment "text/plain" (string-append "x" bad ".txt") (bytevector)))))
      (check (rejected? (lambda () (make-message-part (bytevector) (string-append "x" bad)))))
      (check (rejected? (lambda () (make-message-id-header "References" (list (string-append "<a@b>" bad "<c@d>"))))))
      (check (rejected? (lambda () (make-message-id (string-append "example.com" bad))))))
    '("x\r\nBcc: victim@example.com" "x\nBcc: v@example.com" "x\rBcc: v@example.com" "x\x0;y" "x\x7f;y" "x\x1b;y"))
  (check (rejected? (lambda () (make-text-header "X-Injected\r\nBcc" "x"))))
  (check (rejected? (lambda () (make-text-header "Bad Name" "x"))))
  (check (rejected? (lambda () (make-text-header "Bad:Name" "x"))))
  (check (rejected? (lambda () (make-text-header "" "x"))))
  (check (rejected? (lambda () (make-text-header "Subjéct" "x"))))
  (check (rejected? (lambda () (make-attachment "text/plain\r\nX-A: b" "a.txt" (bytevector)))))
  (check (rejected? (lambda () (make-text-part "plain\r\nX-A: b" "x"))))
  (check (rejected? (lambda () (make-multipart "mixed; boundary=x" (list (make-text-part "plain" "x")))))))

(test "fields the library writes cannot be given"
  (for-each
    (lambda (name) (check (rejected? (lambda () (make-text-header name "x")))))
    '("MIME-Version" "content-type" "Content-Transfer-Encoding" "CONTENT-DISPOSITION")))

(test "each structured field has one builder"
  (define builders
    (list (cons 'make-text-header (lambda (name) (make-text-header name "x")))
          (cons 'make-address-header (lambda (name) (make-address-header name (list (make-mailbox #f "a@example.com")))))
          (cons 'make-message-id-header (lambda (name) (make-message-id-header name (list "<a@example.com>"))))
          (cons 'make-date-header (lambda (name) (make-date-header name date)))))
  (define names
    '((make-text-header "Subject" "Comments" "subject")
      (make-address-header "From" "Sender" "Reply-To" "To" "Cc" "Bcc" "Resent-From" "Resent-Sender"
        "Resent-To" "Resent-Cc" "Resent-Bcc" "reply-to" "TO")
      (make-message-id-header "Message-ID" "In-Reply-To" "References" "Resent-Message-ID" "message-id")
      (make-date-header "Date" "Resent-Date" "date" "RESENT-DATE")))
  (for-each
    (lambda (typed)
      (for-each
        (lambda (name)
          (for-each
            (lambda (builder)
              (cond
                [(eq? (car builder) (car typed)) (check (not (raised (lambda () ((cdr builder) name)))))]
                [else
                 (let ([c (raised (lambda () ((cdr builder) name)))])
                   (check (and c (invalid-mime-value? c)))
                   (check-equal? (list name (car typed)) (and c (condition-irritants c))))]))
            builders))
        (cdr typed)))
    names)
  (for-each
    (lambda (name)
      (for-each (lambda (builder) (check (not (raised (lambda () ((cdr builder) name)))))) builders))
    '("X-To" "X-Date" "X-Original-Message-ID" "Keywords" "Resent-Subject" "Content-Description")))

(test "fields that take one mailbox or one identifier refuse a list"
  (let ([two (list (make-mailbox #f "a@example.com") (make-mailbox #f "b@example.com"))])
    (for-each
      (lambda (name)
        (check (rejected? (lambda () (make-address-header name two))))
        (check (not (raised (lambda () (make-address-header name (list (car two))))))))
      '("Sender" "Resent-Sender" "sender"))
    (for-each
      (lambda (name) (check (not (raised (lambda () (make-address-header name two))))))
      '("From" "To" "Reply-To" "Resent-From" "X-Sender")))
  (let ([two '("<a@example.com>" "<b@example.com>")])
    (for-each
      (lambda (name)
        (check (rejected? (lambda () (make-message-id-header name two))))
        (check (not (raised (lambda () (make-message-id-header name (list (car two))))))))
      '("Message-ID" "Resent-Message-ID" "MESSAGE-ID"))
    (for-each
      (lambda (name) (check (not (raised (lambda () (make-message-id-header name two))))))
      '("References" "In-Reply-To" "X-Message-IDs"))))

(test "wrong argument types are assertion violations"
  (check-raises assertion-violation? (make-text-header 'Subject "x"))
  (check-raises assertion-violation? (make-text-header "Subject" 'x))
  (check-raises assertion-violation? (make-mailbox "x" 'a))
  (check-raises assertion-violation? (make-address-header "To" '()))
  (check-raises assertion-violation? (make-address-header "To" (list "a@example.com")))
  (check-raises assertion-violation? (make-message-id-header "References" '()))
  (check-raises assertion-violation? (make-attachment "text/plain" "a.txt" "not bytes"))
  (check-raises assertion-violation? (make-multipart "mixed" '()))
  (check-raises assertion-violation? (make-multipart "mixed" (list "x")))
  (check-raises assertion-violation? (make-message-part "x"))
  (check-raises assertion-violation? (build-message (list from date-header) "body"))
  (check-raises assertion-violation? (build-message (list "From: a@b") (make-text-part "plain" "")))
  (check-raises assertion-violation? (bytevector->quoted-printable "x"))
  (check-raises assertion-violation? (date->rfc5322-string 0))
  (check-raises assertion-violation? (make-date-header "Date" 0))
  (check-raises assertion-violation? (make-date-header 'Date date)))

(test "a message needs From and Date, and at most one of each single field"
  (let ([body (make-text-part "plain" "x")]
        [subject (make-text-header "Subject" "x")])
    (check (rejected? (lambda () (build-message (list from) body))))
    (check (rejected? (lambda () (build-message (list date-header) body))))
    (check (rejected? (lambda () (build-message (list from date-header subject (make-text-header "subject" "y")) body))))
    (check (rejected? (lambda () (build-message (list from from date-header) body))))
    (check (bytevector? (build-message (list from date-header (make-text-header "X-Note" "a")
                                             (make-text-header "X-Note" "b"))
                                       body)))))

(test "a From field with several mailboxes needs a Sender field"
  (let ([two (make-address-header "From" (list (make-mailbox #f "a@example.com") (make-mailbox #f "b@example.com")))]
        [sender (make-address-header "Sender" (list (make-mailbox #f "a@example.com")))]
        [body (make-text-part "plain" "x")])
    (check (rejected? (lambda () (build-message (list two date-header) body))))
    (check (bytevector? (build-message (list two date-header sender) body)))))

(test "addresses and internationalised domains"
  (define (addr address) (header-field make-address-header "To" (list (make-mailbox #f address))))
  (check-equal? "To: user@xn--bcher-kva.example" (addr "user@bücher.example"))
  (check-equal? "To: user@xn--bcher-kva.example" (addr "user@BÜCHER.example"))
  (check-equal? "To: user@xn--mnchen-3ya.de" (addr "user@münchen.de"))
  (check-equal? "To: user@xn--mnchen-3ya.de" (addr "user@mu\x308;nchen.de"))
  (check-equal? "To: user@xn--wgv71a119e.jp" (addr "user@日本語。jp"))
  (check-equal? "To: user@xn--fsqu00a.xn--55qx5d" (addr "user@例子．公司"))
  (check-equal? "To: user@example.com" (addr "user@Example.COM"))
  (let ([longest (string-append (apply string-append (make-list 50 "abcd.")) "com")])
    (check-equal? (string-append "To:\r\n a@" longest) (addr (string-append "a@" longest))))
  (check-equal? "To: first.last@example.com" (addr "first.last@example.com"))
  (check-equal? "To: \"john smith\"@example.com" (addr "john smith@example.com"))
  (check-equal? "To: \"a..b\"@example.com" (addr "a..b@example.com"))
  (check-equal? "To: \"a@b\"@example.com" (addr "a@b@example.com"))
  (for-each
    (lambda (bad) (check (rejected? (lambda () (make-mailbox #f bad)))))
    (list "no-at-sign" "@example.com" "user@" "user@example..com" "user@.example.com"
          "user@example.com." "user@-example.com" "user@example-.com" "user@exa mple.com"
          "user@exa_mple.com" "üser@example.com" (string-append (make-string 65 #\a) "@example.com")
          (string-append "a@" (make-string 64 #\b) ".com")
          (string-append "a@" (apply string-append (make-list 51 "abcd.")) "com")
          "user@b\x1F600;cher.example" "user@a\x2028;b.example")))

(test "domains are mapped as UTS 46 maps them"
  (define (addr address) (header-field make-address-header "To" (list (make-mailbox #f address))))
  (check-equal? "To: user@gmail.com" (addr "user@\xFF47;\xFF4D;\xFF41;\xFF49;\xFF4C;\xFF0E;\xFF43;\xFF4F;\xFF4D;"))
  (check-equal? "To: user@example.com" (addr "user@\xFF25;\xFF38;\xFF21;\xFF2D;\xFF30;\xFF2C;\xFF25;\xFF0E;com"))
  (check-equal? "To: user@fi.example" (addr "user@\xFB01;.example"))
  (check-equal? "To: user@example.com" (addr "user@\x1D41E;\x1D431;\x1D41A;\x1D426;\x1D429;\x1D425;\x1D41E;.com"))
  (check-equal? "To: user@xn--mxa0b.gr" (addr "user@\x391;\x3A3;.gr"))
  (check-equal? "To: user@xn--strae-oqa.de" (addr "user@stra\xDF;e.de"))
  (check-equal? "To: user@xn--bcher-kva.example" (addr "user@XN--BCHER-KVA.example"))
  (check-equal? "@xn--mxa0b.gr>" (let ([id (make-message-id "\x391;\x3A3;.gr")]) (substring id (- (string-length id) 14) (string-length id))))
  (for-each
    (lambda (bad) (check (rejected? (lambda () (make-mailbox #f bad)))))
    '("user@xn--zz.example" "user@xn--a.com" "user@\x2474;.com" "user@1\x5E9;\x5DC;\x5D5;\x5DD;.com")))

(test "message identifiers"
  (let ([id (make-message-id "bücher.example")])
    (check (string? id))
    (check-equal? #\< (string-ref id 0))
    (check-equal? "@xn--bcher-kva.example>" (substring id (- (string-length id) 23) (string-length id)))
    (check-equal? (string-append "Message-ID: " id) (header-field make-message-id-header "Message-ID" (list id))))
  (let ([ids (map (lambda (i) (make-message-id "example.com")) (iota 1000))])
    (check-equal? 1000 (length (fold-left (lambda (seen id) (if (member id seen) seen (cons id seen))) '() ids))))
  (let* ([ids (map (lambda (i) (format "<message-~a@example.com>" i)) (iota 10))]
         [field (header-field make-message-id-header "References" ids)])
    (check (lines-within? field 76))
    (check-equal? (apply string-append "References:" (map (lambda (id) (string-append " " id)) ids))
                  (unfold field)))
  (for-each
    (lambda (bad) (check (rejected? (lambda () (make-message-id-header "In-Reply-To" (list bad))))))
    '("no-brackets@x" "<>" "<a b@c>" "<a<b@c>" "<é@c>")))

(test "dates"
  (check-equal? "Fri, 21 Nov 1997 09:55:06 -0600" (date->rfc5322-string date))
  (check-equal? "Mon, 07 Dec 2026 15:04:05 +0100"
    (date->rfc5322-string (make-date 0 5 4 15 7 12 2026 3600)))
  (check-equal? "Thu, 01 Jan 1970 00:00:00 +0000" (date->rfc5322-string (make-date 0 0 0 0 1 1 1970 0)))
  (check-equal? "Sat, 01 Jan 2000 23:59:59 +0530"
    (date->rfc5322-string (make-date 0 59 59 23 1 1 2000 19800)))
  (check-equal? "Sun, 29 Feb 2004 12:00:00 -0930"
    (date->rfc5322-string (make-date 0 0 0 12 29 2 2004 -34200)))
  (check (rejected? (lambda () (date->rfc5322-string (make-date 0 0 0 0 1 1 2000 30))))))

(test "date header fields"
  (check-equal? "Date: Fri, 21 Nov 1997 09:55:06 -0600"
    (field-named (build-message (list from date-header) (make-text-part "plain" "")) "Date"))
  (check-equal? "Resent-Date: Mon, 07 Dec 2026 15:04:05 +0100"
    (header-field make-date-header "Resent-Date" (make-date 0 5 4 15 7 12 2026 3600)))
  (check-equal? "X-Original-Date: Fri, 21 Nov 1997 09:55:06 -0600"
    (header-field make-date-header "X-Original-Date" date))
  (check-equal? "Date: Thu, 01 Jan 1970 00:00:00 +0000"
    (field-named (build-message (list from (make-date-header "Date" (make-date 999999999 0 0 0 1 1 1970 0)))
                                (make-text-part "plain" ""))
                 "Date"))
  (check-equal? "X-Date: Sat, 01 Jan 10000 00:00:00 +2400"
    (header-field make-date-header "X-Date" (make-date 0 0 0 0 1 1 10000 86400)))
  (check-equal? "X-Date: Fri, 01 Jan 2027 00:00:00 -2400"
    (header-field make-date-header "X-Date" (make-date 0 0 0 0 1 1 2027 -86400)))
  (let* ([name (string-append "X-" (make-string 60 #\L))]
         [field (header-field make-date-header name date)])
    (check (lines-within? field 76))
    (check-equal? (string-append name ": Fri, 21 Nov\r\n 1997 09:55:06 -0600") field))
  (check (rejected? (lambda () (make-date-header "Date" (make-date 0 0 0 0 1 1 2000 30)))))
  (check (rejected? (lambda () (make-date-header "Date\r\nBcc" date))))
  (check (rejected? (lambda () (make-date-header "Content-Type" date))))
  (check (rejected? (lambda () (build-message (list from date-header (make-date-header "date" date))
                                              (make-text-part "plain" ""))))))

(test "quoted-printable"
  (check-equal? "" (bytevector->quoted-printable (bytevector)))
  (check-equal? "a=3Db" (bytevector->quoted-printable (string->utf8 "a=b")))
  (check-equal? "caf=C3=A9" (bytevector->quoted-printable (string->utf8 "café")))
  (check-equal? "a=20\r\nb=09\r\nc" (bytevector->quoted-printable (string->utf8 "a \nb\t\r\nc")))
  (check-equal? "end=20" (bytevector->quoted-printable (string->utf8 "end ")))
  (check-equal? "a b\tc" (bytevector->quoted-printable (string->utf8 "a b\tc")))
  (check-equal? "a=0Db" (bytevector->quoted-printable (string->utf8 "a\rb")))
  (check-equal? "a=0D" (bytevector->quoted-printable (string->utf8 "a\r")))
  (check-equal? "\r\n\r\n" (bytevector->quoted-printable (string->utf8 "\n\r\n")))
  (check-equal? "=00=FF=7F" (bytevector->quoted-printable (bytevector 0 255 127)))
  (check-equal? (make-string 75 #\x) (bytevector->quoted-printable (string->utf8 (make-string 75 #\x))))
  (check-equal? (string-append (make-string 75 #\x) "=\r\nx")
    (bytevector->quoted-printable (string->utf8 (make-string 76 #\x))))
  (check-equal? (string-append (make-string 73 #\x) "=\r\n=3D")
    (bytevector->quoted-printable (string->utf8 (string-append (make-string 73 #\x) "="))))
  (check-equal? (string-append (make-string 72 #\x) "=3D")
    (bytevector->quoted-printable (string->utf8 (string-append (make-string 72 #\x) "="))))
  (check-equal? (string-append (make-string 74 #\x) "=\r\n=20\r\nx")
    (bytevector->quoted-printable (string->utf8 (string-append (make-string 74 #\x) " \nx"))))
  (check-equal? (string-append (make-string 74 #\x) " =\r\nx")
    (bytevector->quoted-printable (string->utf8 (string-append (make-string 74 #\x) " x")))))

(test "random quoted-printable round-trips, within 76 columns, with no trailing white space"
  (do ([i 0 (+ i 1)]) ((= i 3000))
    (let* ([input (random-qp-input)]
           [encoded (bytevector->quoted-printable input)])
      (check (lines-within? encoded 76))
      (check (for-all (lambda (line)
                        (or (string=? line "")
                            (not (memv (string-ref line (- (string-length line) 1)) '(#\space #\tab)))))
                      (split-lines encoded)))
      (check (string-every-char (lambda (c) (or (char<=? #\space c #\~) (memv c '(#\tab #\return #\newline))))
                                encoded))
      (check-equal? (line-ends->crlf input) (quoted-printable-decode encoded)))))

(test "text bodies end with a line end without gaining a line break"
  (let ([build (lambda (text) (body-of (build-message (list from date-header) (make-text-part "plain" text))))])
    (check-equal? "" (build ""))
    (check-equal? "hello=\r\n" (build "hello"))
    (check-equal? "hello\r\n" (build "hello\n"))
    (check-equal? "hello=20=\r\n" (build "hello "))
    (check-equal? (string->utf8 "hello") (quoted-printable-decode (build "hello")))))

(test "attachment filenames"
  (check-equal? "Content-Disposition: attachment; filename=report.pdf" (disposition-of "report.pdf"))
  (check-equal? "Content-Disposition: attachment; filename=\"my report (final).pdf\""
    (disposition-of "my report (final).pdf"))
  (check-equal? "Content-Disposition: attachment; filename*=UTF-8''r%C3%A9sum%C3%A9.pdf" (disposition-of "résumé.pdf"))
  (check-equal? "Content-Disposition: attachment; filename*=UTF-8''%E6%97%A5%E6%9C%AC.txt" (disposition-of "日本.txt"))
  (check (rejected? (lambda () (make-attachment "text/plain" "" (bytevector)))))
  (check (rejected? (lambda () (make-attachment "text/plain" "a\tb" (bytevector)))))
  (check (rejected? (lambda () (make-attachment "text" "a.txt" (bytevector)))))
  (check (rejected? (lambda () (make-attachment "text/pl ain" "a.txt" (bytevector))))))

(test "filenames Python or Emacs would misread are quoted or in RFC 2231 form"
  (check-equal? "Content-Disposition: attachment; filename=\"a*b.txt\"" (disposition-of "a*b.txt"))
  (check-equal? "Content-Disposition: attachment; filename=\"a'b.txt\"" (disposition-of "a'b.txt"))
  (check-equal? "Content-Disposition: attachment; filename=\"*\"" (disposition-of "*"))
  (check-equal? "Content-Disposition: attachment; filename*=UTF-8''%3D%3FUTF-8%3FQ%3Fx%3F%3D.txt"
    (unfold (disposition-of "=?UTF-8?Q?x?=.txt")))
  (check-equal? "Content-Disposition: attachment; filename*=UTF-8''say%20%22hi%22.txt" (disposition-of "say \"hi\".txt"))
  (check-equal? "Content-Disposition: attachment; filename*=UTF-8''..%5Cx.txt" (disposition-of "..\\x.txt"))
  (check-equal? "Content-Disposition: attachment; filename=\"a%b.txt\"" (disposition-of "a%b.txt")))

(test "composite types are not attachments"
  (for-each
    (lambda (content-type)
      (check (rejected? (lambda () (make-attachment content-type "x.eml" (string->utf8 "From: a@b\r\n\r\nhi\r\n"))))))
    '("message/rfc822" "MESSAGE/RFC822" "message/partial" "message/external-body" "multipart/mixed"
      "Multipart/Alternative"))
  (check-equal? "Content-Type: message/global"
    (field-named (build-message (list from date-header) (make-attachment "message/global" "x.eml" (bytevector)))
                 "Content-Type")))

(test "text attachments are labelled UTF-8 and must be UTF-8"
  (define (content-type-of content-type data)
    (field-named (build-message (list from date-header) (make-attachment content-type "a.txt" data))
                 "Content-Type"))
  (check-equal? "Content-Type: text/plain; charset=UTF-8" (content-type-of "text/plain" (string->utf8 "h\xE9;llo")))
  (check-equal? "Content-Type: TEXT/Csv; charset=UTF-8" (content-type-of "TEXT/Csv" (bytevector)))
  (check-equal? "Content-Type: text/plain; charset=UTF-8"
    (content-type-of "text/plain" (string->utf8 "\x0;\x7F;\x80;\x7FF;\x800;\xD7FF;\xE000;\xFEFF;\xFFFF;\x10000;\x10FFFF;")))
  (check-equal? "Content-Type: application/octet-stream" (content-type-of "application/octet-stream" (bytevector 255)))
  (check-equal? "Content-Type: message/global" (content-type-of "message/global" (string->utf8 "From: a@b\r\n\r\nhi\r\n")))
  (for-each
    (lambda (data)
      (check (rejected? (lambda () (make-attachment "text/plain" "a.txt" data))))
      (check (rejected? (lambda () (make-attachment "Text/HTML" "a.html" data))))
      (check (not (raised (lambda () (make-attachment "application/octet-stream" "a.bin" data))))))
    (list (bytevector #x80) (bytevector #xBF) (bytevector #xC0 #xAF) (bytevector #xC1 #xBF)
          (bytevector #xE0 #x80 #xAF) (bytevector #xE0 #x9F #xBF) (bytevector #xED #xA0 #x80)
          (bytevector #xED #xBF #xBF) (bytevector #xF0 #x8F #xBF #xBF) (bytevector #xF4 #x90 #x80 #x80)
          (bytevector #xF5 #x80 #x80 #x80) (bytevector #xF8 #x88 #x80 #x80 #x80) (bytevector #xFE)
          (bytevector #xFF) (bytevector #x61 #xC3) (bytevector #xE2 #x82) (bytevector #xF0 #x9F #x98)
          (bytevector #xC3 #x28) (bytevector #x61 #xE9 #x62) (bytevector #xE2 #x82 #x41)
          (bytevector #xF0 #x9F #x41 #x80) (bytevector #xF0 #x9F #x98 #x41))))

(test "filenames needing RFC 2231 continuations"
  (let ([field (disposition-of (apply string-append (make-list 12 "résumé très ")))])
    (check (string-prefix? "Content-Disposition: attachment;\r\n filename*0*=UTF-8''r%C3%A9sum%C3%A9%20" field))
    (check (string-index-of field "\r\n filename*1*=")))
  (for-each
    (lambda (filename)
      (let ([field (disposition-of filename)])
        (check (lines-within? field 76))
        (check-equal? filename (rfc-2231-filename field))))
    (list (apply string-append (make-list 12 "résumé très "))
          (string-append (make-string 120 #\a) ".pdf")
          (string-append (make-string 60 #\a) " with spaces " (make-string 60 #\b) ".pdf")
          (apply string-append (make-list 40 "日本語"))
          (apply string-append (make-list 40 "\x1F600;"))
          "%41'*;=\"\\.txt")))

(test "attachments are base64 in lines of 76"
  (let* ([data (let ([bv (make-bytevector 1000)])
                 (do ([i 0 (+ i 1)]) ((= i 1000) bv) (bytevector-u8-set! bv i (random 256))))]
         [body (body-of (build-message (list from date-header) (make-attachment "application/octet-stream" "x.bin" data)))]
         [lines (split-lines body)])
    (check (for-all (lambda (line) (= 76 (string-length line))) (reverse (cdr (reverse lines)))))
    (check (string-suffix? "\r\n" body))
    (check-equal? data (base64->bytevector (apply string-append lines))))
  (check-equal? "" (body-of (build-message (list from date-header) (make-attachment "application/octet-stream" "x.bin" (bytevector))))))

(test "nested multiparts"
  (let* ([message (build-message (list from date-header)
                    (make-multipart "mixed"
                      (list (make-multipart "alternative"
                              (list (make-text-part "plain" "plain\n") (make-text-part "html" "<p>html</p>\n")))
                            (make-attachment "image/png" "a.png" (bytevector 137 80 78 71)))))]
         [text (utf8->string message)]
         [outer (find-boundary (field-named message "Content-Type"))]
         [inner (find-boundary (substring text (string-index-of text "multipart/alternative") (string-length text)))])
    (check (crlf-only? message))
    (check (lines-within? text 76))
    (check (not (string=? outer inner)))
    (check (string-prefix? "=_" outer))
    (check-equal? 26 (string-length outer))
    (check-equal? (string-append "--" outer "--\r\n")
                  (substring text (- (string-length text) (+ (string-length outer) 6)) (string-length text)))
    (check-equal?
      (string-append
        "--" outer "\r\n"
        "Content-Type: multipart/alternative; boundary=\"" inner "\"\r\n"
        "\r\n"
        "--" inner "\r\n"
        "Content-Type: text/plain; charset=UTF-8\r\n"
        "Content-Transfer-Encoding: quoted-printable\r\n"
        "\r\n"
        "plain\r\n"
        "\r\n"
        "--" inner "\r\n"
        "Content-Type: text/html; charset=UTF-8\r\n"
        "Content-Transfer-Encoding: quoted-printable\r\n"
        "\r\n"
        "<p>html</p>\r\n"
        "\r\n"
        "--" inner "--\r\n"
        "\r\n"
        "--" outer "\r\n"
        "Content-Type: image/png\r\n"
        "Content-Transfer-Encoding: base64\r\n"
        "Content-Disposition: attachment; filename=a.png\r\n"
        "\r\n"
        "iVBORw==\r\n"
        "\r\n"
        "--" outer "--\r\n")
      (body-of message))))

(test "message/rfc822"
  (define (forwarded message) (body-of (build-message (list from date-header) (make-message-part message))))
  (let ([field (lambda (message name)
                 (field-named (build-message (list from date-header) (make-message-part message)) name))])
    (check-equal? "Content-Transfer-Encoding: 7bit" (field (string->utf8 "From: a@b\n\nhi\n") "Content-Transfer-Encoding"))
    (check-equal? "Content-Transfer-Encoding: 8bit" (field (string->utf8 "From: a@b\n\nhé\n") "Content-Transfer-Encoding"))
    (check-equal? "Content-Type: message/rfc822" (field (string->utf8 "From: a@b\n\nhi\n") "Content-Type"))
    (check-equal? "Content-Disposition: attachment" (field (string->utf8 "From: a@b\n\nhi\n") "Content-Disposition")))
  (check-equal? "From: a@b\r\n\r\nhi\r\n" (forwarded (string->utf8 "From: a@b\n\nhi\n")))
  (check-equal? "From: a@b\r\n\r\nhi\r\n" (forwarded (string->utf8 "From: a@b\r\n\r\nhi\r\n")))
  (check-equal? "From: a@b\r\n\r\nhi\r\n" (forwarded (string->utf8 "From: a@b\r\rhi")))
  (check-equal? "" (forwarded (bytevector)))
  (check (not (raised (lambda () (make-message-part (string->utf8 (string-append "X: " (make-string 995 #\a) "\n")))))))
  (check (rejected? (lambda () (make-message-part (string->utf8 (string-append "X: " (make-string 996 #\a) "\n"))))))
  (check (rejected? (lambda () (make-message-part (bytevector 70 58 32 0 10)))))
  (let* ([inner (build-message (list from date-header (make-text-header "Subject" "inner"))
                  (make-multipart "mixed" (list (make-text-part "plain" "inner text\n"))))]
         [outer (build-message (list from date-header)
                  (make-multipart "mixed" (list (make-text-part "plain" "see attached\n") (make-message-part inner "inner.eml"))))])
    (check (crlf-only? outer))
    (check (string-index-of (utf8->string outer) (utf8->string inner)))
    (check (string-index-of (utf8->string outer) "Content-Disposition: attachment; filename=inner.eml\r\n"))))

(test "every built message has CRLF line ends and lines within 998 octets"
  (let ([message (build-message
                   (list from date-header
                         (make-text-header "Subject" (make-string 3000 #\é))
                         (make-text-header (make-string 70 #\X) "value"))
                   (make-multipart "mixed"
                     (list (make-text-part "plain" (make-string 5000 #\a))
                           (make-message-part (string->utf8 "a\rb\nc\r\n")))))])
    (check (crlf-only? message))
    (check (lines-within? (utf8->string message) 998)))
  (check (rejected? (lambda () (make-text-header (make-string 1000 #\X) "value")))))
