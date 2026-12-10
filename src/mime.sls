(library (mime)
  (export
    build-message

    make-text-header make-address-header make-message-id-header make-date-header make-mailbox

    make-text-part make-attachment make-multipart make-message-part

    make-message-id date->rfc5322-string bytevector->quoted-printable

    invalid-mime-value?)
  (import (chezscheme) (base64) (only (url) domain->ascii domain->unicode))

  (define-condition-type &invalid-mime-value &error
    make-invalid-mime-value invalid-mime-value?)

  (define (invalid who message . irritants)
    (raise
      (condition (make-invalid-mime-value) (make-who-condition who)
        (make-message-condition message) (make-irritants-condition irritants))))

  (define (check-string who s)
    (unless (string? s) (assertion-violationf who "~s is not a string" s)))

  (define (check-list who x)
    (unless (list? x) (assertion-violationf who "~s is not a list" x)))

  ;; RFC 5322 section 2.1.1: 78 characters a line, 998 at most. Lines that
  ;; hold an encoded word are limited to 76 (RFC 2047 section 2), so every
  ;; folded line keeps to 76.
  (define max-line 76)
  (define max-octets 998)


  (define (char-in? c chars) (and (memv c chars) #t))

  (define (ascii-letter-or-digit? c)
    (or (char<=? #\a c #\z) (char<=? #\A c #\Z) (char<=? #\0 c #\9)))

  (define (printable-ascii? c) (char<=? #\x21 c #\x7e))

  (define (wsp? c) (or (char=? c #\space) (char=? c #\tab)))

  (define atext-specials (string->list "!#$%&'*+-/=?^_`{|}~"))

  (define (atext? c)
    (or (ascii-letter-or-digit? c) (char-in? c atext-specials)))

  (define tspecials (string->list "()<>@,;:\\\"/[]?="))

  (define (token-char? c)
    (and (printable-ascii? c) (not (char-in? c tspecials))))

  (define (token? s)
    (and (fx> (string-length s) 0) (string-every token-char? s)))

  (define (string-every pred s)
    (let ([n (string-length s)])
      (let loop ([i 0])
        (or (fx= i n) (and (pred (string-ref s i)) (loop (fx+ i 1)))))))

  (define (string-contains? s pattern)
    (let ([n (string-length s)] [m (string-length pattern)])
      (let loop ([i 0])
        (and (fx<= (fx+ i m) n)
             (or (let compare ([k 0])
                   (or (fx= k m)
                       (and (char=? (string-ref s (fx+ i k)) (string-ref pattern k))
                            (compare (fx+ k 1)))))
                 (loop (fx+ i 1)))))))

  ;; A control character in a header could end the field and start another;
  ;; tab is folding white space.
  (define (forbidden-control? c)
    (or (and (char<? c #\space) (not (char=? c #\tab))) (char=? c #\delete)))

  (define (check-header-text who s)
    (check-string who s)
    (unless (string-every (lambda (c) (not (forbidden-control? c))) s)
      (invalid who "control character in a header field" s)))

  (define (trim-whitespace s)
    (let ([n (string-length s)])
      (let ([start (let loop ([i 0])
                     (if (and (fx< i n) (wsp? (string-ref s i))) (loop (fx+ i 1)) i))])
        (let ([end (let loop ([i n])
                     (if (and (fx> i start) (wsp? (string-ref s (fx- i 1)))) (loop (fx- i 1)) i))])
          (substring s start end)))))

  (define (quote-string s)
    (call-with-string-output-port
      (lambda (out)
        (put-char out #\")
        (string-for-each
          (lambda (c)
            (when (or (char=? c #\\) (char=? c #\")) (put-char out #\\))
            (put-char out c))
          s)
        (put-char out #\"))))

  (define hex-digits (string->utf8 "0123456789ABCDEF"))

  (define (put-hex-byte! out b)
    (put-char out (integer->char (bytevector-u8-ref hex-digits (fxsrl b 4))))
    (put-char out (integer->char (bytevector-u8-ref hex-digits (fxand b 15)))))


  (define (split-string s separator?)
    (let ([n (string-length s)])
      (let loop ([i 0] [start 0] [parts '()])
        (cond
          [(fx= i n) (reverse (cons (substring s start n) parts))]
          [(separator? (string-ref s i))
           (loop (fx+ i 1) (fx+ i 1) (cons (substring s start i) parts))]
          [else (loop (fx+ i 1) start parts)]))))

  (define (dot? c) (char=? c #\.))

  (define (ldh? c) (or (ascii-letter-or-digit? c) (char=? c #\-)))

  (define (host-name-label? label)
    (let ([n (string-length label)])
      (and (fx<= 1 n 63)
           (string-every ldh? label)
           (not (char=? (string-ref label 0) #\-))
           (not (char=? (string-ref label (fx- n 1)) #\-)))))

  (define (a-label? label)
    (and (fx>= (string-length label) 4) (string-ci=? (substring label 0 4) "xn--")))

  ;; IDNA 2008 derives the code points it permits from these categories. UTS
  ;; 46, as the URL Standard applies it, also permits symbols such as emoji,
  ;; which no registry following IDNA 2008 issues.
  (define (idn-char? c)
    (or (char<? c #\x80)
        (memq (char-general-category c) '(Ll Lu Lo Lm Mn Mc Nd))))

  ;; The URL Standard's domain-to-ASCII skips UTS 46's hyphen, STD3 and length
  ;; checks, and returns an ASCII domain without checking its A-labels. Going
  ;; back to Unicode checks them: an A-label that does not decode to a valid
  ;; label is left as it was.
  (define (address-domain who domain)
    (let ([ascii (domain->ascii domain)])
      (unless ascii (invalid who "invalid domain" domain))
      (unless (fx<= (string-length ascii) 253)
        (invalid who "domain longer than 253 characters" domain))
      (unless (for-all host-name-label? (split-string ascii dot?))
        (invalid who "invalid domain label" domain))
      (let ([unicode (domain->unicode ascii)])
        (when (exists a-label? (split-string unicode dot?))
          (invalid who "invalid domain label" domain))
        (unless (string-every idn-char? unicode)
          (invalid who "invalid character in a domain label" domain)))
      ascii))


  (define (dot-atom? s)
    (for-all (lambda (atom) (and (fx> (string-length atom) 0) (string-every atext? atom)))
             (split-string s (lambda (c) (char=? c #\.)))))

  (define (address->addr-spec who address)
    (let ([at (let loop ([i (fx- (string-length address) 1)])
                (cond
                  [(fx< i 0) (invalid who "address has no @" address)]
                  [(char=? (string-ref address i) #\@) i]
                  [else (loop (fx- i 1))]))])
      (let ([local (substring address 0 at)]
            [domain (substring address (fx+ at 1) (string-length address))])
        (unless (and (fx<= 1 (string-length local) 64)
                     (string-every (lambda (c) (char<=? #\space c #\x7e)) local))
          (invalid who "local part must be 1 to 64 printable ASCII characters" address))
        (string-append (if (dot-atom? local) local (quote-string local))
          "@" (address-domain who domain)))))

  (define-record-type mailbox
    (fields display-name addr-spec)
    (sealed #t)
    (protocol
      (lambda (new)
        (lambda (display-name address)
          (define who 'make-mailbox)
          (when display-name (check-header-text who display-name))
          (check-header-text who address)
          (new (and display-name
                    (let ([name (trim-whitespace display-name)])
                      (and (fx> (string-length name) 0) name)))
               (address->addr-spec who address))))))


  (define-record-type field-writer
    (fields who port (mutable column))
    (sealed #t))

  (define (put-newline! w)
    (put-string (field-writer-port w) "\r\n")
    (field-writer-column-set! w 0))

  (define (put-on-line! w separator text)
    (let ([port (field-writer-port w)]
          [column (fx+ (field-writer-column w) (string-length separator) (string-length text))])
      (put-string port separator)
      (put-string port text)
      (field-writer-column-set! w column)
      (when (fx> column max-octets)
        (invalid (field-writer-who w) "header line longer than 998 octets" text))))

  ;; Folding goes before the separator, which must be white space, so that
  ;; unfolding gives back the same text. RFC 5322 section 2.2.3 allows a fold
  ;; before the first token too: that line still holds the field name.
  (define (put-token! w separator token)
    (when (fx> (fx+ (field-writer-column w) (string-length separator) (string-length token))
               max-line)
      (put-newline! w))
    (put-on-line! w separator token))

  (define (field->string who name put-body!)
    (call-with-string-output-port
      (lambda (port)
        (put-string port name)
        (put-char port #\:)
        (put-body! (make-field-writer who port (fx+ (string-length name) 1)))
        (put-string port "\r\n"))))

  (define (generated-field who name tokens)
    (field->string who name
      (lambda (w) (for-each (lambda (token) (put-token! w " " token)) tokens))))


  (define encoded-word-prefix-q "=?UTF-8?Q?")
  (define encoded-word-prefix-b "=?UTF-8?B?")
  (define encoded-word-overhead 12)
  ;; Room for the overhead and the longest character, 4 octets as Q. A word
  ;; never exceeds RFC 2047's 75 characters, because it follows white space
  ;; on a line of at most 76.
  (define min-encoded-word 24)

  ;; RFC 2047 section 5 (3) allows only these unencoded in a phrase; using
  ;; them everywhere makes one encoder serve every header.
  (define (q-literal? b)
    (or (fx<= 97 b 122) (fx<= 65 b 90) (fx<= 48 b 57)
        (fx= b 33) (fx= b 42) (fx= b 43) (fx= b 45) (fx= b 47)))

  (define (q-width b)
    (if (or (q-literal? b) (fx= b 32)) 1 3))

  (define (q-length bytes)
    (fold-left (lambda (sum bv) (fold-left (lambda (sum b) (fx+ sum (q-width b))) sum
                                           (bytevector->u8-list bv)))
               0 bytes))

  (define (b-length octets) (fx* 4 (fxquotient (fx+ octets 2) 3)))

  (define (q-encode bv)
    (call-with-string-output-port
      (lambda (out)
        (for-each
          (lambda (b)
            (cond
              [(q-literal? b) (put-char out (integer->char b))]
              [(fx= b 32) (put-char out #\_)]
              [else (put-char out #\=) (put-hex-byte! out b)]))
          (bytevector->u8-list bv)))))

  (define (bytevector-concatenate bvs)
    (let-values ([(port extract) (open-bytevector-output-port)])
      (for-each (lambda (bv) (put-bytevector port bv)) bvs)
      (extract)))

  ;; Each encoded word holds whole characters (RFC 2047 section 5), so it
  ;; decodes on its own.
  (define (put-encoded! w separator text)
    (let* ([chars (map (lambda (c) (string->utf8 (string c))) (string->list text))]
           ;; Q stays readable for mostly Latin text, so it is chosen unless
           ;; it is 5 or more characters longer than B, as Python's email does.
           [q? (fx< (fx- (q-length chars)
                         (b-length (fold-left (lambda (n bv) (fx+ n (bytevector-length bv))) 0 chars)))
                    5)])
      (define (width octets q-octets)
        (fx+ encoded-word-overhead (if q? q-octets (b-length octets))))
      (define (take-word chars room)
        (let loop ([chars chars] [taken '()] [octets 0] [q-octets 0])
          (if (null? chars)
              (values (reverse taken) '())
              (let* ([bv (car chars)]
                     [octets* (fx+ octets (bytevector-length bv))]
                     [q-octets* (fx+ q-octets (q-length (list bv)))])
                (if (and (pair? taken) (fx> (width octets* q-octets*) room))
                    (values (reverse taken) chars)
                    (loop (cdr chars) (cons bv taken) octets* q-octets*))))))
      (let loop ([chars chars] [separator separator])
        (unless (null? chars)
          (when (fx< (fx- max-line (field-writer-column w) (string-length separator))
                     min-encoded-word)
            (put-newline! w))
          (let ([room (fxmax min-encoded-word
                             (fx- max-line (field-writer-column w) (string-length separator)))])
            (let-values ([(word rest) (take-word chars room)])
              (let ([octets (bytevector-concatenate word)])
                (put-on-line! w separator
                  (if q?
                      (string-append encoded-word-prefix-q (q-encode octets) "?=")
                      (string-append encoded-word-prefix-b (bytevector->base64 octets) "?="))))
              (loop rest " ")))))))


  (define (split-words text)
    (let ([n (string-length text)])
      (let loop ([i 0] [words '()])
        (if (fx= i n)
            (reverse words)
            (let* ([word-start (let skip ([j i])
                                 (if (and (fx< j n) (wsp? (string-ref text j))) (skip (fx+ j 1)) j))]
                   [word-end (let skip ([j word-start])
                               (if (and (fx< j n) (not (wsp? (string-ref text j)))) (skip (fx+ j 1)) j))])
              (loop word-end
                    (cons (cons (substring text i word-start) (substring text word-start word-end))
                          words)))))))

  ;; A word that looks like an encoded word would be decoded by the reader,
  ;; and a word longer than a line cannot be folded.
  (define (word-needs-encoding? word)
    (or (not (string-every (lambda (c) (char<? c #\x80)) word))
        (string-contains? word "=?")
        (fx> (string-length word) (fx- max-line 1))))

  (define (put-unstructured! w text)
    (define (space-before entry) (car entry))
    (define (word entry) (cdr entry))
    (define (encoded-entry? entry)
      (or (word-needs-encoding? (word entry))
          (fx> (fx+ (string-length (space-before entry)) (string-length (word entry))) max-line)))
    (let loop ([entries (split-words (trim-whitespace text))] [first? #t])
      (unless (null? entries)
        (let ([space (if first? " " (space-before (car entries)))])
          (if (encoded-entry? (car entries))
              ;; White space between two encoded words is dropped by the reader,
              ;; so a run of words to encode becomes one text, spaces included.
              ;; White space too wide to share a line with an encoded word goes
              ;; inside the word, since a folded line cannot be white space alone.
              (let-values ([(separator lead)
                            (if (fx<= (fx+ (string-length space) min-encoded-word) max-line)
                                (values space "")
                                (values (substring space 0 1) (substring space 1 (string-length space))))]
                           [(port extract) (open-string-output-port)])
                (put-string port lead)
                (put-string port (word (car entries)))
                (let run ([entries (cdr entries)])
                  (if (and (pair? entries) (encoded-entry? (car entries)))
                      (begin
                        (put-string port (space-before (car entries)))
                        (put-string port (word (car entries)))
                        (run (cdr entries)))
                      (begin
                        (put-encoded! w separator (extract))
                        (loop entries #f)))))
              (begin
                (put-token! w space (word (car entries)))
                (loop (cdr entries) #f)))))))


  ;; MIME-Version and the Content- fields the body needs are written by
  ;; build-message; a second copy would contradict them.
  (define generated-header-names
    '("MIME-Version" "Content-Type" "Content-Transfer-Encoding" "Content-Disposition"))

  ;; RFC 5322 section 3.6: at most one of each.
  (define single-header-names
    '("Date" "From" "Sender" "Reply-To" "To" "Cc" "Bcc" "Message-ID" "In-Reply-To"
      "References" "Subject"))

  ;; Free text or an encoded word would break the syntax RFC 5322 section 3.6
  ;; gives these fields (RFC 2047 section 5).
  (define header-builders
    '(("Date" . make-date-header) ("Resent-Date" . make-date-header)
      ("From" . make-address-header) ("Sender" . make-address-header)
      ("Reply-To" . make-address-header) ("To" . make-address-header)
      ("Cc" . make-address-header) ("Bcc" . make-address-header)
      ("Resent-From" . make-address-header) ("Resent-Sender" . make-address-header)
      ("Resent-To" . make-address-header) ("Resent-Cc" . make-address-header)
      ("Resent-Bcc" . make-address-header)
      ("Message-ID" . make-message-id-header) ("In-Reply-To" . make-message-id-header)
      ("References" . make-message-id-header) ("Resent-Message-ID" . make-message-id-header)
      ("Subject" . make-text-header) ("Comments" . make-text-header)))

  ;; The name and its colon cannot be folded, so they must fit on a line.
  (define (check-header-name who name)
    (check-string who name)
    (unless (and (fx< 0 (string-length name) max-line)
                 (string-every (lambda (c) (and (printable-ascii? c) (not (char=? c #\:)))) name))
      (invalid who "invalid header field name" name))
    (when (find (lambda (generated) (string-ci=? name generated)) generated-header-names)
      (invalid who "build-message writes this header field itself" name))
    (let ([builder (find (lambda (entry) (string-ci=? name (car entry))) header-builders)])
      (when (and builder (not (eq? (cdr builder) who)))
        (invalid who "this header field has another builder" name (cdr builder)))))

  (define-record-type header
    (fields name field mailbox-count)
    (sealed #t))

  (define (make-text-header name text)
    (define who 'make-text-header)
    (check-header-name who name)
    (check-header-text who text)
    (make-header name (field->string who name (lambda (w) (put-unstructured! w text))) 0))

  (define (display-name-atoms name)
    (let ([words (split-string name (lambda (c) (char=? c #\space)))])
      (and (for-all (lambda (word)
                      (and (fx< 0 (string-length word) max-line) (string-every atext? word)))
                    words)
           words)))

  ;; RFC 2047 forbids encoded words in a quoted string, but Python's email
  ;; decodes them there, so a name containing "=?" is itself encoded.
  (define (put-display-name! w separator name)
    (cond
      [(string-contains? name "=?") (put-encoded! w separator name)]
      [(display-name-atoms name)
       => (lambda (atoms)
            (put-token! w separator (car atoms))
            (for-each (lambda (atom) (put-token! w " " atom)) (cdr atoms)))]
      [(and (string-every (lambda (c) (char<=? #\space c #\x7e)) name)
            (let ([quoted (quote-string name)])
              (and (fx< (string-length quoted) max-line) quoted)))
       => (lambda (quoted) (put-token! w separator quoted))]
      [else (put-encoded! w separator name)]))

  (define (put-mailbox! w mailbox last?)
    (let ([comma (if last? "" ",")]
          [name (mailbox-display-name mailbox)]
          [addr-spec (mailbox-addr-spec mailbox)])
      (cond
        [name
         (put-display-name! w " " name)
         (put-token! w " " (string-append "<" addr-spec ">" comma))]
        [else (put-token! w " " (string-append addr-spec comma))])))

  ;; RFC 5322 sections 3.6.2, 3.6.4 and 3.6.6 give each of these one mailbox
  ;; or one identifier.
  (define single-value-header-names
    '("Sender" "Resent-Sender" "Message-ID" "Resent-Message-ID"))

  (define (check-value-count who name values)
    (when (and (pair? (cdr values))
               (find (lambda (single) (string-ci=? name single)) single-value-header-names))
      (invalid who "this header field takes one value" name)))

  (define (make-address-header name mailboxes)
    (define who 'make-address-header)
    (check-header-name who name)
    (check-list who mailboxes)
    (unless (and (pair? mailboxes) (for-all mailbox? mailboxes))
      (assertion-violationf who "~s is not a nonempty list of mailboxes" mailboxes))
    (check-value-count who name mailboxes)
    (make-header name
      (field->string who name
        (lambda (w)
          (let loop ([mailboxes mailboxes])
            (unless (null? mailboxes)
              (put-mailbox! w (car mailboxes) (null? (cdr mailboxes)))
              (loop (cdr mailboxes))))))
      (length mailboxes)))

  ;; RFC 5322 section 3.6.4 is stricter; this accepts any identifier an old
  ;; message may carry that cannot break the field.
  (define (message-id? s)
    (let ([n (string-length s)])
      (and (fx>= n 3)
           (char=? (string-ref s 0) #\<)
           (char=? (string-ref s (fx- n 1)) #\>)
           (string-every (lambda (c) (and (printable-ascii? c) (not (char-in? c '(#\< #\>)))))
                         (substring s 1 (fx- n 1))))))

  (define (make-message-id-header name ids)
    (define who 'make-message-id-header)
    (check-header-name who name)
    (check-list who ids)
    (unless (pair? ids) (assertion-violationf who "~s is an empty list" ids))
    (check-value-count who name ids)
    (for-each
      (lambda (id)
        (check-header-text who id)
        (unless (message-id? id) (invalid who "invalid message identifier" id)))
      ids)
    (make-header name (generated-field who name ids) 0))


  (define (check-subtype who subtype)
    (check-string who subtype)
    (unless (token? subtype) (invalid who "invalid media subtype" subtype)))

  (define-record-type text-part
    (fields subtype data)
    (sealed #t)
    (protocol
      (lambda (new)
        (lambda (subtype text)
          (define who 'make-text-part)
          (check-subtype who subtype)
          (check-string who text)
          (new subtype (string->utf8 text))))))

  (define (check-filename who filename)
    (check-header-text who filename)
    (when (or (fx= (string-length filename) 0) (string-contains? filename "\t"))
      (invalid who "invalid filename" filename)))

  ;; RFC 2045 section 6.4 and RFC 2046 section 5.2 allow no base64 for these;
  ;; other message subtypes may be encoded, as RFC 6532 section 3.5 says of
  ;; message/global.
  (define (composite-type? type subtype)
    (or (string-ci=? type "multipart")
        (and (string-ci=? type "message")
             (exists (lambda (s) (string-ci=? subtype s)) '("rfc822" "partial" "external-body")))))

  ;; utf8->string replaces what it cannot decode instead of failing. RFC 3629
  ;; section 4 also refuses overlong forms, surrogates and code points past
  ;; U+10FFFF.
  (define (utf-8? bv)
    (let ([n (bytevector-length bv)])
      (define (byte-in? i low high)
        (and (fx< i n) (fx<= low (bytevector-u8-ref bv i) high)))
      (define (sequence-end i size second-low second-high)
        (and (byte-in? (fx+ i 1) second-low second-high)
             (let tail ([k 2])
               (cond
                 [(fx= k size) (fx+ i size)]
                 [(byte-in? (fx+ i k) #x80 #xBF) (tail (fx+ k 1))]
                 [else #f]))))
      (let loop ([i 0])
        (or (fx= i n)
            (let* ([b (bytevector-u8-ref bv i)]
                   [next (cond
                           [(fx< b #x80) (fx+ i 1)]
                           [(fx<= #xC2 b #xDF) (sequence-end i 2 #x80 #xBF)]
                           [(fx= b #xE0) (sequence-end i 3 #xA0 #xBF)]
                           [(fx= b #xED) (sequence-end i 3 #x80 #x9F)]
                           [(fx<= #xE1 b #xEF) (sequence-end i 3 #x80 #xBF)]
                           [(fx= b #xF0) (sequence-end i 4 #x90 #xBF)]
                           [(fx<= #xF1 b #xF3) (sequence-end i 4 #x80 #xBF)]
                           [(fx= b #xF4) (sequence-end i 4 #x80 #x8F)]
                           [else #f])])
              (and next (loop next)))))))

  (define (text-type? content-type)
    (and (fx> (string-length content-type) 5)
         (string-ci=? (substring content-type 0 5) "text/")))

  (define-record-type attachment
    (fields content-type filename data)
    (sealed #t)
    (protocol
      (lambda (new)
        (lambda (content-type filename data)
          (define who 'make-attachment)
          (check-string who content-type)
          (let ([parts (split-string content-type (lambda (c) (char=? c #\/)))])
            (unless (and (fx= (length parts) 2) (for-all token? parts))
              (invalid who "invalid content type" content-type))
            (when (composite-type? (car parts) (cadr parts))
              (invalid who "a composite type cannot be base64-encoded" content-type)))
          (check-filename who filename)
          (unless (bytevector? data) (assertion-violationf who "~s is not a bytevector" data))
          (when (and (text-type? content-type) (not (utf-8? data)))
            (invalid who "text attachment data is not UTF-8" content-type))
          (new content-type filename data)))))

  (define (entity? x)
    (or (text-part? x) (attachment? x) (multipart? x) (message-part? x)))

  (define-record-type multipart
    (fields subtype parts)
    (sealed #t)
    (protocol
      (lambda (new)
        (lambda (subtype parts)
          (define who 'make-multipart)
          (check-subtype who subtype)
          (check-list who parts)
          (unless (and (pair? parts) (for-all entity? parts))
            (assertion-violationf who "~s is not a nonempty list of body parts" parts))
          (new subtype parts)))))

  ;; RFC 2046 section 5.2.1 allows only 7bit, 8bit and binary for
  ;; message/rfc822, and SMTP without BINARYMIME carries only lines of CRLF-ended
  ;; text up to 998 octets without NUL, so the message's own line ends are
  ;; rewritten to CRLF and anything else is refused.
  (define (normalize-message who message)
    (let ([n (bytevector-length message)])
      (let-values ([(port extract) (open-bytevector-output-port)])
        (let loop ([i 0] [line-length 0] [eight-bit? #f])
          (define (line-end next)
            (put-u8 port 13)
            (put-u8 port 10)
            (loop next 0 eight-bit?))
          (if (fx= i n)
              (begin
                (unless (fx= line-length 0)
                  (put-u8 port 13)
                  (put-u8 port 10))
                (values (extract) (if eight-bit? "8bit" "7bit")))
              (let ([b (bytevector-u8-ref message i)])
                (cond
                  [(fx= b 10) (line-end (fx+ i 1))]
                  [(fx= b 13)
                   (line-end (if (and (fx< (fx+ i 1) n) (fx= (bytevector-u8-ref message (fx+ i 1)) 10))
                                 (fx+ i 2)
                                 (fx+ i 1)))]
                  [(fx= b 0) (invalid who "message contains a NUL octet" i)]
                  [(fx= line-length max-octets)
                   (invalid who "message has a line longer than 998 octets" i)]
                  [else
                   (put-u8 port b)
                   (loop (fx+ i 1) (fx+ line-length 1) (or eight-bit? (fx>= b 128)))])))))))

  (define-record-type (message-part new-message-part message-part?)
    (fields message transfer-encoding filename)
    (sealed #t))

  (define make-message-part
    (case-lambda
      [(message) (%make-message-part 'make-message-part message #f)]
      [(message filename)
       (check-filename 'make-message-part filename)
       (%make-message-part 'make-message-part message filename)]))

  (define (%make-message-part who message filename)
    (unless (bytevector? message) (assertion-violationf who "~s is not a bytevector" message))
    (let-values ([(message transfer-encoding) (normalize-message who message)])
      (new-message-part message transfer-encoding filename)))


  ;; A lone CR is encoded as data: as a line break it would change the text.
  (define (quoted-printable-octets bv)
    (let* ([n (bytevector-length bv)]
           [out (make-bytevector (fx+ (fx* 3 n) (fx* 3 (fx+ (fxquotient n 24) 1))))])
      (define (byte i) (bytevector-u8-ref bv i))
      (define (line-break-at? i)
        (or (fx= i n)
            (fx= (byte i) 10)
            (and (fx= (byte i) 13) (fx< (fx+ i 1) n) (fx= (byte (fx+ i 1)) 10))))
      (define (put-line-end! j)
        (bytevector-u8-set! out j 13)
        (bytevector-u8-set! out (fx+ j 1) 10))
      (let loop ([i 0] [j 0] [column 0])
        (if (fx= i n)
            (bytevector-truncate! out j)
            (let ([b (byte i)])
              (cond
                [(fx= b 10) (put-line-end! j) (loop (fx+ i 1) (fx+ j 2) 0)]
                [(and (fx= b 13) (line-break-at? i))
                 (put-line-end! j)
                 (loop (fx+ i 2) (fx+ j 2) 0)]
                [else
                 ;; White space before a line end would be lost in transport.
                 (let* ([literal? (if (or (fx= b 32) (fx= b 9))
                                      (not (line-break-at? (fx+ i 1)))
                                      (and (fx<= 33 b 126) (not (fx= b 61))))]
                        [width (if literal? 1 3)]
                        [soft-break? (fx> (fx+ column width) (fx- max-line 1))]
                        [j (if soft-break?
                               (begin
                                 (bytevector-u8-set! out j 61)
                                 (put-line-end! (fx+ j 1))
                                 (fx+ j 3))
                               j)]
                        [column (if soft-break? 0 column)])
                   (if literal?
                       (bytevector-u8-set! out j b)
                       (begin
                         (bytevector-u8-set! out j 61)
                         (bytevector-u8-set! out (fx+ j 1) (bytevector-u8-ref hex-digits (fxsrl b 4)))
                         (bytevector-u8-set! out (fx+ j 2) (bytevector-u8-ref hex-digits (fxand b 15)))))
                   (loop (fx+ i 1) (fx+ j width) (fx+ column width)))]))))))

  (define (bytevector->quoted-printable bv)
    (unless (bytevector? bv)
      (assertion-violationf 'bytevector->quoted-printable "~s is not a bytevector" bv))
    (utf8->string (quoted-printable-octets bv)))


  (define (attribute-char? c)
    (and (token-char? c) (not (char-in? c '(#\* #\' #\%)))))

  (define (percent-encode-char c)
    (if (attribute-char? c)
        (string c)
        (call-with-string-output-port
          (lambda (out)
            (for-each (lambda (b) (put-char out #\%) (put-hex-byte! out b))
                      (bytevector->u8-list (string->utf8 (string c))))))))

  ;; A parameter can be folded onto a line of its own, as " name=value;".
  (define (parameter-fits? s) (fx<= (fx+ (string-length s) 2) max-line))

  (define (extended-parameters name value)
    (let ([units (map percent-encode-char (string->list value))]
          [single (string-append name "*=UTF-8''")])
      (if (parameter-fits? (apply string-append single units))
          (list (apply string-append single units))
          (let loop ([units units] [index 0] [parameters '()])
            (if (null? units)
                (reverse parameters)
                (let ([start (string-append name "*" (number->string index) "*="
                               (if (fx= index 0) "UTF-8''" ""))])
                  (let fill ([units units] [text start] [any? #f])
                    (if (and (pair? units)
                             (or (not any?) (parameter-fits? (string-append text (car units)))))
                        (fill (cdr units) (string-append text (car units)) #t)
                        (loop units (fx+ index 1) (cons text parameters))))))))))

  ;; Python's email ends a token at "*" or "'", Emacs reads backslashes in a
  ;; quoted string literally, and both decode "=?" in a quoted string as an
  ;; encoded word; RFC 2231's form is read the same by all of them.
  (define (filename-parameters filename)
    (let ([simple (cond
                    [(string-every attribute-char? filename) filename]
                    [(and (string-every (lambda (c) (and (char<=? #\space c #\x7e) (not (char-in? c '(#\" #\\)))))
                                        filename)
                          (not (string-contains? filename "=?")))
                     (string-append "\"" filename "\"")]
                    [else #f])])
      (if (and simple (parameter-fits? (string-append "filename=" simple)))
          (list (string-append "filename=" simple))
          (extended-parameters "filename" filename))))

  (define (with-separators tokens)
    (let loop ([tokens tokens])
      (if (null? (cdr tokens))
          tokens
          (cons (string-append (car tokens) ";") (loop (cdr tokens))))))

  (define (disposition-field who filename)
    (generated-field who "Content-Disposition"
      (with-separators (cons "attachment" (if filename (filename-parameters filename) '())))))


  (define (put-ascii! port s) (put-bytevector port (string->utf8 s)))

  (define (random-octets n)
    (call-with-port (open-file-input-port "/dev/urandom")
      (lambda (port) (get-bytevector-n port n))))

  ;; "=_" cannot occur in quoted-printable or base64, so only an embedded
  ;; message, written as it is, can contain the boundary.
  (define (new-boundary)
    (string-append "=_" (bytevector->base64url (random-octets 18))))

  (define (bytevector-contains? haystack needle)
    (let ([n (bytevector-length haystack)] [m (bytevector-length needle)])
      (let loop ([i 0])
        (and (fx<= (fx+ i m) n)
             (or (let compare ([k 0])
                   (or (fx= k m)
                       (and (fx= (bytevector-u8-ref haystack (fx+ i k))
                                 (bytevector-u8-ref needle k))
                            (compare (fx+ k 1)))))
                 (loop (fx+ i 1)))))))

  (define (embedded-messages entity)
    (cond
      [(message-part? entity) (list (message-part-message entity))]
      [(multipart? entity) (apply append (map embedded-messages (multipart-parts entity)))]
      [else '()]))

  (define (boundary-for entity)
    (let ([messages (embedded-messages entity)])
      (let retry ()
        (let* ([boundary (new-boundary)]
               [delimiter (string->utf8 (string-append "--" boundary))])
          (if (exists (lambda (m) (bytevector-contains? m delimiter)) messages)
              (retry)
              boundary)))))

  (define (put-base64-lines! port data)
    (let* ([s (bytevector->base64 data)]
           [n (string-length s)]
           [out (make-bytevector (fx+ n (fx* 2 (fxquotient (fx+ n 75) 76))))])
      (let loop ([i 0] [j 0])
        (when (fx< i n)
          (let ([end (fxmin n (fx+ i 76))])
            (do ([k i (fx+ k 1)] [j j (fx+ j 1)]) ((fx= k end))
              (bytevector-u8-set! out j (char->integer (string-ref s k))))
            (let ([j (fx+ j (fx- end i))])
              (bytevector-u8-set! out j 13)
              (bytevector-u8-set! out (fx+ j 1) 10)
              (loop end (fx+ j 2))))))
      (put-bytevector port out)))

  (define (put-entity! who port entity)
    (cond
      [(text-part? entity)
       (put-ascii! port
         (generated-field who "Content-Type"
           (list (string-append "text/" (text-part-subtype entity) ";") "charset=UTF-8")))
       (put-ascii! port "Content-Transfer-Encoding: quoted-printable\r\n\r\n")
       (let* ([encoded (quoted-printable-octets (text-part-data entity))]
              [n (bytevector-length encoded)])
         (put-bytevector port encoded)
         ;; A soft line break ends the last line without adding a line break
         ;; to the text.
         (unless (or (fx= n 0) (fx= (bytevector-u8-ref encoded (fx- n 1)) 10))
           (put-ascii! port "=\r\n")))]
      [(attachment? entity)
       (put-ascii! port
         (generated-field who "Content-Type"
           (let ([content-type (attachment-content-type entity)])
             ;; RFC 2046 section 4.1.2: text without a charset parameter is
             ;; read as US-ASCII.
             (if (text-type? content-type)
                 (list (string-append content-type ";") "charset=UTF-8")
                 (list content-type)))))
       (put-ascii! port "Content-Transfer-Encoding: base64\r\n")
       (put-ascii! port (disposition-field who (attachment-filename entity)))
       (put-ascii! port "\r\n")
       (put-base64-lines! port (attachment-data entity))]
      [(multipart? entity)
       (let ([boundary (boundary-for entity)])
         (put-ascii! port
           (generated-field who "Content-Type"
             (list (string-append "multipart/" (multipart-subtype entity) ";")
                   (string-append "boundary=\"" boundary "\""))))
         (put-ascii! port "\r\n")
         (for-each
           (lambda (part)
             (put-ascii! port (string-append "--" boundary "\r\n"))
             (put-entity! who port part)
             (put-ascii! port "\r\n"))
           (multipart-parts entity))
         (put-ascii! port (string-append "--" boundary "--\r\n")))]
      [(message-part? entity)
       (put-ascii! port "Content-Type: message/rfc822\r\n")
       (put-ascii! port
         (string-append "Content-Transfer-Encoding: " (message-part-transfer-encoding entity) "\r\n"))
       (put-ascii! port (disposition-field who (message-part-filename entity)))
       (put-ascii! port "\r\n")
       (put-bytevector port (message-part-message entity))]))

  (define (check-headers who headers)
    (check-list who headers)
    (unless (for-all header? headers)
      (assertion-violationf who "~s is not a list of header fields" headers))
    (let ([names (map header-name headers)])
      (define (named? required) (find (lambda (name) (string-ci=? name required)) names))
      (for-each
        (lambda (required)
          (unless (named? required)
            (invalid who "a message needs this header field" required)))
        '("From" "Date"))
      (when (and (exists (lambda (h) (and (string-ci=? (header-name h) "From") (fx> (header-mailbox-count h) 1)))
                         headers)
                 (not (named? "Sender")))
        (invalid who "a From field with several mailboxes needs a Sender field" "Sender"))
      (for-each
        (lambda (single)
          (when (fx> (length (filter (lambda (name) (string-ci=? name single)) names)) 1)
            (invalid who "a message can have only one of this header field" single)))
        single-header-names)))

  (define (build-message headers body)
    (define who 'build-message)
    (check-headers who headers)
    (unless (entity? body) (assertion-violationf who "~s is not a body part" body))
    (let-values ([(port extract) (open-bytevector-output-port)])
      (for-each (lambda (header) (put-ascii! port (header-field header))) headers)
      (put-ascii! port "MIME-Version: 1.0\r\n")
      (put-entity! who port body)
      (extract)))


  ;; The random part keeps identifiers made in the same second apart.
  (define (make-message-id domain)
    (define who 'make-message-id)
    (check-header-text who domain)
    (let ([ascii-domain (address-domain who domain)])
      (string-append "<"
        (string-downcase (number->string (time-second (current-time)) 36))
        "."
        (string-downcase (number->string (bytevector-u64-ref (random-octets 8) 0 (endianness big)) 36))
        "@" ascii-domain ">")))

  (define day-names '#("Sun" "Mon" "Tue" "Wed" "Thu" "Fri" "Sat"))
  (define month-names '#("Jan" "Feb" "Mar" "Apr" "May" "Jun" "Jul" "Aug" "Sep" "Oct" "Nov" "Dec"))

  (define (date->rfc5322-string date)
    (let ([parts (rfc5322-date-parts 'date->rfc5322-string date)])
      (fold-left (lambda (text part) (string-append text " " part)) (car parts) (cdr parts))))

  ;; RFC 5322 section 3.3 allows folding white space between the parts of a
  ;; date.
  (define (make-date-header name date)
    (define who 'make-date-header)
    (check-header-name who name)
    (make-header name (generated-field who name (rfc5322-date-parts who date)) 0))

  (define (rfc5322-date-parts who date)
    (unless (date? date) (assertion-violationf who "~s is not a date" date))
    (let ([offset (date-zone-offset date)])
      (unless (fx= (fxmod offset 60) 0)
        (invalid who "zone offset is not a whole number of minutes" offset))
      (let ([minutes (fxquotient (fxabs offset) 60)])
        (list (string-append (vector-ref day-names (date-week-day date)) ",")
              (format "~2,'0d" (date-day date))
              (vector-ref month-names (fx- (date-month date) 1))
              (format "~4,'0d" (date-year date))
              (format "~2,'0d:~2,'0d:~2,'0d" (date-hour date) (date-minute date) (date-second date))
              (format "~a~2,'0d~2,'0d" (if (fx< offset 0) "-" "+") (fxquotient minutes 60) (fxremainder minutes 60)))))))
