(import (chezscheme) (test) (mime punycode))

(define (code-points . points) (apply string (map integer->char points)))

;; RFC 3492 section 7.1. Sample (I) marks case with mixed-case annotation,
;; which this encoder does not write, so it is compared without case.
(define samples
  (list
    (list "A" (code-points #x644 #x64A #x647 #x645 #x627 #x628 #x62A #x643 #x644 #x645 #x648
                #x634 #x639 #x631 #x628 #x64A #x61F)
          "egbpdaj6bu4bxfgehfvwxn")
    (list "B" (code-points #x4ED6 #x4EEC #x4E3A #x4EC0 #x4E48 #x4E0D #x8BF4 #x4E2D #x6587)
          "ihqwcrb4cv8a8dqg056pqjye")
    (list "C" (code-points #x4ED6 #x5011 #x7232 #x4EC0 #x9EBD #x4E0D #x8AAA #x4E2D #x6587)
          "ihqwctvzc91f659drss3x8bo0yb")
    (list "D" (code-points #x50 #x72 #x6F #x10D #x70 #x72 #x6F #x73 #x74 #x11B #x6E #x65 #x6D
                #x6C #x75 #x76 #xED #x10D #x65 #x73 #x6B #x79)
          "Proprostnemluvesky-uyb24dma41a")
    (list "E" (code-points #x5DC #x5DE #x5D4 #x5D4 #x5DD #x5E4 #x5E9 #x5D5 #x5D8 #x5DC #x5D0
                #x5DE #x5D3 #x5D1 #x5E8 #x5D9 #x5DD #x5E2 #x5D1 #x5E8 #x5D9 #x5EA)
          "4dbcagdahymbxekheh6e0a7fei0b")
    (list "F" (code-points #x92F #x939 #x932 #x94B #x917 #x939 #x93F #x928 #x94D #x926 #x940
                #x915 #x94D #x92F #x94B #x902 #x928 #x939 #x940 #x902 #x92C #x94B #x932 #x938
                #x915 #x924 #x947 #x939 #x948 #x902)
          "i1baa7eci9glrd9b2ae1bj0hfcgg6iyaf8o0a1dig0cd")
    (list "G" (code-points #x306A #x305C #x307F #x3093 #x306A #x65E5 #x672C #x8A9E #x3092 #x8A71
                #x3057 #x3066 #x304F #x308C #x306A #x3044 #x306E #x304B)
          "n8jok5ay5dzabd5bym9f0cm5685rrjetr6pdxa")
    (list "H" (code-points #xC138 #xACC4 #xC758 #xBAA8 #xB4E0 #xC0AC #xB78C #xB4E4 #xC774 #xD55C
                #xAD6D #xC5B4 #xB97C #xC774 #xD574 #xD55C #xB2E4 #xBA74 #xC5BC #xB9C8 #xB098
                #xC88B #xC744 #xAE4C)
          "989aomsvi5e83db1d2a355cv1e0vak1dwrv93d5xbh15a0dt30a5jpsd879ccm6fea98c")
    (list "I" (code-points #x43F #x43E #x447 #x435 #x43C #x443 #x436 #x435 #x43E #x43D #x438
                #x43D #x435 #x433 #x43E #x432 #x43E #x440 #x44F #x442 #x43F #x43E #x440 #x443
                #x441 #x441 #x43A #x438)
          "b1abfaaepdrnnbgefbaDotcwatmq2g4l")
    (list "J" (code-points #x50 #x6F #x72 #x71 #x75 #xE9 #x6E #x6F #x70 #x75 #x65 #x64 #x65 #x6E
                #x73 #x69 #x6D #x70 #x6C #x65 #x6D #x65 #x6E #x74 #x65 #x68 #x61 #x62 #x6C #x61
                #x72 #x65 #x6E #x45 #x73 #x70 #x61 #xF1 #x6F #x6C)
          "PorqunopuedensimplementehablarenEspaol-fmd56a")
    (list "K" (code-points #x54 #x1EA1 #x69 #x73 #x61 #x6F #x68 #x1ECD #x6B #x68 #xF4 #x6E #x67
                #x74 #x68 #x1EC3 #x63 #x68 #x1EC9 #x6E #xF3 #x69 #x74 #x69 #x1EBF #x6E #x67
                #x56 #x69 #x1EC7 #x74)
          "TisaohkhngthchnitingVit-kjcr8268qyxafd2f1b9g")
    (list "L" (code-points #x33 #x5E74 #x42 #x7D44 #x91D1 #x516B #x5148 #x751F)
          "3B-ww4c5e180e575a65lsy2b")
    (list "M" (code-points #x5B89 #x5BA4 #x5948 #x7F8E #x6075 #x2D #x77 #x69 #x74 #x68 #x2D #x53
                #x55 #x50 #x45 #x52 #x2D #x4D #x4F #x4E #x4B #x45 #x59 #x53)
          "-with-SUPER-MONKEYS-pc58ag80a8qai00g7n9n")
    (list "N" (code-points #x48 #x65 #x6C #x6C #x6F #x2D #x41 #x6E #x6F #x74 #x68 #x65 #x72 #x2D
                #x57 #x61 #x79 #x2D #x305D #x308C #x305E #x308C #x306E #x5834 #x6240)
          "Hello-Another-Way--fc4qua05auwb3674vfr0b")
    (list "O" (code-points #x3072 #x3068 #x3064 #x5C4B #x6839 #x306E #x4E0B #x32)
          "2-u9tlzr9756bt3uc0v")
    (list "P" (code-points #x4D #x61 #x6A #x69 #x3067 #x4B #x6F #x69 #x3059 #x308B #x35 #x79D2
                #x524D)
          "MajiKoi5-783gue6qz075azm5e")
    (list "Q" (code-points #x30D1 #x30D5 #x30A3 #x30FC #x64 #x65 #x30EB #x30F3 #x30D0)
          "de-jg4avhby1noc0d")
    (list "R" (code-points #x305D #x306E #x30B9 #x30D4 #x30FC #x30C9 #x3067)
          "d9juau41awczczp")
    (list "S" "-> $1.00 <-" "-> $1.00 <--")))

(test "RFC 3492 section 7.1 samples"
  (for-each
    (lambda (sample)
      (let ([name (car sample)] [input (cadr sample)] [expected (caddr sample)])
        (if (string=? name "I")
            (check-compare string-ci=? expected (string->punycode input))
            (check-equal? (cons name expected) (cons name (string->punycode input))))))
    samples))

(test "labels used in domain names"
  (check-equal? "bcher-kva" (string->punycode "bücher"))
  (check-equal? "mnchen-3ya" (string->punycode "münchen"))
  (check-equal? "" (string->punycode ""))
  (check-equal? "abc-" (string->punycode "abc")))

(test "a non-string raises"
  (check-raises assertion-violation? (string->punycode 'bücher)))
