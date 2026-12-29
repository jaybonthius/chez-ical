#!chezscheme
(library (ical write)
  (export ical-write)
  (import (chezscheme) (ical data) (ical values))

  (define (escape-param s)
    (let-values ([(port extract) (open-string-output-port)])
      (do ([i 0 (fx+ i 1)])
          ((fx= i (string-length s)) (extract))
        (let ([c (string-ref s i)])
          (case c
            [(#\newline) (put-string port "^n")]
            [(#\^) (put-string port "^^")]
            [(#\") (put-string port "^'")]
            [else (put-char port c)])))))

  ;; Parameters whose values section 3.2 and RFC 7986 require to be quoted.
  (define quoted-parameters
    '("ALTREP" "DELEGATED-FROM" "DELEGATED-TO" "DIR" "MEMBER" "SENT-BY"))

  (define (needs-quotes? s)
    (let find ([i 0])
      (and (fx< i (string-length s))
           (or (memv (string-ref s i) '(#\: #\; #\,)) (find (fx+ i 1))))))

  (define (property-line property)
    (or (%ical-property-raw property)
        (let-values ([(port extract) (open-string-output-port)])
          (put-string port (ical-property-name property))
          (for-each
            (lambda (param)
              (put-char port #\;)
              (put-string port (car param))
              (let loop ([items (cdr param)] [separator #\=])
                (when (pair? items)
                  (put-char port separator)
                  (let ([v (escape-param (car items))])
                    (if (or (needs-quotes? v) (member (car param) quoted-parameters))
                        (begin (put-char port #\") (put-string port v) (put-char port #\"))
                        (put-string port v)))
                  (loop (cdr items) #\,))))
            (ical-property-params property))
          (put-char port #\:)
          (let-values ([(params text value)
                        (encode-value 'ical-write (ical-property-name property)
                          (ical-property-params property) (ical-property-value property))])
            (put-string port text))
          (extract))))

  (define crlf #vu8(13 10))
  (define fold #vu8(13 10 32))

  ;; Lines of at most 75 octets, never cut inside a character: a
  ;; continuation byte is 10xxxxxx.
  (define (put-line port line)
    (let* ([bytes (if (string? line) (string->utf8 line) line)]
           [n (bytevector-length bytes)])
      (let loop ([start 0] [limit 75])
        (if (fx<= (fx- n start) limit)
            (begin
              (put-bytevector port bytes start (fx- n start))
              (put-bytevector port crlf))
            (let back ([end (fx+ start limit)])
              (if (and (fx> end (fx+ start 1)) (fx= (fxand (bytevector-u8-ref bytes end) #xC0) #x80)
                       (fx> end (fx- (fx+ start limit) 4)))
                  (back (fx- end 1))
                  (begin
                    (put-bytevector port bytes start (fx- end start))
                    (put-bytevector port fold)
                    (loop end 74))))))))

  ;; A stack of what is left to write, so that nesting is not bounded by the
  ;; recursion of the writer.
  (define (put-component port component)
    (let loop ([pending (list component)])
      (when (pair? pending)
        (let ([x (car pending)])
          (cond
            [(string? x)
             (put-line port x)
             (loop (cdr pending))]
            [else
             (put-line port (string-append "BEGIN:" (ical-component-name x)))
             (for-each (lambda (p) (put-line port (property-line p))) (ical-component-properties x))
             (loop (append (ical-component-components x)
                     (cons (string-append "END:" (ical-component-name x)) (cdr pending))))])))))

  ;; Writes a component, or a list of them, to a binary port.
  (define (ical-write components port)
    (unless (and (output-port? port) (binary-port? port))
      (assertion-violationf 'ical-write "~s is not a binary output port" port))
    (cond
      [(ical-component? components) (put-component port components)]
      [(and (list? components) (for-all ical-component? components))
       (for-each (lambda (c) (put-component port c)) components)]
      [else (assertion-violationf 'ical-write "~s is not a component or a list of them" components)])))
