(import (chezscheme) (datetime) (ical) (test) (helpers))

(define (line-of property)
  (let* ([text (ical->string (make-ical-component "VEVENT" (list property) '()))]
         [body (substring text (string-length "BEGIN:VEVENT\r\n") (- (string-length text) (string-length "END:VEVENT\r\n")))])
    body))

(define (unfold s)
  (let-values ([(port extract) (open-string-output-port)])
    (let loop ([i 0])
      (cond
        [(= i (string-length s)) (extract)]
        [(and (< (+ i 2) (string-length s)) (string=? (substring s i (+ i 3)) "\r\n ")) (loop (+ i 3))]
        [else (put-char port (string-ref s i)) (loop (+ i 1))]))))

(define (written name . rest) (unfold (line-of (apply make-ical-property name rest))))

(define (files)
  (map (lambda (f) (string-append "tests/files/" f))
    (sort string<? (filter (lambda (f) (equal? (path-extension f) "ics")) (directory-list "tests/files")))))

(define (read-file path)
  (call-with-port (open-file-input-port path) get-bytevector-all))

(define (crlf-unfolded bytes)
  (let ([s (unfold (utf8->string bytes))])
    s))

(test "TEXT is escaped and URIs are not"
  (check-equal? "SUMMARY:a\\\\b\\;c\\,d\\ne\\nf\r\n" (written "SUMMARY" "a\\b;c,d\r\ne\rf"))
  (check-equal? "URL:http://example.com/a,b;c\r\n" (written "URL" "http://example.com/a,b;c"))
  (check-equal? "CATEGORIES:A\\,B,C\r\n" (written "CATEGORIES" '("A,B" "C"))))

(test "parameters are quoted and encoded"
  (check-equal? "ATTENDEE;CN=\"Doe, J ^'x^' ^^ ^n\";SENT-BY=\"mailto:a@example.com\":mailto:b@example.com\r\n"
    (written "ATTENDEE" '(("CN" "Doe, J \"x\" ^ \n") ("SENT-BY" "mailto:a@example.com")) "mailto:b@example.com"))
  (check-equal? "ATTENDEE;MEMBER=\"mailto:a@example.com\",\"mailto:c@example.com\":mailto:b@example.com\r\n"
    (written "ATTENDEE" '(("MEMBER" "mailto:a@example.com" "mailto:c@example.com")) "mailto:b@example.com")))

(test "VALUE, ENCODING and TZID are added as the value needs"
  (check-equal? "DTSTART;VALUE=DATE:20260102\r\n" (written "DTSTART" (make-plain-date 2026 1 2)))
  (check-equal? "DTSTART:20260102T030405\r\n" (written "DTSTART" (make-plain-date-time 2026 1 2 3 4 5)))
  (check-equal? "DTSTART:20260102T030405Z\r\n" (written "DTSTART" (iso8601->instant "2026-01-02T03:04:05Z")))
  (check-equal? "DTSTART;TZID=Europe/Berlin:20260102T030405\r\n"
    (written "DTSTART" (plain-date-time->zoned-date-time (make-plain-date-time 2026 1 2 3 4 5) berlin)))
  (check-equal? "DTSTART:20260102T030405Z\r\n"
    (written "DTSTART" (instant->zoned-date-time (iso8601->instant "2026-01-02T03:04:05Z") utc)))
  (check-equal? "DTSTART:20260102T030405Z\r\n"
    (written "DTSTART" (instant->zoned-date-time (iso8601->instant "2026-01-02T03:04:05Z")
                         (posix-time-zone "CET-1CEST,M3.5.0,M10.5.0/3"))))
  (check-equal? "EXDATE;VALUE=DATE:20260102,20260103\r\n"
    (written "EXDATE" (list (make-plain-date 2026 1 2) (make-plain-date 2026 1 3))))
  (check-equal? "TRIGGER;VALUE=DATE-TIME:20260102T030405Z\r\n" (written "TRIGGER" (iso8601->instant "2026-01-02T03:04:05Z")))
  (check-equal? "X-N;VALUE=INTEGER:5\r\n" (written "X-N" 5))
  (check-equal? "ATTACH;VALUE=BINARY;ENCODING=BASE64:AAEC/w==\r\n" (written "ATTACH" #vu8(0 1 2 255)))
  (check-equal? "IMAGE;VALUE=URI:https://example.com/a.png\r\n" (written "IMAGE" "https://example.com/a.png"))
  (check-equal? "REFRESH-INTERVAL;VALUE=DURATION:P1W\r\n" (written "REFRESH-INTERVAL" (span [weeks 1])))
  (check-equal? "TZOFFSETTO:-045602\r\n" (written "TZOFFSETTO" -17762))
  (check-equal? "GEO:37.386013;-122.082932\r\n" (written "GEO" '(37.386013 -122.082932)))
  (check-equal? "REQUEST-STATUS:2.0;a\\;b\r\n" (written "REQUEST-STATUS" '("2.0" "a;b"))))

(test "durations"
  (check-equal? "DURATION:P15DT5H0M20S\r\n" (written "DURATION" (span [days 15] [hours 5] [seconds 20])))
  (check-equal? "DURATION:P7W\r\n" (written "DURATION" (span [weeks 7])))
  (check-equal? "DURATION:P8DT1M\r\n" (written "DURATION" (span [weeks 1] [days 1] [minutes 1])))
  (check-equal? "TRIGGER:-PT15M\r\n" (written "TRIGGER" (span [minutes -15])))
  (check-equal? "DURATION:PT0S\r\n" (written "DURATION" (span))))

(test "rules"
  (check-equal? "RRULE:FREQ=MONTHLY;UNTIL=20260101T000000Z;INTERVAL=2;BYDAY=-1MO,FR;WKST=SU\r\n"
    (written "RRULE" (ical-recur [frequency 'monthly] [interval 2] [by-day '((-1 . 1) (0 . 5))]
                       [until (iso8601->instant "2026-01-01T00:00:00Z")] [week-start 7]))))

(test "lines are folded at 75 octets, never inside a character"
  (let* ([text (let loop ([n 0] [out ""]) (if (= n 60) out (loop (+ n 1) (string-append out "é€𝄞a"))))]
         [bytes (ical->bytevector (make-ical-component "VEVENT" (list (make-ical-property "SUMMARY" text)) '()))])
    (let loop ([i 0] [start 0])
      (unless (= i (bytevector-length bytes))
        (cond
          [(= (bytevector-u8-ref bytes i) 10)
           (let ([n (- i 1 start)])
             (check (<= n 75))
             (let ([line (make-bytevector n)])
               (bytevector-copy! bytes start line 0 n)
               (check-equal? line (string->utf8 (utf8->string line)))))
           (check-equal? 13 (bytevector-u8-ref bytes (- i 1)))
           (loop (+ i 1) (+ i 1))]
          [else (loop (+ i 1) start)])))
    (check-equal? text
      (ical-value (car (ical-find-components (car (ical-read (string-append "BEGIN:VCALENDAR\r\n" (utf8->string bytes) "END:VCALENDAR\r\n"))) "VEVENT")) "SUMMARY"))))

(test "what cannot be written raises where the property is made"
  (check-raises assertion-violation? (make-ical-property "SUMMARY" (string #\a #\nul)))
  (check-raises assertion-violation? (make-ical-property "URL" "a\nb"))
  (check-raises assertion-violation? (make-ical-property "X-A" "a\r\nB:c"))
  (check-raises assertion-violation? (make-ical-property "DURATION" (span [months 1])))
  (check-raises assertion-violation? (make-ical-property "DTSTART" "tomorrow"))
  (check-raises assertion-violation? (make-ical-property "SEQUENCE" (expt 2 40)))
  (check-raises assertion-violation? (make-ical-property "A B" "x"))
  (check-raises assertion-violation? (make-ical-property "X" '(("P\n" "v")) "x"))
  (check-raises assertion-violation? (make-ical-property "X" '(("P" "a\rb")) "x"))
  (check-raises assertion-violation? (make-ical-property "CATEGORIES" '()))
  (check-raises assertion-violation? (ical-write 5 (open-bytevector-output-port))))

(test "a changed property keeps the others as they were written"
  (let* ([text (lines "BEGIN:VCALENDAR" "BEGIN:VEVENT" "X-ODD;X-P=\"q\";y=2:raw \\q, stays"
                 "SUMMARY:old" "dtstart;tzid=Europe/Berlin:20260101T100000" "END:VEVENT" "END:VCALENDAR")]
         [cal (car (ical-read text))]
         [e (car (ical-find-components cal "VEVENT"))]
         [changed (ical-replace-component cal e (ical-set-property e (make-ical-property "SUMMARY" "new")))])
    (check-equal? (lines "BEGIN:VCALENDAR" "BEGIN:VEVENT" "X-ODD;X-P=\"q\";y=2:raw \\q, stays"
                    "SUMMARY:new" "dtstart;tzid=Europe/Berlin:20260101T100000" "END:VEVENT" "END:VCALENDAR")
      (ical->string changed))))

(test "functional changes"
  (let* ([e (make-ical-component "vevent" (list (make-ical-property "summary" "a")) '())]
         [two (ical-add-property e (make-ical-property "COMMENT" "c"))]
         [alarm (make-ical-component "VALARM" '() '())])
    (check-equal? "VEVENT" (ical-component-name e))
    (check-equal? '("SUMMARY" "COMMENT") (map ical-property-name (ical-component-properties two)))
    (check-equal? '("SUMMARY") (map ical-property-name (ical-component-properties e)))
    (check-equal? '("COMMENT") (map ical-property-name (ical-component-properties (ical-remove-properties two "Summary"))))
    (check-equal? "b" (ical-value (ical-set-property two (make-ical-property "SUMMARY" "b")) "SUMMARY"))
    (check-equal? "x" (ical-value e "LOCATION" "x"))
    (check-equal? e (ical-remove-component (ical-add-component e alarm) alarm))
    (check-raises assertion-violation? (ical-remove-component e alarm))))

(test "every test file reads, writes and reads as the same data"
  (check (pair? (files)))
  (for-each
    (lambda (file)
      (let* ([bytes (read-file file)]
             [data (ical-read bytes)]
             [out (ical->bytevector data)])
        (check-equal? data (ical-read out))
        (check-equal? (list file (utf8->string out)) (list file (utf8->string (ical->bytevector (ical-read out)))))
        (check-equal? (list file '()) (list file (apply append (map ical-problems data))))
        ;; An unchanged file keeps every line.
        (check-equal? (list file (unfold (utf8->string bytes))) (list file (unfold (utf8->string out))))))
    (files)))

(test "accessors check their argument"
  (check-raises assertion-violation? (ical-component-name 5))
  (check-raises assertion-violation? (ical-property-value "x"))
  (check-raises assertion-violation? (ical-recur-count #f))
  (check-raises assertion-violation? (ical-occurrence-start '()))
  (check-raises assertion-violation? (ical-problem-line 1)))

(define (rebuilt line value)
  (let* ([old (cadr (ical-component-properties
                      (car (ical-find-components (event line) "VEVENT"))))]
         [new (make-ical-property (ical-property-name old) (ical-property-params old) value)]
         [text (ical->string (make-ical-component "X" (list new) '()))])
    (unfold (substring text (string-length "BEGIN:X\r\n") (- (string-length text) (string-length "END:X\r\n"))))))

(test "TZID and VALUE follow the value of a property rebuilt with its old parameters"
  (define zoned "DTSTART;TZID=Europe/Berlin;X-KEEP=1:20250101T090000")
  (define (nine zone) (plain-date-time->zoned-date-time (make-plain-date-time 2025 3 1 9 0) zone))
  (check-equal? "DTSTART;TZID=America/New_York;X-KEEP=1:20250301T090000\r\n" (rebuilt zoned (nine new-york)))
  (check-equal? "DTSTART;X-KEEP=1:20250301T090000Z\r\n" (rebuilt zoned (nine utc)))
  (check-equal? "DTSTART;X-KEEP=1:19700101T000000Z\r\n" (rebuilt zoned (make-instant 0 0)))
  (check-equal? "DTSTART;X-KEEP=1;VALUE=DATE:20250301\r\n" (rebuilt zoned (make-plain-date 2025 3 1)))
  (check-equal? "DTSTART;TZID=Europe/Berlin;X-KEEP=1:20250301T090000\r\n"
    (rebuilt zoned (make-plain-date-time 2025 3 1 9 0)))
  (check-equal? "DTSTART:20250301T090000\r\n"
    (rebuilt "DTSTART;VALUE=DATE:20250101" (make-plain-date-time 2025 3 1 9 0)))
  (check-equal? "DTSTART;VALUE=DATE-TIME:20250301T090000\r\n"
    (rebuilt "DTSTART;VALUE=DATE-TIME:20250101T000000" (make-plain-date-time 2025 3 1 9 0)))
  (check-equal? "EXDATE:20250301T090000Z\r\n"
    (rebuilt "EXDATE;TZID=Europe/Berlin:20250101T090000" (list (iso8601->instant "2025-03-01T09:00:00Z"))))
  (check-equal? "RDATE;VALUE=PERIOD:20250301T090000Z/PT1H\r\n"
    (rebuilt "RDATE;TZID=Europe/Berlin;VALUE=PERIOD:20250101T090000/PT1H"
      (list (make-ical-period (iso8601->instant "2025-03-01T09:00:00Z") (span [hours 1])))))
  (check-equal? "RDATE:20250301T090000Z\r\n"
    (rebuilt "RDATE;VALUE=PERIOD:20250101T090000Z/PT1H" (list (iso8601->instant "2025-03-01T09:00:00Z"))))
  (check-raises assertion-violation?
    (rebuilt "EXDATE;TZID=Europe/Berlin:20250101T090000"
      (list (make-plain-date-time 2025 3 1 9 0) (iso8601->instant "2025-03-01T09:00:00Z")))))

(define (who-raises thunk)
  (guard (c [(and (assertion-violation? c) (who-condition? c)) (condition-who c)])
    (thunk)
    'nothing))

(test "a component change checks what it adds"
  (let ([e (make-ical-component "VEVENT" '() (list (make-ical-component "VALARM" '() '())))])
    (check-equal? 'ical-add-property (who-raises (lambda () (ical-add-property e "x"))))
    (check-equal? 'ical-add-component (who-raises (lambda () (ical-add-component e 5))))
    (check-equal? 'ical-replace-component
      (who-raises (lambda () (ical-replace-component e (car (ical-component-components e)) #f))))))
