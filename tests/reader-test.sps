(import (chezscheme) (datetime) (ical) (test) (helpers))

(define (summary . items)
  (ical-value (car (ical-find-components (apply event items) "VEVENT")) "SUMMARY"))

(define (bytes . parts)
  (let-values ([(port extract) (open-bytevector-output-port)])
    (for-each (lambda (p) (put-bytevector port (if (string? p) (string->utf8 p) p))) parts)
    (extract)))

(define (first-event cal) (car (ical-find-components cal "VEVENT")))

(define (messages cal)
  (map (lambda (p) (list (ical-problem-line p) (ical-problem-name p) (ical-problem-message p)))
    (ical-problems cal)))

(test "bytevector, string and binary port give the same data"
  (let ([text (lines "BEGIN:VCALENDAR" "VERSION:2.0" "END:VCALENDAR")])
    (check-equal? (ical-read text) (ical-read (string->utf8 text)))
    (check-equal? (ical-read text) (ical-read (open-bytevector-input-port (string->utf8 text))))))

(test "a stream of several objects"
  (check-equal? 2
    (length (ical-read (lines "BEGIN:VCALENDAR" "END:VCALENDAR" "BEGIN:VCALENDAR" "END:VCALENDAR")))))

(test "unfolding with space and tab"
  (check-equal? "This is a long description" (summary "SUMMARY:This is a lo" " ng desc" "\tription")))

(test "a fold inside a UTF-8 character rejoins it"
  (let* ([e (string->utf8 "é€𝄞")]
         [cut (lambda (n)
                (let ([a (make-bytevector n)] [b (make-bytevector (- (bytevector-length e) n))])
                  (bytevector-copy! e 0 a 0 n)
                  (bytevector-copy! e n b 0 (- (bytevector-length e) n))
                  (bytes "BEGIN:VCALENDAR\r\nBEGIN:VEVENT\r\nSUMMARY:" a "\r\n " b
                         "\r\nEND:VEVENT\r\nEND:VCALENDAR\r\n")))])
    (do ([n 1 (+ n 1)]) ((= n (bytevector-length e)))
      (let ([cal (car (ical-read (cut n)))])
        (check-equal? "é€𝄞" (ical-value (first-event cal) "SUMMARY"))
        (check-equal? '() (ical-problems cal))))))

(test "bare LF, a byte order mark and blank lines"
  (let ([cal (car (ical-read (bytes #vu8(#xEF #xBB #xBF) "BEGIN:VCALENDAR\nVERSION:2.0\n\nBEGIN:VEVENT\nSUMMARY:a\n b\nEND:VEVENT\nEND:VCALENDAR\n\n")))])
    (check-equal? "ab" (ical-value (first-event cal) "SUMMARY"))
    (check-equal? '() (ical-problems cal))))

(test "names are case-insensitive"
  (let ([cal (car (ical-read (lines "begin:vcalendar" "Begin:vEvent" "sUmMaRy;language=en:x" "end:VEVENT" "end:vcalendar")))])
    (check-equal? "x" (ical-value (first-event cal) "SUMMARY"))
    (check-equal? "en" (ical-property-param (ical-find-property (first-event cal) "summary") "LANGUAGE"))))

(test "quoted parameters, lists of them and RFC 6868"
  (let ([p (ical-find-property
             (first-event
               (event "ATTENDEE;DELEGATED-TO=\"mailto:a@example.com\",\"mailto:b@example.com\";CN=George ^'Babe^' Ruth ^^ ^n ^x:mailto:c@example.com"))
             "ATTENDEE")])
    (check-equal? '(("DELEGATED-TO" "mailto:a@example.com" "mailto:b@example.com")
                    ("CN" "George \"Babe\" Ruth ^ \n ^x"))
      (ical-property-params p))
    (check-equal? "mailto:c@example.com" (ical-property-value p))))

(test "a quoted parameter holding separators"
  (check-equal? "a;b:c,d"
    (ical-property-param (ical-find-property (first-event (event "SUMMARY;X-A=\"a;b:c,d\":s")) "SUMMARY") "X-A")))

(test "a parameter without a value is kept"
  (check-equal? '(("BASE64"))
    (ical-property-params (ical-find-property (first-event (event "X-A;BASE64:s")) "X-A"))))

(test "TEXT escapes; an unknown one stays"
  (check-equal? "a\\b;c,d\ne\nf\\:g" (summary "SUMMARY:a\\\\b\\;c\\,d\\ne\\Nf\\:g"))
  (check-equal? "ends with \\" (summary "SUMMARY:ends with \\")))

(test "unescaped separators in a single TEXT are the characters"
  (check-equal? "Lunch, then talk; maybe" (summary "SUMMARY:Lunch, then talk; maybe")))

(test "a list of texts"
  (check-equal? '("A,B" "C" "")
    (ical-value (first-event (event "CATEGORIES:A\\,B,C,")) "CATEGORIES")))

(test "an unreadable line leaves the others"
  (let ([cal (event "SUMMARY:a" "this is not a content line" "LOCATION:b")])
    (check-equal? "a" (ical-value (first-event cal) "SUMMARY"))
    (check-equal? "b" (ical-value (first-event cal) "LOCATION"))
    (check-equal? '((5 "" "not a content line")) (messages cal))))

(test "an unreadable value is kept as text and told of"
  (let* ([cal (event "DTSTART:tomorrow" "SEQUENCE:two" "SUMMARY:kept")]
         [e (first-event cal)])
    (check-equal? "tomorrow" (ical-value e "DTSTART"))
    (check-equal? "two" (ical-value e "SEQUENCE"))
    (check-equal? "kept" (ical-value e "SUMMARY"))
    (check-equal? '(4 5) (map car (messages cal)))
    (check-equal? '("DTSTART" "SEQUENCE") (map cadr (messages cal)))))

(test "bytes that are not UTF-8 are kept"
  (let* ([input (bytes "BEGIN:VCALENDAR\r\nSUMMARY:caf" #vu8(#xE9) "\r\nEND:VCALENDAR\r\n")]
         [cal (car (ical-read input))])
    (check-equal? "caf\xFFFD;" (ical-value cal "SUMMARY"))
    (check-equal? '((2 "SUMMARY" "a line that is not UTF-8")) (messages cal))
    (check-equal? input (ical->bytevector cal))))

(test "unknown components, properties, parameters and value types are kept"
  (let* ([text (lines "BEGIN:VCALENDAR" "X-WR-CALNAME:Home, \\n" "BEGIN:X-THING" "FOO;X-BAR=1;VALUE=X-TYPE:a\\,b;c"
                 "BEGIN:VEVENT" "END:VEVENT"
                 "END:X-THING" "END:VCALENDAR")]
         [cal (car (ical-read text))])
    (check-equal? "Home, \\n" (ical-value cal "X-WR-CALNAME"))
    (check-equal? "a\\,b;c" (ical-value (car (ical-find-components cal "X-THING")) "FOO"))
    (check-equal? text (ical->string cal))))

(test "END missing, stray END and content outside"
  (let ([cal (car (ical-read (lines "junk" "BEGIN:VCALENDAR" "BEGIN:VEVENT" "SUMMARY:x" "END:VTODO" "END:VCALENDAR" "after")))])
    (check-equal? "x" (ical-value (first-event cal) "SUMMARY"))
    (check-equal? 4 (length (ical-problems cal))))
  (let ([cal (car (ical-read "BEGIN:VCALENDAR\r\nBEGIN:VEVENT\r\nSUMMARY:cut"))])
    (check-equal? "cut" (ical-value (first-event cal) "SUMMARY"))
    (check-equal? 2 (length (ical-problems cal)))))

(test "no iCalendar raises with the line"
  (for-each
    (lambda (input line)
      (check-equal? line
        (guard (c [(ical-not-calendar-error? c) (ical-not-calendar-error-line c)])
          (ical-read input)
          'read)))
    (list "" "\r\n\r\nBEGIN:VCARD\r\nEND:VCARD\r\n" "<html>")
    '(1 3 1))
  (check-raises ical-error? (ical-read "x")))

(test "arguments are checked"
  (check-raises assertion-violation? (ical-read 5)))
