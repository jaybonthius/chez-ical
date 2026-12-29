(import (chezscheme) (datetime) (ical) (test) (helpers))

(define (value line)
  (let* ([cal (event line)]
         [e (car (ical-find-components cal "VEVENT"))])
    (ical-property-value (cadr (ical-component-properties e)))))

(define (unreadable line)
  (let ([cal (event line)])
    (map ical-problem-message (ical-problems cal))))

(test "date, date-time, UTC, floating and zoned"
  (check-equal? (make-plain-date 1997 7 14) (value "DTSTART;VALUE=DATE:19970714"))
  (check-equal? (make-plain-date 1997 7 14) (value "DTSTART:19970714"))
  (check-equal? (make-plain-date-time 1997 7 14 13 30 0) (value "DTSTART;VALUE=DATE:19970714T133000"))
  (check-equal? (make-plain-date-time 1997 7 14 13 30 0) (value "DTSTART:19970714T133000"))
  (check-equal? (make-plain-date-time 1997 7 14 13 30 0) (value "DTSTART;TZID=America/New_York:19970714T133000"))
  (check-equal? (iso8601->instant "1997-07-14T17:30:00Z") (value "DTSTART:19970714T173000Z"))
  (check-equal? (iso8601->instant "1997-07-14T17:30:00Z") (value "DTSTART;TZID=America/New_York:19970714T173000Z"))
  (check-equal? (iso8601->instant "1997-06-30T23:59:59Z") (value "DTSTART:19970630T235960Z")))

(test "invalid dates and times are unreadable"
  (for-each
    (lambda (text) (check-equal? "19970230T000000" (begin (check (pair? (unreadable text))) "19970230T000000")))
    '("DTSTART:19970230T000000" "DTSTART:19971301" "DTSTART:19970101T240000" "DTSTART:1997-01-01")))

(test "durations"
  (check-equal? (span [days 15] [hours 5] [seconds 20]) (value "DURATION:P15DT5H0M20S"))
  (check-equal? (span [weeks 7]) (value "DURATION:P7W"))
  (check-equal? (span [minutes -15]) (value "TRIGGER:-PT15M"))
  (check-equal? (span [hours 1]) (value "DURATION:+PT1H"))
  (for-each (lambda (text) (check-equal? (list text #t) (list text (pair? (unreadable text)))))
    '("DURATION:P" "DURATION:PT" "DURATION:P1Y" "DURATION:PT1D" "DURATION:1H"
      "DURATION:P99999999999999999999D" "DURATION:PT999999999999H")))

(test "periods"
  (check-equal? (list (make-ical-period (iso8601->instant "1997-03-08T16:00:00Z") (span [hours 8] [minutes 30]))
                      (make-ical-period (iso8601->instant "1997-03-08T23:00:00Z") (iso8601->instant "1997-03-09T00:00:00Z")))
    (value "FREEBUSY;FBTYPE=FREE:19970308T160000Z/PT8H30M,19970308T230000Z/19970309T000000Z")))

(test "other types"
  (check-equal? -18000 (value "TZOFFSETFROM:-0500"))
  (check-equal? 49500 (value "TZOFFSETTO:+1345"))
  (check-equal? -17762 (value "TZOFFSETTO:-045602"))
  (check-equal? 39 (value "PERCENT-COMPLETE:39"))
  (check-equal? -1234567890 (value "X-N;VALUE=INTEGER:-1234567890"))
  (check-equal? 1.333 (value "X-F;VALUE=FLOAT:1.333"))
  (check-equal? '(37.386013 -122.082932) (value "GEO:37.386013;-122.082932"))
  (check-equal? #t (value "X-B;VALUE=BOOLEAN:true"))
  (check-equal? #f (value "X-B;VALUE=BOOLEAN:FALSE"))
  (check-equal? "http://example.com/a,b;c" (value "URL:http://example.com/a,b;c"))
  (check-equal? (make-ical-time (make-plain-time 23 0 0) #t) (value "X-T;VALUE=TIME:230000Z"))
  (check-equal? (string->utf8 "The quick brown fox jumps over the lazy dog.")
    (value "ATTACH;FMTTYPE=text/plain;ENCODING=BASE64;VALUE=BINARY:VGhlIHF1aWNrIGJyb3duIGZveCBqdW1wcyBvdmVyIHRoZSBsYXp5IGRvZy4="))
  (check-equal? '("2.8" " Success, done." "RRULE:FREQ=WEEKLY;INTERVAL=2")
    (value "REQUEST-STATUS:2.8; Success\\, done.;RRULE:FREQ=WEEKLY\\;INTERVAL=2")))

(test "recurrence rules"
  (check-equal? (ical-recur [frequency 'monthly] [by-day '((-1 . 1) (0 . 5))] [count 3] [interval 2]
                  [week-start 7] [by-month-day '(-1)] [by-set-position '(1)])
    (value "RRULE:FREQ=MONTHLY;BYDAY=-1MO,FR;COUNT=3;INTERVAL=2;WKST=SU;BYMONTHDAY=-1;BYSETPOS=+1"))
  (check-equal? (ical-recur [frequency 'daily]) (value "rrule:freq=daily;"))
  (check-equal? '(("RSCALE" . "CHINESE") ("SKIP" . "OMIT"))
    (ical-recur-other (value "RRULE:FREQ=YEARLY;RSCALE=CHINESE;SKIP=OMIT"))))

(test "rules that break a MUST NOT are unreadable"
  (for-each
    (lambda (text) (check (pair? (unreadable (string-append "RRULE:" text)))))
    '("INTERVAL=2" "FREQ=NEVER" "FREQ=DAILY;COUNT=1;UNTIL=19970101" "FREQ=MONTHLY;BYWEEKNO=2"
      "FREQ=DAILY;BYYEARDAY=1" "FREQ=WEEKLY;BYMONTHDAY=1" "FREQ=WEEKLY;BYDAY=1MO"
      "FREQ=YEARLY;BYWEEKNO=1;BYDAY=1MO" "FREQ=DAILY;FREQ=DAILY" "FREQ=DAILY;INTERVAL=0"
      "FREQ=DAILY;COUNT=0" "FREQ=DAILY;BYHOUR=24" "FREQ=MONTHLY;BYMONTHDAY=0" "FREQ=YEARLY;BYMONTH=13"
      "FREQ=YEARLY;BYDAY=54MO" "FREQ=YEARLY;BYDAY=XX" "FREQ" "FREQ=DAILY;UNTIL=soon")))

(test "a rule made in parts is checked"
  (check-raises assertion-violation? (make-ical-recur '((frequency . weekly) (count . 0))))
  (check-raises assertion-violation? (make-ical-recur '((frequency . often))))
  (check-raises assertion-violation? (make-ical-recur '((frequency . daily) (by-hour . (25)))))
  (check-raises assertion-violation? (make-ical-recur '((frequency . daily) (colour . 1)))))

(define (rule-refusal parts)
  (guard (c [(and (assertion-violation? c) (who-condition? c)) (condition-who c)])
    (make-ical-recur parts)
    'accepted))

(test "a bad part is refused by make-ical-recur"
  (for-each
    (lambda (part)
      (check-equal? (list part 'make-ical-recur)
        (list part (rule-refusal (list '(frequency . monthly) part)))))
    '((by-day . ((0 . 8))) (by-day . ((0 . 0))) (by-day . ((54 . 1))) (by-day . (1)) (by-day . 1)
      (week-start . 9) (week-start . "MO") (by-month . ("a")) (by-month . (13)) (by-month-day . (0))
      (by-year-day . (-367)) (by-week-number . (1.5)) (by-set-position . (0)) (by-second . (61))
      (by-minute . (-1)) (count . -1) (count . "1") (interval . 0) (until . "tomorrow")
      (other . (("A" . 1))) (other . ("A")))))

(test "other parts cannot add lines or parts"
  (for-each
    (lambda (other)
      (check-equal? (list other 'make-ical-recur)
        (list other (rule-refusal (list '(frequency . daily) (list 'other other))))))
    '(("X-A" . "1\r\nATTENDEE:mailto:evil@example.com") ("X-A" . "1;COUNT=1") ("X-A\r\n" . "1")
      ("X-A=1;X-B" . "1") ("X-A" . "\x0;")))
  (check-equal? '(("X-A" . "1,2"))
    (ical-recur-other (make-ical-recur '((frequency . daily) (other ("X-A" . "1,2")))))))

(test "spaces around a rule part's name are not part of it"
  (check-equal? (ical-recur [frequency 'weekly] [count 3] [by-day '((0 . 2))])
    (value "RRULE:FREQ=WEEKLY; COUNT=3;\tBYDAY =TU; "))
  (check-equal? '() (ical-problems (event "RRULE:FREQ=WEEKLY; COUNT=3"))))
