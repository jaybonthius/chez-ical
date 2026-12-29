(import (chezscheme) (datetime) (ical) (test) (helpers))

(define (repeat n s)
  (call-with-string-output-port
    (lambda (port) (do ([k 0 (fx+ k 1)]) ((fx= k n)) (put-string port s)))))

(define (numbered n f)
  (call-with-string-output-port
    (lambda (port) (do ([k 0 (fx+ k 1)]) ((fx= k n)) (put-string port (f k))))))

(define (comma-range n)
  (let ([s (numbered n (lambda (i) (format "~a," i)))])
    (substring s 0 (- (string-length s) 1))))

(define (wrap . items)
  (string-append "BEGIN:VCALENDAR\r\n" (apply string-append items) "END:VCALENDAR\r\n"))

;; CPU time outside the collector, whose share grows with the heap and would
;; hide whether the work is linear; the fastest of three runs.
(define (best-seconds thunk)
  (define (seconds time) (+ (time-second time) (/ (time-nanosecond time) 1e9)))
  (let loop ([k 0] [best #f])
    (if (fx= k 3)
        best
        (begin
          (collect (collect-maximum-generation))
          (let ([before (statistics)])
            (thunk)
            (let* ([used (sstats-difference (statistics) before)]
                   [t (- (seconds (sstats-cpu used)) (seconds (sstats-gc-cpu used)))])
              (loop (fx+ k 1) (if best (min best t) t))))))))

(define (from y) (make-plain-date y 1 1))

(define (exercise text)
  (let ([data (ical-read text)])
    (for-each ical-problems data)
    (ical->bytevector data)
    (ical-occurrences data (from 2026) (from 2027) utc)))

;; Input eight times as large takes less than three times eight times as
;; long: linear work passes with room for noise, while quadratic work takes
;; about 64 times as long.
(define (check-linear name make-input n)
  (let* ([small (make-input n)]
         [large (make-input (* 8 n))]
         [small-seconds (best-seconds (lambda () (exercise small)))]
         [large-seconds (best-seconds (lambda () (exercise large)))]
         [ratio (/ large-seconds (max small-seconds 1e-3))])
    (unless (< ratio 24)
      (printf "~a: ~,4f s, then ~,4f s\n" name small-seconds large-seconds))
    (check (< ratio 24))))

(test "reading, writing and expanding are linear in the input"
  (check-linear "nested components"
    (lambda (n) (wrap (repeat n "BEGIN:X-A\r\n") (repeat n "END:X-A\r\n"))) 20000)
  (check-linear "ends that match nothing"
    (lambda (n) (wrap (repeat n "BEGIN:X-A\r\n") (repeat n "END:X-B\r\n"))) 5000)
  (check-linear "open components"
    (lambda (n) (wrap (repeat n "BEGIN:X-A\r\n"))) 5000)
  (check-linear "a line folded at every octet"
    (lambda (n) (wrap "SUMMARY:" (repeat n "a\r\n "))) 100000)
  (check-linear "one long line"
    (lambda (n) (wrap "SUMMARY:" (repeat n "a\\,") "\r\n")) 100000)
  (check-linear "parameters"
    (lambda (n) (wrap "X-A" (numbered n (lambda (i) (format ";P~a=v" i))) ":x\r\n")) 10000)
  (check-linear "parameter values and carets"
    (lambda (n) (wrap "X-A;P=" (repeat n "\"^n^^\",") "x:y\r\n")) 10000)
  (check-linear "list values"
    (lambda (n) (wrap "CATEGORIES:" (repeat n "a,") "\r\nX-B:" (repeat n "\\") "\r\n")) 20000)
  (check-linear "lines outside VCALENDAR"
    (lambda (n) (string-append (repeat n "junk\r\n") (wrap "") (repeat n "junk\r\n"))) 10000)
  (check-linear "unreadable lines"
    (lambda (n) (wrap (repeat n "junk\r\n"))) 10000)
  (check-linear "events"
    (lambda (n) (wrap (numbered n (lambda (i) (format "BEGIN:VEVENT\r\nUID:~a\r\nDTSTART;TZID=Europe/Berlin:20260101T100000\r\nEND:VEVENT\r\n" i))))) 1000)
  (check-linear "overrides of one series"
    (lambda (n) (wrap "BEGIN:VEVENT\r\nUID:s\r\nDTSTART:20260101T100000Z\r\nRRULE:FREQ=DAILY\r\nEND:VEVENT\r\n"
                  (numbered n (lambda (i) (format "BEGIN:VEVENT\r\nUID:s\r\nRECURRENCE-ID:2026~2,'0d01T100000Z\r\nDTSTART:20260101T100000Z\r\nEND:VEVENT\r\n" (+ 1 (mod i 12)))))))
    500)
  (check-linear "masters of one UID"
    (lambda (n) (wrap (numbered n (lambda (i) "BEGIN:VEVENT\r\nUID:s\r\nDTSTART:20260101T100000Z\r\nEND:VEVENT\r\n")))) 1000)
  (check-linear "excluded and added dates"
    (lambda (n) (wrap "BEGIN:VEVENT\r\nDTSTART:20260101T100000Z\r\nRRULE:FREQ=DAILY;COUNT=2\r\nEXDATE:"
                  (repeat n "20260102T100000Z,") "20260102T100000Z\r\nRDATE:" (repeat n "20260103T100000Z,")
                  "20260103T100000Z\r\nEND:VEVENT\r\n"))
    3000)
  (check-linear "distinct parts in a rule"
    (lambda (n) (wrap "BEGIN:VEVENT\r\nDTSTART:20260101T100000Z\r\nRRULE:FREQ=DAILY;COUNT=2"
                  (numbered n (lambda (i) (format ";X-~a=1" i))) "\r\nEND:VEVENT\r\n"))
    4000)
  (check-linear "a long list in a rule"
    (lambda (n) (wrap "BEGIN:VEVENT\r\nDTSTART:20260101T100000Z\r\nRRULE:FREQ=MONTHLY;BYMONTHDAY=" (repeat n "1,")
                  "2\r\nEND:VEVENT\r\n"))
    3000))

(define (expansion-ends rule start span-start span-end)
  (length (ical-occurrences (event start (string-append "RRULE:" rule)) span-start span-end utc)))

;; Bytes rather than time, which a loaded machine stretches.
(define (megabytes thunk)
  (let ([before (statistics)])
    (thunk)
    (quotient (sstats-bytes (sstats-difference (statistics) before)) 1000000)))

(define (check-allocates limit name thunk)
  (let ([used (megabytes thunk)])
    (check-equal? (list name 'within limit) (list name 'within (max used limit)))))

(define (first-of cal from to n)
  (let ([next (ical-occurrence-generator cal from to utc)])
    (do ([i 0 (+ i 1)]) ((= i n)) (next))))

(define (second-of-2026) (make-plain-date-time 2026 1 1 0 0 1))

(test "repeated BY values cost no more than one of each"
  (for-each
    (lambda (rule)
      (check-allocates 20 (substring rule 0 30)
        (lambda () (expansion-ends rule "DTSTART:20260101T000000Z" (from 2026) (make-plain-date 2026 1 2)))))
    (list (string-append "FREQ=DAILY;COUNT=2;BYHOUR=" (repeat 300 "1,") "1;BYMINUTE=" (repeat 300 "1,")
            "1;BYSECOND=" (repeat 300 "1,") "1")
          (string-append "FREQ=HOURLY;COUNT=2;BYMINUTE=" (repeat 1000 "1,") "1;BYSECOND=" (repeat 1000 "1,") "1")
          (string-append "FREQ=YEARLY;COUNT=2;BYMONTH=" (repeat 2000 "1,") "1;BYMONTHDAY=" (repeat 2000 "1,") "1")
          (string-append "FREQ=YEARLY;COUNT=2;BYWEEKNO=" (repeat 2000 "1,") "1;BYDAY=" (repeat 2000 "MO,") "MO")
          (string-append "FREQ=MONTHLY;COUNT=2;BYDAY=" (repeat 2000 "MO,") "MO;BYSETPOS=" (repeat 2000 "1,") "1"))))

(define (many n . content)
  (car (ical-read (wrap (numbered n (lambda (i)
                                      (apply string-append "BEGIN:VEVENT\r\n"
                                        (append (map (lambda (l) (string-append l "\r\n")) content)
                                          (list "END:VEVENT\r\n")))))))))

(test "many series cost little each, whatever their times of day"
  (for-each
    (lambda (rule)
      (let ([cal (many 200 "DTSTART:20260101T000000Z" (string-append "RRULE:" rule))])
        (check-allocates 60 rule (lambda () (ical-occurrences cal (from 2026) (second-of-2026) utc)))))
    (list "FREQ=SECONDLY"
          "FREQ=SECONDLY;COUNT=1000000"
          "FREQ=MINUTELY;BYSECOND=0,1,2,3,4,5,6,7,8,9"
          (string-append "FREQ=DAILY;BYHOUR=" (comma-range 24) ";BYMINUTE=" (comma-range 60)
            ";BYSECOND=" (comma-range 60)))))

(test "an observance rule with times of day is not followed"
  (let ([cal (car (ical-read
                    (wrap "BEGIN:VTIMEZONE\r\nTZID:Busy\r\nBEGIN:STANDARD\r\nDTSTART:19700101T000000\r\n"
                      "TZOFFSETFROM:+0100\r\nTZOFFSETTO:+0100\r\nRRULE:FREQ=YEARLY;BYDAY=MO,TU,WE,TH,FR;BYHOUR="
                      (comma-range 24) ";BYMINUTE=" (comma-range 60)
                      "\r\nEND:STANDARD\r\nEND:VTIMEZONE\r\n"
                      "BEGIN:VEVENT\r\nDTSTART;TZID=Busy:20260105T100000\r\nEND:VEVENT\r\n")))])
    (check-allocates 20 "vtimezone" (lambda () (ical-occurrences cal (from 2026) (from 2027) utc)))))

(test "a series with a THISANDFUTURE override does not walk to the end of the query"
  (for-each
    (lambda (frequency count)
      (let ([cal (car (ical-read
                        (wrap "BEGIN:VEVENT\r\nUID:s\r\nDTSTART:20260101T000000Z\r\nRRULE:FREQ=" frequency
                          "\r\nEND:VEVENT\r\nBEGIN:VEVENT\r\nUID:s\r\n"
                          "RECURRENCE-ID;RANGE=THISANDFUTURE:20260101T030000Z\r\nDTSTART:20260101T030000Z\r\n"
                          "END:VEVENT\r\n")))])
        (check-allocates 100 frequency
          (lambda () (first-of cal (from 2026) (make-plain-date 2027 1 1) count)))))
    '("SECONDLY" "MINUTELY")
    '(10900 200)))

(test "rules made to be expensive end within their span"
  (for-each
    (lambda (rule expected)
      (check-equal? (list rule expected)
        (list rule (expansion-ends rule "DTSTART:19700101T000000Z" (from 2026) (make-plain-date 2026 1 2)))))
    '("FREQ=SECONDLY;BYMONTH=2;BYMONTHDAY=30"
      "FREQ=SECONDLY;BYSETPOS=2"
      "FREQ=SECONDLY;INTERVAL=1000000000"
      "FREQ=MINUTELY;BYSECOND=1;BYSETPOS=-2;COUNT=1000000000"
      "FREQ=YEARLY;INTERVAL=1000000000"
      "FREQ=DAILY;COUNT=1000000000"
      "FREQ=MONTHLY;BYDAY=53MO"
      "FREQ=YEARLY;BYWEEKNO=53;BYYEARDAY=100")
    '(0 0 0 0 0 1 0 0))
  (check-equal? 1 (expansion-ends "FREQ=SECONDLY;BYHOUR=1;BYMINUTE=2;BYSECOND=3;BYDAY=TH" "DTSTART:19700101T000000Z"
                    (from 2026) (make-plain-date 2026 1 2))))

(test "the first instances of a huge set come at once"
  (let ([next (ical-occurrence-generator
                (event "DTSTART:19700101T000000Z" "RRULE:FREQ=YEARLY;BYDAY=MO,TU,WE,TH,FR,SA,SU;BYHOUR=0,1,2,3,4,5,6,7,8,9,10,11,12,13,14,15,16,17,18,19,20,21,22,23;BYMINUTE=0,1,2,3,4,5,6,7,8,9;BYSECOND=0,1,2,3,4,5,6,7,8,9")
                (from 2026) (from 9999) utc)])
    (check (ical-occurrence? (next)))
    (check (ical-occurrence? (next)))))

(test "extreme years and lengths"
  (check-equal? '("0000-01-01" "0001-01-01")
    (starts (event "DTSTART;VALUE=DATE:00000101" "RRULE:FREQ=YEARLY;COUNT=2")
      (make-plain-date 0 1 1) (from 5) utc))
  (check-equal? '("9999-12-31")
    (starts (event "DTSTART;VALUE=DATE:99991231" "RRULE:FREQ=DAILY") (from 9999) (make-plain-date 10000 1 1) utc))
  (check (pair? (ical-occurrences (event "DTSTART:99991231T235959Z" "DURATION:P3650000D") (from 9999) (make-plain-date 10001 1 1) utc)))
  (check (pair? (ical-occurrences (event "DTSTART;TZID=Europe/Berlin:00000101T000000" "DTEND:99991231T235959Z")
                  (from 2026) (from 2027) utc)))
  (check (list? (ical-occurrences (event "DTSTART;TZID=Europe/Berlin:00000101T000000" "RRULE:FREQ=WEEKLY;COUNT=3")
                  (make-plain-date -1 1 1) (from 3) utc))))

;; Random damage and random rules. Only the documented conditions may come
;; out, and what was read reads back the same.
(define seed-text
  (let ([port (open-file-input-port "tests/files/apple.ics")])
    (let ([bv (get-bytevector-all port)]) (close-port port) bv)))

(define (mutate bv)
  (let ([out (bytevector-copy bv)]
        [changes (+ 1 (random 30))]
        [pieces '#(10 13 32 34 44 58 59 61 92 94 47 90 80 84 45 43 48 57 0 195 169)])
    (do ([i 0 (+ i 1)]) ((= i changes) out)
      (bytevector-u8-set! out (random (bytevector-length out)) (vector-ref pieces (random (vector-length pieces)))))))

(test "damaged files raise only the documented condition and read back the same"
  (random-seed 1)
  (do ([i 0 (+ i 1)]) ((= i 3000))
    (let ([input (mutate seed-text)])
      (guard (c [(ical-error? c) #f]
                [#t (check-equal? (list 'damaged i "no condition") (list 'damaged i (call-with-string-output-port (lambda (p) (display-condition c p)))))])
        (let* ([data (ical-read input)]
               [out (ical->bytevector data)])
          (unless (equal? data (ical-read out))
            (check-equal? (list 'round-trip i) (utf8->string out)))
          (ical-occurrences data (from 2026) (from 2027) utc))))))

(define (random-element v) (vector-ref v (random (vector-length v))))

(define (random-rule)
  (define (part name values)
    (if (= 0 (random 4)) (format ";~a=~a~a" name (random-element values) (if (= 0 (random 3)) (format ",~a" (random-element values)) "")) ""))
  (string-append "FREQ=" (random-element '#("SECONDLY" "MINUTELY" "HOURLY" "DAILY" "WEEKLY" "MONTHLY" "YEARLY"))
    (part "INTERVAL" '#(1 2 7 100))
    (if (= 0 (random 3)) (format ";COUNT=~a" (+ 1 (random 50))) "")
    (part "BYSECOND" '#(0 30 60)) (part "BYMINUTE" '#(0 59)) (part "BYHOUR" '#(0 2 23))
    (part "BYDAY" '#("MO" "SU" "1MO" "-1FR" "53TH")) (part "BYMONTHDAY" '#(1 29 31 -1 -31))
    (part "BYYEARDAY" '#(1 60 366 -366)) (part "BYWEEKNO" '#(1 52 53 -1 -53))
    (part "BYMONTH" '#(1 2 12)) (part "BYSETPOS" '#(1 -1 3 366)) (part "WKST" '#("SU" "TH"))))

(test "random rules expand in order within their span"
  (random-seed 2)
  (do ([i 0 (+ i 1)]) ((= i 3000))
    (let ([rule (random-rule)]
          [start (random-element '#("DTSTART;VALUE=DATE:20240229" "DTSTART;TZID=Europe/Berlin:20260329T023000"
                                    "DTSTART:20251231T235959Z" "DTSTART:20260101T000000"
                                    "DTSTART;TZID=America/New_York:20261101T013000"))])
      (guard (c [#t (check-equal? (list rule start "no condition")
                      (list rule start (call-with-string-output-port (lambda (p) (display-condition c p)))))])
        (let ([next (ical-occurrence-generator (event start (string-append "RRULE:" rule)) (from 2026) (from 2030) utc)])
          (let loop ([n 0] [last #f])
            (let ([o (and (< n 50) (next))])
              (when o
                (let* ([s (ical-occurrence-start o)]
                       [key (cond [(zoned-date-time? s) (instant-seconds (zoned-date-time-instant s))]
                                  [(plain-date-time? s) (plain-date-time->iso8601 s)]
                                  [else (plain-date->iso8601 s)])])
                  (unless (or (not last) (if (number? key) (< last key) (string<? last key)))
                    (check-equal? (list rule start 'in-order) (list rule start last key)))
                  (loop (+ n 1) key))))))))))
