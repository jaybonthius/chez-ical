(import (chezscheme) (datetime) (ical) (test) (helpers))

(define (observance name start from to . more)
  (append (list (string-append "BEGIN:" name) (string-append "DTSTART:" start)
            (string-append "TZOFFSETFROM:" from) (string-append "TZOFFSETTO:" to))
    more
    (list (string-append "END:" name))))

(define (vtimezone tzid . observances)
  (append (list "BEGIN:VTIMEZONE" (string-append "TZID:" tzid))
    (apply append observances)
    (list "END:VTIMEZONE")))

;; Berlin's rules since 1996 under a name the database does not have.
(define (central tzid)
  (vtimezone tzid
    (observance "DAYLIGHT" "19810329T020000" "+0100" "+0200" "RRULE:FREQ=YEARLY;BYMONTH=3;BYDAY=-1SU")
    (observance "STANDARD" "19961027T030000" "+0200" "+0100" "RRULE:FREQ=YEARLY;BYMONTH=10;BYDAY=-1SU")))

(define (zoned-event zone-lines tzid start . more)
  (apply calendar
    (append zone-lines
      (list "BEGIN:VEVENT" (string-append "DTSTART;TZID=\"" tzid "\":" start))
      more
      (list "END:VEVENT"))))

(define (first-start cal)
  (car (starts cal (make-plain-date 1900 1 1) (make-plain-date 2100 1 1) utc)))

(define (start-in tzid zone-lines start)
  (first-start (zoned-event zone-lines tzid start)))

(test "a database name uses the database, also when the file defines it"
  (let ([odd (vtimezone "Europe/Berlin" (observance "STANDARD" "19700101T000000" "+0500" "+0500"))])
    (check-equal? "2026-01-05T10:00+0100" (start-in "Europe/Berlin" odd "20260105T100000"))))

(test "a name the database does not have uses the file's definition"
  (check-equal? "2026-07-05T10:00+0200"
    (start-in "W. Europe Standard Time" (central "W. Europe Standard Time") "20260705T100000"))
  (check-equal? "2026-01-05T10:00+0100" (start-in "GMT+0100" (central "GMT+0100") "20260105T100000")))

(test "names of files that are no place use the file's definition"
  (check-equal? "2026-01-05T10:00+0100" (start-in "localtime" (central "localtime") "20260105T100000"))
  (check-equal? "2026-01-05T10:00+0100" (start-in "+0100" (central "+0100") "20260105T100000")))

(test "a prefixed database name without a definition"
  (check-equal? "2026-01-05T10:00-0500"
    (start-in "/mozilla.org/20070129_1/America/New_York" '() "20260105T100000"))
  (check-equal? "2026-01-05T10:00-0300"
    (start-in "/x/America/Argentina/Buenos_Aires" '() "20260105T100000")))

(test "a TZID with neither is floating and still named"
  (let* ([cal (zoned-event '() "Nowhere Time" "20260105T100000")]
         [o (car (ical-occurrences cal (make-plain-date 2026 1 1) (make-plain-date 2026 2 1) utc))])
    (check-equal? (make-plain-date-time 2026 1 5 10 0) (ical-occurrence-start o))
    (check-equal? "Nowhere Time" (ical-occurrence-tzid o))))

(test "gap and fold in a file's zone"
  (let ([z (central "Custom")])
    (check-equal? "2026-03-29T03:30+0200" (start-in "Custom" z "20260329T023000"))
    (check-equal? "2026-10-25T02:30+0200" (start-in "Custom" z "20261025T023000"))
    (check-equal? "2026-10-25T03:00+0100" (start-in "Custom" z "20261025T030000"))
    (check-equal? "2026-03-29T01:59+0100" (start-in "Custom" z "20260329T015900"))))

(test "before the first onset the offset is its TZOFFSETFROM"
  (check-equal? "1970-01-05T10:00-0800"
    (start-in "Late" (vtimezone "Late" (observance "DAYLIGHT" "19800406T020000" "-0800" "-0700"))
      "19700105T100000")))

(test "onsets by RDATE, COUNT and UNTIL"
  (let ([z (vtimezone "Odd"
             (observance "STANDARD" "19700101T000000" "+0000" "+0000")
             (observance "DAYLIGHT" "19800301T020000" "+0000" "+0100" "RDATE:19820301T020000,19900301T020000")
             (observance "STANDARD" "19801001T030000" "+0100" "+0000" "RRULE:FREQ=YEARLY;COUNT=2")
             (observance "DAYLIGHT" "19850301T020000" "+0000" "+0200" "RRULE:FREQ=YEARLY;UNTIL=19860301T020000Z")
             (observance "STANDARD" "19851001T030000" "+0200" "+0000" "RRULE:FREQ=YEARLY;UNTIL=19861001T010000Z"))])
    (for-each
      (lambda (day offset)
        (check-equal? (string-append day offset) (string-append day (substring (start-in "Odd" z (string-append (substring day 0 4) (substring day 5 7) (substring day 8 10) "T120000")) 16 21))))
      '("1980-02-01" "1980-05-01" "1981-05-01" "1981-11-01" "1982-05-01" "1983-05-01" "1985-05-01"
        "1986-05-01" "1987-05-01" "1989-05-01" "1991-05-01" "2030-05-01")
      '("+0000" "+0100" "+0000" "+0000" "+0100" "+0100" "+0200" "+0200" "+0000" "+0000" "+0100" "+0100"))))

(test "an observance rule that is not yearly is not followed"
  (check-equal? "2026-01-05T10:00+0100"
    (start-in "Busy" (vtimezone "Busy" (observance "STANDARD" "19700101T000000" "+0100" "+0100" "RRULE:FREQ=SECONDLY"))
      "20260105T100000")))

(test "an observance rule with times of day is not followed"
  (check-equal? "2026-07-05T10:00+0100"
    (start-in "Timed" (vtimezone "Timed"
                        (observance "STANDARD" "19701025T030000" "+0200" "+0100")
                        (observance "DAYLIGHT" "19700329T020000" "+0100" "+0200" "RRULE:FREQ=YEARLY;BYMONTH=3;BYHOUR=2"))
      "20260705T100000")))

(test "a definition without a usable observance is unknown"
  (check-equal? "2026-01-05T10:00"
    (start-in "Empty" (vtimezone "Empty" (list "BEGIN:STANDARD" "END:STANDARD")) "20260105T100000")))

(test "a rule in a file's zone, its UNTIL an instant"
  (check-equal? '("2026-03-28T09:00+0100" "2026-03-29T09:00+0200")
    (starts (zoned-event (central "Custom") "Custom" "20260328T090000" "RRULE:FREQ=DAILY;UNTIL=20260329T070000Z")
      (make-plain-date 2026 1 1) (make-plain-date 2027 1 1) utc)))

(test "ical-property-time"
  (let* ([cal (zoned-event (central "Custom") "Custom" "20260105T100000" "DTSTAMP:20260101T000000Z"
                "EXDATE;VALUE=DATE:20260101,20260102" "CREATED:20260101T000000")]
         [e (car (ical-find-components cal "VEVENT"))]
         [time (lambda (name) (ical-property-time (ical-find-property e name) cal))])
    (check-equal? "2026-01-05T10:00+0100" (time-string (time "DTSTART")))
    (check-equal? "2026-01-01T00:00+0000" (time-string (time "DTSTAMP")))
    (check-equal? (list (make-plain-date 2026 1 1) (make-plain-date 2026 1 2)) (time "EXDATE"))
    (check-equal? (make-plain-date-time 2026 1 1 0 0) (time "CREATED"))))

;; The instants a written VTIMEZONE gives for local times, against the
;; database's, every few days and every half hour around each change.
(define (compare-written name from-year to-year)
  (let* ([zone (time-zone name)]
         [written (ical-vtimezone zone from-year to-year)]
         [renamed (ical-set-property written (make-ical-property "TZID" "Written/Zone"))]
         [low (zoned-date-time-instant (plain-date-time->zoned-date-time (make-plain-date-time from-year 1 2) zone))]
         [high (zoned-date-time-instant (plain-date-time->zoned-date-time (make-plain-date-time (+ to-year 1) 1 1) zone))]
         [around
           (let loop ([at low] [out '()])
             (let ([next (time-zone-next-transition zone at)])
               (if (and next (instant<? next high))
                   (let ([local (zoned-date-time->plain-date-time (instant->zoned-date-time next zone))])
                     (loop next
                       (append (map (lambda (m) (plain-date-time-add local (span [minutes m])))
                                 '(-1500 -90 -60 -30 -1 0 1 30 60 90 1500))
                         out)))
                   out)))]
         [walls (append around
                  (let loop ([d (make-plain-date-time from-year 1 2 13 0)] [out '()])
                    (if (< (plain-date-time-year d) (+ to-year 1))
                        (loop (plain-date-time-add d (span [days 3])) (cons d out))
                        out)))]
         [event (make-ical-component "VEVENT"
                  (list (make-ical-property "DTSTART" '(("TZID" "Written/Zone")) (car walls))
                        (make-ical-property "RDATE" '(("TZID" "Written/Zone")) (cdr walls)))
                  '())]
         [cal (make-ical-component "VCALENDAR" '() (list renamed event))]
         ;; Read back from text, so that what is compared is what is written.
         [cal (car (ical-read (ical->bytevector cal)))]
         [seconds (lambda (z) (instant-seconds (zoned-date-time-instant z)))]
         [expected (sort < (map (lambda (w) (seconds (plain-date-time->zoned-date-time w zone))) walls))]
         [actual (map (lambda (o) (seconds (ical-occurrence-start o)))
                   (ical-occurrences cal (make-plain-date (- from-year 1) 1 1) (make-plain-date (+ to-year 2) 1 1) utc))]
         ;; Two walls of a gap may name one instant, listed once.
         [unique (lambda (ns) (let loop ([ns ns]) (cond [(null? ns) '()]
                                                       [(and (pair? (cdr ns)) (= (car ns) (cadr ns))) (loop (cdr ns))]
                                                       [else (cons (car ns) (loop (cdr ns)))])))])
    (check-equal? (list name (length (unique expected))) (list name (length actual)))
    (check-equal? (list name '())
      (list name (let loop ([a (unique expected)] [b actual] [n 0])
                   (cond
                     [(or (null? a) (null? b) (= n 5)) '()]
                     [(= (car a) (car b)) (loop (cdr a) (cdr b) n)]
                     [else (cons (list (car a) (car b)) (loop (cdr a) (cdr b) (+ n 1)))]))))))

(test "a written VTIMEZONE gives the database's offsets"
  (for-each (lambda (name) (compare-written name 2000 2030))
    '("Europe/Berlin" "America/New_York" "Europe/Dublin" "Australia/Lord_Howe" "Africa/Casablanca"
      "Asia/Kolkata" "America/Sao_Paulo" "Pacific/Apia" "America/Havana" "America/Santiago" "UTC"
      "Europe/Moscow" "Asia/Gaza")))

(test "a written VTIMEZONE uses yearly rules where the changes repeat"
  (let* ([z (ical-vtimezone berlin 2000 2030)]
         [rules (filter values (map (lambda (c) (ical-value c "RRULE")) (ical-component-components z)))])
    (check-equal? 2 (length rules))
    (check-equal? '(((-1 . 7)) ((-1 . 7))) (map ical-recur-by-day rules))
    (check-equal? "Europe/Berlin" (ical-value z "TZID"))))

(test "ical-vtimezone checks its arguments"
  (check-raises assertion-violation? (ical-vtimezone "Europe/Berlin" 2000 2001))
  (check-raises assertion-violation? (ical-vtimezone berlin 2002 2001)))
