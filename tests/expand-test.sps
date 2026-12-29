(import (chezscheme) (datetime) (ical) (test) (helpers))

(define (from y m d) (make-plain-date y m d))

(define (instances cal a b zone)
  (occurrence-strings (ical-occurrences cal a b zone)))

(define (summaries occurrences)
  (map (lambda (o) (ical-value (ical-occurrence-component o) "SUMMARY")) occurrences))

(define (january cal zone)
  (instances cal (from 2026 1 1) (from 2026 2 1) zone))

(test "ends by DTEND, by DURATION and by neither"
  (check-equal? '("2026-01-05T10:00+0100 2026-01-05T11:30+0100")
    (january (event "DTSTART;TZID=Europe/Berlin:20260105T100000" "DTEND;TZID=Europe/Berlin:20260105T113000") berlin))
  (check-equal? '("2026-01-05T10:00+0000 2026-01-06T11:00+0000")
    (january (event "DTSTART:20260105T100000Z" "DURATION:P1DT1H") utc))
  (check-equal? '("2026-01-05T10:00+0000 2026-01-05T10:00+0000") (january (event "DTSTART:20260105T100000Z") utc))
  (check-equal? '("2026-01-05 2026-01-06") (january (event "DTSTART;VALUE=DATE:20260105") utc))
  (check-equal? '("2026-01-05 2026-01-08")
    (january (event "DTSTART;VALUE=DATE:20260105" "DTEND;VALUE=DATE:20260108") utc))
  (check-equal? '("2026-01-05 2026-01-19")
    (january (event "DTSTART;VALUE=DATE:20260105" "DURATION:P2W") utc)))

(test "an all-day DTEND not after DTSTART is one day"
  (check-equal? '("2026-01-05 2026-01-06")
    (january (event "DTSTART;VALUE=DATE:20260105" "DTEND;VALUE=DATE:20260105") utc)))

(test "a timed DTEND before DTSTART is a point"
  (check-equal? '("2026-01-05T10:00+0000 2026-01-05T10:00+0000")
    (january (event "DTSTART:20260105T100000Z" "DTEND:20260105T090000Z") utc)))

(test "DTEND in another zone is shown in it"
  (check-equal? '("2026-01-05T09:00-0500 2026-01-05T21:00+0000")
    (january (event "DTSTART;TZID=America/New_York:20260105T090000" "DTEND;TZID=Europe/London:20260105T210000") utc)))

(test "DTEND gives every instance the same exact length; DURATION days are on the calendar"
  ;; The clocks of Berlin go forward on 29 March 2026.
  (check-equal? '("2026-03-28T12:00+0100 2026-03-29T13:00+0200" "2026-03-29T12:00+0200 2026-03-30T12:00+0200")
    (instances (event "DTSTART;TZID=Europe/Berlin:20260328T120000" "DTEND;TZID=Europe/Berlin:20260329T130000"
                 "RRULE:FREQ=DAILY;COUNT=2")
      (from 2026 3 1) (from 2026 5 1) berlin))
  (check-equal? '("2026-03-28T12:00+0100 2026-03-29T12:00+0200" "2026-03-29T12:00+0200 2026-03-30T12:00+0200")
    (instances (event "DTSTART;TZID=Europe/Berlin:20260328T120000" "DURATION:P1D" "RRULE:FREQ=DAILY;COUNT=2")
      (from 2026 3 1) (from 2026 5 1) berlin)))

(test "touching the span"
  (let ([cal (calendar "BEGIN:VEVENT" "SUMMARY:ends at the start" "DTSTART:20260105T080000Z" "DTEND:20260105T090000Z" "END:VEVENT"
                       "BEGIN:VEVENT" "SUMMARY:over the start" "DTSTART:20260105T083000Z" "DTEND:20260105T093000Z" "END:VEVENT"
                       "BEGIN:VEVENT" "SUMMARY:point at the start" "DTSTART:20260105T090000Z" "END:VEVENT"
                       "BEGIN:VEVENT" "SUMMARY:around" "DTSTART:20260101T000000Z" "DTEND:20260201T000000Z" "END:VEVENT"
                       "BEGIN:VEVENT" "SUMMARY:starts at the end" "DTSTART:20260105T100000Z" "DTEND:20260105T110000Z" "END:VEVENT"
                       "BEGIN:VEVENT" "SUMMARY:point at the end" "DTSTART:20260105T100000Z" "END:VEVENT"
                       "BEGIN:VEVENT" "SUMMARY:no times" "END:VEVENT")])
    (check-equal? '("around" "over the start" "point at the start")
      (summaries (ical-occurrences cal (make-plain-date-time 2026 1 5 9 0) (make-plain-date-time 2026 1 5 10 0) utc)))))

(test "whole days are in the viewer's zone"
  (let ([cal (event "DTSTART;VALUE=DATE:20260310")])
    (check-equal? '("2026-03-10 2026-03-11")
      (instances cal (make-plain-date-time 2026 3 10 23 0) (from 2026 3 11) new-york))
    ;; 10 March in Berlin ends at 22:00 UTC.
    (check-equal? '() (instances cal (iso8601->instant "2026-03-10T23:00:00Z") (from 2026 3 12) berlin))
    (check-equal? '("2026-03-10 2026-03-11")
      (instances cal (iso8601->instant "2026-03-10T23:00:00Z") (from 2026 3 12) new-york))))

(test "floating times are in the viewer's zone"
  (let ([cal (event "DTSTART:20260105T090000" "DTEND:20260105T100000")])
    (check-equal? '("2026-01-05T09:00 2026-01-05T10:00")
      (instances cal (make-plain-date-time 2026 1 5 9 30) (from 2026 1 6) new-york))
    (check-equal? '() (instances cal (iso8601->instant "2026-01-05T14:00:00Z") (from 2026 1 6) berlin))))

(test "instances come in order of start, across components and zones"
  (let ([cal (calendar "BEGIN:VEVENT" "UID:a" "SUMMARY:a" "DTSTART;TZID=America/New_York:20260101T090000" "RRULE:FREQ=DAILY;COUNT=2" "END:VEVENT"
                       "BEGIN:VEVENT" "UID:b" "SUMMARY:b" "DTSTART;TZID=Europe/Berlin:20260101T100000" "RRULE:FREQ=DAILY;COUNT=2" "END:VEVENT"
                       "BEGIN:VEVENT" "UID:c" "SUMMARY:c" "DTSTART;VALUE=DATE:20260102" "END:VEVENT")])
    (check-equal? '("b" "a" "c" "b" "a")
      (summaries (ical-occurrences cal (from 2026 1 1) (from 2026 1 5) utc)))))

(test "the generator gives the same, one at a time"
  (let ([next (ical-occurrence-generator (event "DTSTART:20260105T100000Z" "RRULE:FREQ=DAILY")
                (from 2026 1 1) (from 9999 1 1) utc)])
    (check-equal? "2026-01-05T10:00+0000" (time-string (ical-occurrence-start (next))))
    (check-equal? "2026-01-06T10:00+0000" (time-string (ical-occurrence-start (next))))))

(test "UNTIL against a start in a zone is an instant"
  ;; 09:00 in New York is 14:00 UTC in winter.
  (let ([count (lambda (until)
                 (length (starts (event "DTSTART;TZID=America/New_York:20260105T090000"
                                   (string-append "RRULE:FREQ=DAILY;UNTIL=" until))
                           (from 2026 1 1) (from 2026 3 1) utc)))])
    (check-equal? 3 (count "20260107T140000Z"))
    (check-equal? 2 (count "20260107T135959Z"))
    (check-equal? 3 (count "20260108T000000Z")))
  (check-equal? '("2026-01-05T23:30+0100" "2026-01-06T23:30+0100")
    (starts (event "DTSTART;TZID=Europe/Berlin:20260105T233000" "RRULE:FREQ=DAILY;UNTIL=20260106T223000Z")
      (from 2026 1 1) (from 2026 3 1) berlin)))

(test "lenient UNTIL"
  (define (until start value)
    (starts (event start (string-append "RRULE:FREQ=DAILY;UNTIL=" value)) (from 2026 1 1) (from 2026 3 1) utc))
  (check-equal? '("2026-01-05" "2026-01-06") (until "DTSTART;VALUE=DATE:20260105" "20260106T235959Z"))
  (check-equal? '("2026-01-05" "2026-01-06") (until "DTSTART;VALUE=DATE:20260105" "20260106T000000Z"))
  (check-equal? '("2026-01-05T09:00-0500" "2026-01-06T09:00-0500")
    (until "DTSTART;TZID=America/New_York:20260105T090000" "20260106"))
  (check-equal? '("2026-01-05T09:00-0500" "2026-01-06T09:00-0500")
    (until "DTSTART;TZID=America/New_York:20260105T090000" "20260106T090000"))
  (check-equal? '("2026-01-05T09:00" "2026-01-06T09:00") (until "DTSTART:20260105T090000" "20260106T090000Z"))
  (check-equal? '("2026-01-05T09:00+0000" "2026-01-06T09:00+0000") (until "DTSTART:20260105T090000Z" "20260106T090000")))

(test "a rule time in a gap takes the offset before it and is counted"
  (check-equal? '("2026-03-28T02:30+0100" "2026-03-29T03:30+0200" "2026-03-30T02:30+0200")
    (starts (event "DTSTART;TZID=Europe/Berlin:20260328T023000" "RRULE:FREQ=DAILY;COUNT=3")
      (from 2026 3 1) (from 2026 5 1) berlin)))

(test "a time in a fold is the first occurrence"
  (check-equal? '("2026-10-24T02:30+0200" "2026-10-25T02:30+0200" "2026-10-26T02:30+0100")
    (starts (event "DTSTART;TZID=Europe/Berlin:20261024T023000" "RRULE:FREQ=DAILY;COUNT=3")
      (from 2026 10 1) (from 2026 12 1) berlin)))

(test "a rule below DAILY across a gap gives each instant once, in order"
  (check-equal? '("2026-03-29T01:30+0100" "2026-03-29T03:00+0200" "2026-03-29T03:30+0200" "2026-03-29T04:00+0200")
    (starts (event "DTSTART;TZID=Europe/Berlin:20260329T013000" "RRULE:FREQ=MINUTELY;INTERVAL=30;UNTIL=20260329T020000Z")
      (from 2026 3 29) (from 2026 3 30) berlin))
  (check-equal? '("2026-03-29T01:00+0100" "2026-03-29T03:00+0200" "2026-03-29T04:00+0200")
    (starts (event "DTSTART;TZID=Europe/Berlin:20260329T010000" "RRULE:FREQ=HOURLY;UNTIL=20260329T020000Z")
      (from 2026 3 29) (from 2026 3 30) berlin)))

(test "a rule below DAILY across a fold takes each wall time once"
  (check-equal? '("2026-10-25T01:00+0200" "2026-10-25T02:00+0200" "2026-10-25T03:00+0100")
    (starts (event "DTSTART;TZID=Europe/Berlin:20261025T010000" "RRULE:FREQ=HOURLY;COUNT=3")
      (from 2026 10 25) (from 2026 10 26) berlin)))

(test "DTSTART is the first instance even when the rule does not give it"
  (check-equal? '("2026-01-07" "2026-01-12" "2026-01-19")
    (starts (event "DTSTART;VALUE=DATE:20260107" "RRULE:FREQ=WEEKLY;BYDAY=MO;COUNT=3")
      (from 2026 1 1) (from 2026 3 1) utc)))

(test "a span far from DTSTART"
  (check-equal? '("2601-06-04" "2601-06-11")
    (starts (event "DTSTART;VALUE=DATE:19970605" "RRULE:FREQ=WEEKLY")
      (from 2601 6 1) (from 2601 6 15) utc))
  (check-equal? '("2400-02-29")
    (starts (event "DTSTART;VALUE=DATE:19960229" "RRULE:FREQ=YEARLY")
      (from 2400 1 1) (from 2401 1 1) utc))
  (check-equal? '("9999-01-01T00:00+0000" "9999-01-01T00:00+0000")
    (starts (calendar "BEGIN:VEVENT" "DTSTART:19700101T000000Z" "RRULE:FREQ=SECONDLY" "END:VEVENT"
                      "BEGIN:VEVENT" "DTSTART:99990101T000000Z" "END:VEVENT")
      (make-plain-date-time 9999 1 1) (make-plain-date-time 9999 1 1 0 0 1) utc))
  (check-equal? '("2026-01-05T09:00+0100")
    (starts (event "DTSTART;TZID=Europe/Berlin:19700105T090000" "RRULE:FREQ=WEEKLY;COUNT=100000")
      (from 2026 1 5) (from 2026 1 6) berlin)))

(test "a rule that can never match ends"
  (check-equal? '("1997-01-30")
    (starts (event "DTSTART;VALUE=DATE:19970130" "RRULE:FREQ=YEARLY;BYMONTH=2;BYMONTHDAY=30")
      (from 1997 1 1) (from 9999 12 31) utc))
  (check-equal? '("1997-01-30T00:00+0000")
    (starts (event "DTSTART:19970130T000000Z" "RRULE:FREQ=SECONDLY;BYMONTH=2;BYMONTHDAY=30;COUNT=5")
      (from 1997 1 1) (from 9999 12 31) utc))
  (check-equal? '("1997-01-30")
    (starts (event "DTSTART;VALUE=DATE:19970130" "RRULE:FREQ=MONTHLY;BYSETPOS=2")
      (from 1997 1 1) (from 9999 12 31) utc)))

(test "a week number's interval starts at the week year of DTSTART"
  ;; 30 December 2024 is the Monday of week 1 of 2025.
  (check-equal? '("2024-12-30" "2027-01-04" "2029-01-01")
    (starts (event "DTSTART;VALUE=DATE:20241230" "RRULE:FREQ=YEARLY;INTERVAL=2;BYWEEKNO=1;BYDAY=MO;COUNT=3")
      (from 2020 1 1) (from 2040 1 1) utc))
  (check-equal? '("2029-01-01" "2029-12-31")
    (starts (event "DTSTART;VALUE=DATE:20241230" "RRULE:FREQ=YEARLY;BYWEEKNO=1;BYDAY=MO")
      (from 2028 12 31) (from 2030 1 1) utc)))

(test "a sub-daily rule with a date start is not applied"
  (check-equal? '("2026-01-05")
    (starts (event "DTSTART;VALUE=DATE:20260105" "RRULE:FREQ=HOURLY") (from 2026 1 1) (from 2026 2 1) utc)))

(test "BYHOUR with a date start is ignored"
  (check-equal? '("2026-01-05" "2026-01-06")
    (starts (event "DTSTART;VALUE=DATE:20260105" "RRULE:FREQ=DAILY;BYHOUR=3;COUNT=2") (from 2026 1 1) (from 2026 2 1) utc)))

(test "RDATE of each kind, joined with the rule, once each"
  (check-equal? '("2026-01-05T10:00+0000 2026-01-05T11:00+0000"
                  "2026-01-06T10:00+0000 2026-01-06T11:00+0000"
                  "2026-01-07T12:00+0000 2026-01-07T13:00+0000"
                  "2026-01-08T10:00+0000 2026-01-08T15:00+0000"
                  "2026-01-09T10:00+0000 2026-01-09T10:15+0000")
    (january (event "DTSTART:20260105T100000Z" "DTEND:20260105T110000Z" "RRULE:FREQ=DAILY;COUNT=2"
               "RDATE:20260106T100000Z,20260107T120000Z"
               "RDATE;VALUE=PERIOD:20260108T100000Z/PT5H,20260109T100000Z/20260109T101500Z")
      utc))
  (check-equal? '("2026-01-05" "2026-01-20")
    (starts (event "DTSTART;VALUE=DATE:20260105" "RDATE;VALUE=DATE:20260120,20260105") (from 2026 1 1) (from 2026 2 1) utc)))

(test "EXDATE removes by instant, in any zone"
  (check-equal? '("2026-01-05T09:00-0500" "2026-01-08T09:00-0500")
    (starts (event "DTSTART;TZID=America/New_York:20260105T090000" "RRULE:FREQ=DAILY;COUNT=4"
              "EXDATE:20260106T140000Z" "EXDATE;TZID=Europe/Berlin:20260107T150000")
      (from 2026 1 1) (from 2026 2 1) new-york)))

(test "EXDATE as a date on a timed series removes that day"
  (check-equal? '("2026-01-05T23:00+0100" "2026-01-07T23:00+0100")
    (starts (event "DTSTART;TZID=Europe/Berlin:20260105T230000" "RRULE:FREQ=DAILY;COUNT=3"
              "EXDATE;VALUE=DATE:20260106")
      (from 2026 1 1) (from 2026 2 1) berlin)))

(test "EXDATE applies to DTSTART with no RRULE or RDATE"
  (check-equal? '()
    (starts (event "DTSTART;VALUE=DATE:20260105" "EXDATE;VALUE=DATE:20260105") (from 2026 1 1) (from 2026 2 1) utc)))

(test "EXDATE of DTSTART"
  (check-equal? '("2026-01-06")
    (starts (event "DTSTART;VALUE=DATE:20260105" "RRULE:FREQ=DAILY;COUNT=2" "EXDATE;VALUE=DATE:20260105")
      (from 2026 1 1) (from 2026 2 1) utc)))

(define (series . overrides)
  (apply calendar
    "BEGIN:VEVENT" "UID:s" "SUMMARY:weekly" "DTSTART;TZID=Europe/Berlin:20260105T100000"
    "DTEND;TZID=Europe/Berlin:20260105T110000" "RRULE:FREQ=WEEKLY;COUNT=5" "END:VEVENT"
    overrides))

(define (override rid summary . more)
  (append (list "BEGIN:VEVENT" "UID:s" (string-append "SUMMARY:" summary) rid) more (list "END:VEVENT")))

(define (rid day) (string-append "RECURRENCE-ID;TZID=Europe/Berlin:" day "T100000"))

(define (described cal a b)
  (map (lambda (o)
         (list (substring (time-string (ical-occurrence-start o)) 0 16)
           (ical-value (ical-occurrence-component o) "SUMMARY")
           (time-string (ical-occurrence-recurrence-id o))))
    (ical-occurrences cal a b berlin)))

(test "an override replaces its instance"
  (check-equal? '(("2026-01-05T10:00" "weekly" "2026-01-05T10:00")
                  ("2026-01-13T15:00" "moved" "2026-01-12T10:00")
                  ("2026-01-19T10:00" "weekly" "2026-01-19T10:00"))
    (described (apply series (override (rid "20260112") "moved" "DTSTART;TZID=Europe/Berlin:20260113T150000"))
      (from 2026 1 1) (from 2026 1 20))))

(test "an override moved out of the span or into it"
  (let ([cal (apply series
               (append (override (rid "20260112") "out" "DTSTART;TZID=Europe/Berlin:20260301T100000")
                 (override (rid "20260202") "in" "DTSTART;TZID=Europe/Berlin:20260114T100000")))])
    (check-equal? '(("2026-01-14T10:00" "in" "2026-02-02T10:00")) (described cal (from 2026 1 12) (from 2026 1 19)))
    (check-equal? '(("2026-03-01T10:00" "out" "2026-01-12T10:00")) (described cal (from 2026 3 1) (from 2026 3 2)))))

(test "an override whose master is missing, or that matches nothing, stands alone"
  (check-equal? '(("2026-01-12T12:00" "alone" "2026-01-12T10:00"))
    (described (apply calendar (override (rid "20260112") "alone" "DTSTART;TZID=Europe/Berlin:20260112T120000"))
      (from 2026 1 1) (from 2026 2 1)))
  (check-equal? 6
    (length (described (apply series (override (rid "20260107") "stray" "DTSTART;TZID=Europe/Berlin:20260107T100000"))
              (from 2026 1 1) (from 2026 3 1)))))

(test "an override wins over an EXDATE of its instance"
  (check-equal? '(("2026-01-12T12:00" "kept" "2026-01-12T10:00"))
    (described
      (apply calendar "BEGIN:VEVENT" "UID:s" "DTSTART;TZID=Europe/Berlin:20260105T100000" "RRULE:FREQ=WEEKLY;COUNT=3"
        "EXDATE;TZID=Europe/Berlin:20260112T100000" "END:VEVENT"
        (override (rid "20260112") "kept" "DTSTART;TZID=Europe/Berlin:20260112T120000"))
      (from 2026 1 12) (from 2026 1 13))))

(test "an override of a series with no rule replaces DTSTART"
  (check-equal? '(("2026-01-05T12:00" "new" "2026-01-05T10:00"))
    (described (apply calendar "BEGIN:VEVENT" "UID:s" "DTSTART;TZID=Europe/Berlin:20260105T100000" "END:VEVENT"
                 (override (rid "20260105") "new" "DTSTART;TZID=Europe/Berlin:20260105T120000"))
      (from 2026 1 1) (from 2026 2 1))))

(test "an override whose recurrence id is in UTC"
  (check-equal? '(("2026-01-12T11:00" "moved" "2026-01-12T10:00"))
    (described (apply series (override "RECURRENCE-ID:20260112T090000Z" "moved" "DTSTART:20260112T110000Z"))
      (from 2026 1 12) (from 2026 1 13))))

(define (future rid-day summary . more)
  (apply override (string-append "RECURRENCE-ID;TZID=Europe/Berlin;RANGE=THISANDFUTURE:" rid-day "T100000") summary more))

(test "THISANDFUTURE moves the later instances by the same local time and changes them"
  (let ([cal (apply series
               (future "20260112" "later" "DTSTART;TZID=Europe/Berlin:20260113T120000" "DTEND;TZID=Europe/Berlin:20260113T123000"))])
    (check-equal? '(("2026-01-05T10:00" "weekly" "2026-01-05T10:00")
                    ("2026-01-13T12:00" "later" "2026-01-12T10:00")
                    ("2026-01-20T12:00" "later" "2026-01-19T10:00")
                    ("2026-01-27T12:00" "later" "2026-01-26T10:00")
                    ("2026-02-03T12:00" "later" "2026-02-02T10:00"))
      (described cal (from 2026 1 1) (from 2026 3 1)))
    (check-equal? '("2026-01-27T12:00+0100 2026-01-27T12:30+0100")
      (occurrence-strings (ical-occurrences cal (from 2026 1 27) (from 2026 1 28) berlin)))))

(test "the next THISANDFUTURE takes over, and single overrides win"
  (let ([cal (apply series
               (append
                 (future "20260112" "second" "DTSTART;TZID=Europe/Berlin:20260112T120000")
                 (future "20260126" "third" "DTSTART;TZID=Europe/Berlin:20260126T080000")
                 (override (rid "20260119") "single" "DTSTART;TZID=Europe/Berlin:20260119T200000")))])
    (check-equal? '("weekly" "second" "single" "third" "third")
      (map cadr (described cal (from 2026 1 1) (from 2026 3 1))))
    (check-equal? '("2026-01-05T10:00" "2026-01-12T12:00" "2026-01-19T20:00" "2026-01-26T08:00" "2026-02-02T08:00")
      (map car (described cal (from 2026 1 1) (from 2026 3 1))))))

(test "THISANDFUTURE moving back into the span"
  (check-equal? '(("2025-12-20T10:00" "back" "2026-02-02T10:00"))
    (described
      (apply series (future "20260112" "back" "DTSTART;TZID=Europe/Berlin:20251129T100000"))
      (from 2025 12 20) (from 2025 12 21))))

(test "VTODO ends at DUE; a time of DUE alone is a point, a date that day"
  (let ([cal (calendar "BEGIN:VTODO" "UID:1" "DTSTART:20260105T090000Z" "DUE:20260106T090000Z" "END:VTODO"
                       "BEGIN:VTODO" "UID:2" "DUE:20260107T090000Z" "END:VTODO"
                       "BEGIN:VTODO" "UID:3" "DUE;VALUE=DATE:20260108" "END:VTODO"
                       "BEGIN:VTODO" "UID:4" "SUMMARY:no date" "END:VTODO")])
    (check-equal? '("2026-01-05T09:00+0000 2026-01-06T09:00+0000"
                    "2026-01-07T09:00+0000 2026-01-07T09:00+0000"
                    "2026-01-08 2026-01-09")
      (january cal utc))))

(test "VJOURNAL has instances and VFREEBUSY none"
  (check-equal? '("2026-01-05 2026-01-06")
    (january (calendar "BEGIN:VJOURNAL" "DTSTART;VALUE=DATE:20260105" "END:VJOURNAL"
               "BEGIN:VFREEBUSY" "DTSTART:20260105T000000Z" "DTEND:20260106T000000Z" "END:VFREEBUSY")
      utc)))

(test "several calendars, and a component alone"
  (let ([a (event "DTSTART:20260106T100000Z")]
        [b (event "DTSTART:20260105T100000Z")])
    (check-equal? '("2026-01-05T10:00+0000" "2026-01-06T10:00+0000")
      (starts (list a b) (from 2026 1 1) (from 2026 2 1) utc))
    (check-equal? '("2026-01-06T10:00+0000")
      (starts (car (ical-find-components a "VEVENT")) (from 2026 1 1) (from 2026 2 1) utc))))

(test "the recurrence id and TZID of an instance"
  (let ([o (car (ical-occurrences (series) (from 2026 1 12) (from 2026 1 13) utc))])
    (check-equal? (make-plain-date-time 2026 1 12 10 0) (ical-occurrence-recurrence-id o))
    (check-equal? "Europe/Berlin" (ical-occurrence-tzid o)))
  (let ([o (car (ical-occurrences (event "DTSTART:20260105T100000Z") (from 2026 1 1) (from 2026 2 1) utc))])
    (check-equal? #f (ical-occurrence-recurrence-id o))
    (check-equal? #f (ical-occurrence-tzid o))))

(test "a component with an unreadable rule has DTSTART only"
  (check-equal? '("2026-01-05")
    (starts (event "DTSTART;VALUE=DATE:20260105" "RRULE:FREQ=SOMETIMES") (from 2026 1 1) (from 2026 2 1) utc)))

(test "a calendar scale other than the Gregorian is refused at expansion"
  (let ([cal (event "DTSTART;VALUE=DATE:20260105" "RRULE:RSCALE=CHINESE;FREQ=YEARLY")])
    (check-equal? '(("RSCALE" . "CHINESE"))
      (ical-recur-other (ical-value (car (ical-find-components cal "VEVENT")) "RRULE")))
    (check-raises ical-unsupported-error? (ical-occurrences cal (from 2026 1 1) (from 2027 1 1) utc))))

(test "arguments are checked"
  (check-raises assertion-violation? (ical-occurrences (event) (from 2026 1 2) (from 2026 1 1) utc))
  (check-raises assertion-violation? (ical-occurrences (event) "2026" (from 2026 1 1) utc))
  (check-raises assertion-violation? (ical-occurrences (event) (from 2026 1 1) (from 2026 1 2) "UTC")))

(test "two walls of one day that name one instant are listed once"
  (check-equal? '("2025-03-29T02:00+0100" "2025-03-29T03:00+0100" "2025-03-30T03:00+0200" "2025-03-31T02:00+0200")
    (starts (event "DTSTART;TZID=Europe/Berlin:20250329T020000" "RRULE:FREQ=DAILY;BYHOUR=2,3;COUNT=5")
      (from 2025 3 1) (from 2025 5 1) berlin)))

(test "RANGE means this and future only when it says so"
  (define (moved range)
    (starts (apply series (override (string-append "RECURRENCE-ID;TZID=Europe/Berlin" range ":20260119T100000")
                             "m" "DTSTART;TZID=Europe/Berlin:20260119T150000"))
      (from 2026 1 19) (from 2026 2 1) berlin))
  (check-equal? '("2026-01-19T15:00+0100" "2026-01-26T10:00+0100") (moved ";RANGE=THISANDPRIOR"))
  (check-equal? '("2026-01-19T15:00+0100" "2026-01-26T15:00+0100") (moved ";RANGE=thisandfuture")))

(test "a sub-daily rule on a date start is reported"
  (let ([cal (event "DTSTART;VALUE=DATE:20260105" "RRULE:FREQ=HOURLY")])
    (check-equal? '((5 "RRULE"))
      (map (lambda (p) (list (ical-problem-line p) (ical-problem-name p))) (ical-problems cal))))
  (check-equal? '() (ical-problems (event "DTSTART;VALUE=DATE:20260105" "RRULE:FREQ=DAILY")))
  (check-equal? '() (ical-problems (event "DTSTART:20260105T000000Z" "RRULE:FREQ=HOURLY"))))

(test "a calendar scale other than the Gregorian is refused"
  (let ([cal (calendar "CALSCALE:HEBREW" "BEGIN:VEVENT" "UID:s" "DTSTART;VALUE=DATE:20260105" "RRULE:FREQ=YEARLY" "END:VEVENT")])
    (check-raises ical-unsupported-error? (ical-occurrences cal (from 2026 1 1) (from 2027 1 1) utc))
    (check-raises ical-unsupported-error? (ical-split-series cal "s" (make-plain-date 2027 1 5) "t")))
  (check-equal? '("2026-01-05")
    (starts (calendar "CALSCALE:gregorian" "BEGIN:VEVENT" "DTSTART;VALUE=DATE:20260105" "END:VEVENT")
      (from 2026 1 1) (from 2027 1 1) utc)))
