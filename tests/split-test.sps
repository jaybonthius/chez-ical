(import (chezscheme) (datetime) (ical) (test) (helpers))

(define (from y m d) (make-plain-date y m d))

(define (described cal)
  (map (lambda (o)
         (list (time-string (ical-occurrence-start o)) (time-string (ical-occurrence-end o))
           (ical-value (ical-occurrence-component o) "SUMMARY")))
    (if cal (ical-occurrences cal (from 2025 1 1) (from 2028 1 1) berlin) '())))

(define (split cal rid)
  (ical-split-series cal "s" rid "t"))

;; Splits at the nth instance, checks that the two halves have the instances
;; of the whole, and returns them.
(define (check-split-at cal n)
  (let* ([all (ical-occurrences cal (from 2025 1 1) (from 2028 1 1) berlin)]
         [o (list-ref all n)])
    (let-values ([(before after) (split cal (ical-occurrence-recurrence-id o))])
      (check-equal? (described cal) (append (described before) (described after)))
      (values before after))))

(define (check-split cal)
  (let ([n (length (ical-occurrences cal (from 2025 1 1) (from 2028 1 1) berlin))])
    (do ([i 0 (+ i 1)]) ((= i (min n 12)))
      (check-split-at cal i))))

(define (series rule . more)
  (apply calendar
    "BEGIN:VEVENT" "UID:s" "SUMMARY:s" "DTSTART;TZID=Europe/Berlin:20260105T100000"
    "DTEND;TZID=Europe/Berlin:20260105T113000" rule
    (append more (list "END:VEVENT"))))

(define (event-series . content)
  (apply calendar "BEGIN:VEVENT" "UID:s" "SUMMARY:s" (append content (list "END:VEVENT"))))

(define (override rid-line start-line summary)
  (list "BEGIN:VEVENT" "UID:s" (string-append "SUMMARY:" summary) rid-line start-line "END:VEVENT"))

(define (with-overrides cal . overrides)
  (fold-left
    (lambda (cal o)
      (ical-add-component cal (car (ical-find-components (apply calendar o) "VEVENT"))))
    cal overrides))

(define (event-of cal) (car (ical-find-components cal "VEVENT")))

(define (text cal name)
  (let ([p (ical-find-property (event-of cal) name)])
    (and p (let* ([s (ical->string (make-ical-component "X" (list p) '()))])
             (substring s 9 (- (string-length s) 9))))))

(define (at y m d h) (make-plain-date-time y m d h 0))

(test "a counted series keeps the count in two"
  (let-values ([(before after) (check-split-at (series "RRULE:FREQ=WEEKLY;COUNT=6") 2)])
    (check-equal? "RRULE:FREQ=WEEKLY;COUNT=2" (text before "RRULE"))
    (check-equal? "RRULE:FREQ=WEEKLY;COUNT=4" (text after "RRULE"))
    (check-equal? "DTSTART;TZID=Europe/Berlin:20260119T100000" (text after "DTSTART"))
    (check-equal? "DTEND;TZID=Europe/Berlin:20260119T113000" (text after "DTEND"))
    (check-equal? "UID:s" (text before "UID"))
    (check-equal? "UID:t" (text after "UID"))))

(test "an endless series gets UNTIL before the instance"
  (let-values ([(before after) (split (series "RRULE:FREQ=WEEKLY") (at 2026 1 19 10))])
    (check-equal? "RRULE:FREQ=WEEKLY;UNTIL=20260119T085959Z" (text before "RRULE"))
    (check-equal? "RRULE:FREQ=WEEKLY" (text after "RRULE"))
    (check-equal? 2 (length (described before)))))

(test "splitting at the first instance leaves the series whole"
  (let ([cal (series "RRULE:FREQ=WEEKLY;COUNT=3")])
    (let-values ([(before after) (split cal (at 2026 1 5 10))])
      (check-equal? #f before)
      (check-equal? cal after))))

(test "the halves have the instances of the whole"
  (for-each check-split
    (list (series "RRULE:FREQ=DAILY;COUNT=10")
          (series "RRULE:FREQ=DAILY;UNTIL=20260120T090000Z")
          (series "RRULE:FREQ=WEEKLY;INTERVAL=2;BYDAY=MO,WE,FR;WKST=SU;COUNT=12")
          (series "RRULE:FREQ=MONTHLY;BYDAY=MO,TU,WE,TH,FR;BYSETPOS=-1;COUNT=8")
          (series "RRULE:FREQ=YEARLY;BYMONTH=1,3;BYMONTHDAY=5;COUNT=5")
          (series "RRULE:FREQ=HOURLY;INTERVAL=7;COUNT=15")
          (series "RRULE:FREQ=WEEKLY;COUNT=8" "EXDATE;TZID=Europe/Berlin:20260112T100000,20260202T100000"
            "RDATE;TZID=Europe/Berlin:20260107T120000,20260304T120000")
          (series "RRULE:FREQ=WEEKLY;COUNT=8" "EXDATE;VALUE=DATE:20260126")
          (series "RDATE;TZID=Europe/Berlin:20260107T120000,20260114T120000,20260121T120000")
          (with-overrides (series "RRULE:FREQ=WEEKLY;COUNT=8")
            (override "RECURRENCE-ID;TZID=Europe/Berlin:20260112T100000" "DTSTART;TZID=Europe/Berlin:20260113T100000" "one")
            (override "RECURRENCE-ID;TZID=Europe/Berlin:20260209T100000" "DTSTART;TZID=Europe/Berlin:20260210T100000" "two"))
          (with-overrides (series "RRULE:FREQ=WEEKLY;COUNT=10")
            (override "RECURRENCE-ID;TZID=Europe/Berlin;RANGE=THISANDFUTURE:20260119T100000"
              "DTSTART;TZID=Europe/Berlin:20260120T150000" "later")
            (override "RECURRENCE-ID;TZID=Europe/Berlin:20260202T100000" "DTSTART;TZID=Europe/Berlin:20260201T090000" "single"))
          (event-series "DTSTART;VALUE=DATE:20260105" "RRULE:FREQ=WEEKLY;UNTIL=20260316")
          (event-series "DTSTART:20260105T100000Z" "RRULE:FREQ=DAILY;COUNT=5")
          (event-series "DTSTART:20260105T100000" "RRULE:FREQ=DAILY;UNTIL=20260111T100000"))))

(test "a THISANDFUTURE override before the split goes on after it"
  (let ([cal (with-overrides (series "RRULE:FREQ=WEEKLY;COUNT=6")
               (override "RECURRENCE-ID;TZID=Europe/Berlin;RANGE=THISANDFUTURE:20260112T100000"
                 "DTSTART;TZID=Europe/Berlin:20260112T140000" "later"))])
    (let-values ([(before after) (check-split-at cal 3)])
      (check-equal? 2 (length (ical-find-components after "VEVENT"))))))

(test "the halves keep what else the calendar holds"
  (let* ([cal (ical-set-property (series "RRULE:FREQ=WEEKLY;COUNT=3") (make-ical-property "NAME" "Club"))]
         [cal (ical-add-component cal (make-ical-component "VTIMEZONE" (list (make-ical-property "TZID" "Z")) '()))]
         [cal (ical-add-component cal
                 (event-of (calendar "BEGIN:VEVENT" "UID:other" "DTSTART:20260105T100000Z" "END:VEVENT")))])
    (let-values ([(before after) (split cal (at 2026 1 12 10))])
      (check-equal? "Club" (ical-value before "NAME"))
      (check-equal? "Club" (ical-value after "NAME"))
      (check-equal? '("VEVENT" "VTIMEZONE" "VEVENT") (map ical-component-name (ical-component-components before)))
      (check-equal? '("VTIMEZONE" "VEVENT") (map ical-component-name (ical-component-components after))))))

(test "what is no instance raises"
  (check-raises assertion-violation? (split (series "RRULE:FREQ=WEEKLY") (at 2026 1 6 10)))
  (check-raises assertion-violation? (split (series "RRULE:FREQ=WEEKLY") (make-plain-date 2026 1 12)))
  (check-raises assertion-violation? (ical-split-series (series "RRULE:FREQ=WEEKLY") "nobody" (at 2026 1 12 10) "t"))
  (check-raises assertion-violation? (split (event-series "DTSTART:20260105T100000Z") (at 2026 1 5 10))))
