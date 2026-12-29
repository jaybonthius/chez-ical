;;; Rule parts together, where implementations part most often.
(import (chezscheme) (datetime) (ical) (test) (helpers))

(define (instances start rule n)
  (let ([next (ical-occurrence-generator (event start (string-append "RRULE:" rule))
                (make-plain-date 2000 1 1) (make-plain-date 2100 1 1) utc)])
    (let loop ([i 0] [out '()])
      (let ([o (and (< i n) (next))])
        (if o
            (let ([s (ical-occurrence-start o)])
              (loop (+ i 1) (cons (if (plain-date? s) (time-string s) (substring (time-string s) 0 16)) out)))
            (reverse out))))))

(define (date s) (string-append "DTSTART;VALUE=DATE:" s))

(test "BYSETPOS over BYDAY limited by negative BYMONTHDAY"
  (check-equal? '("2026-01-30" "2026-02-27" "2026-03-31")
    (instances (date "20260130") "FREQ=MONTHLY;BYDAY=MO,TU,WE,TH,FR;BYMONTHDAY=-1,-2,-3;BYSETPOS=-1" 3)))

(test "BYSETPOS over months, weekdays and hours together"
  (check-equal? '("2026-03-01T09:00" "2026-09-27T17:00" "2027-03-07T09:00" "2027-09-26T17:00")
    (instances "DTSTART:20260301T090000" "FREQ=YEARLY;BYMONTH=3,9;BYDAY=SU;BYHOUR=9,17;BYSETPOS=1,-1" 4)))

(test "BYSETPOS below DAILY picks within each period"
  (check-equal? '("2026-01-01T09:45" "2026-01-01T10:45" "2026-01-01T11:45")
    (instances "DTSTART:20260101T094500" "FREQ=HOURLY;BYMINUTE=15,30,45;BYSETPOS=-1" 3)))

(test "positions out of range give nothing"
  (check-equal? '("2026-01-05")
    (instances (date "20260105") "FREQ=WEEKLY;BYDAY=MO,TU;BYSETPOS=3,-3" 5)))

(test "WKST with INTERVAL moves which weeks are taken"
  (check-equal? '("2026-01-03" "2026-01-04" "2026-01-19" "2026-01-24" "2026-01-25")
    (instances (date "20260103") "FREQ=WEEKLY;INTERVAL=3;BYDAY=SA,SU,MO;WKST=MO" 5))
  (check-equal? '("2026-01-03" "2026-01-18" "2026-01-19" "2026-01-24")
    (instances (date "20260103") "FREQ=WEEKLY;INTERVAL=3;BYDAY=SA,SU,MO;WKST=SU" 4)))

(test "negative BYYEARDAY in and out of leap years"
  (check-equal? '("2024-01-01" "2024-02-29" "2024-12-31" "2025-03-01" "2025-12-31")
    (instances (date "20240101") "FREQ=YEARLY;BYYEARDAY=-1,-366,60" 5)))

(test "negative BYWEEKNO counts from the week year's end"
  (check-equal? '("2025-12-22" "2025-12-28" "2026-12-28" "2027-01-03")
    (instances (date "20251222") "FREQ=YEARLY;BYWEEKNO=-1;BYDAY=MO,SU" 4)))

(test "week 53 only in years that have it"
  (check-equal? '("2026-12-31" "2032-12-30" "2037-12-31")
    (instances (date "20261231") "FREQ=YEARLY;BYWEEKNO=53;BYDAY=TH" 3)))

(test "a negative day of month only where the month has it"
  (check-equal? '("2027-03-01" "2028-05-01")
    (instances (date "20270301") "FREQ=MONTHLY;BYMONTHDAY=-31;BYDAY=MO" 2)))

(test "the order of a BY list does not matter"
  (check-equal? (instances (date "20260105") "FREQ=WEEKLY;BYDAY=MO,WE,FR;BYMONTH=1,2;BYSETPOS=-1,1" 8)
    (instances (date "20260105") "FREQ=WEEKLY;BYDAY=FR,MO,WE;BYMONTH=2,1;BYSETPOS=1,-1" 8)))
