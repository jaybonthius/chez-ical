;;; The examples of RFC 5545 section 3.8.5.3, with errata 3883 applied. All
;;; are in America/New_York.
(import (chezscheme) (datetime) (ical) (test) (helpers))

;; The first count instances from DTSTART on, as yyyymmdd, or with the time
;; as yyyymmddThhmm when time? is true.
(define (instances count time? . content)
  (let ([next (ical-occurrence-generator (apply event content)
                (make-plain-date 1990 1 1) (make-plain-date 2050 1 1) new-york)])
    (let loop ([i 0] [out '()])
      (let ([o (and (< i count) (next))])
        (if o
            (let* ([s (time-string (ical-occurrence-start o))]
                   [day (string-append (substring s 0 4) (substring s 5 7) (substring s 8 10))])
              (loop (+ i 1)
                (cons (if time? (string-append day "T" (substring s 11 13) (substring s 14 16)) day) out)))
            (reverse out))))))

;; The days of one month, as (days 1997 9 2 3) for 2 and 3 September 1997.
(define (days year month . ds)
  (map (lambda (d) (format "~4,'0d~2,'0d~2,'0d" year month d)) ds))

(define (range a b) (if (> a b) '() (cons a (range (+ a 1) b))))

(define (dtstart s) (string-append "DTSTART;TZID=America/New_York:" s))

(define (at day) (dtstart (string-append day "T090000")))

(define (all rule start)
  (instances 1000 #f (at start) (string-append "RRULE:" rule)))

(define (first count rule start)
  (instances count #f (at start) (string-append "RRULE:" rule)))

(test "daily for 10 occurrences"
  (check-equal? (apply days 1997 9 (range 2 11)) (all "FREQ=DAILY;COUNT=10" "19970902")))

(test "daily until December 24, 1997"
  (check-equal? (append (apply days 1997 9 (range 2 30)) (apply days 1997 10 (range 1 31))
                  (apply days 1997 11 (range 1 30)) (apply days 1997 12 (range 1 23)))
    (all "FREQ=DAILY;UNTIL=19971224T000000Z" "19970902")))

(test "the wall time stays across the clock change"
  (check-equal? '("1997-10-25T09:00-0400 1997-10-25T09:00-0400" "1997-10-26T09:00-0500 1997-10-26T09:00-0500")
    (occurrence-strings
      (ical-occurrences (event (at "19970902") "RRULE:FREQ=DAILY")
        (make-plain-date 1997 10 25) (make-plain-date 1997 10 27) new-york))))

(test "every other day"
  (check-equal? (append (days 1997 9 2 4 6 8 10 12 14 16 18 20 22 24 26 28 30)
                  (days 1997 10 2 4 6 8 10 12 14 16 18 20 22 24 26 28 30)
                  (days 1997 11 1 3 5 7 9 11 13 15 17 19 21 23 25 27 29)
                  (days 1997 12 1 3))
    (first 47 "FREQ=DAILY;INTERVAL=2" "19970902")))

(test "every 10 days, 5 occurrences"
  (check-equal? (append (days 1997 9 2 12 22) (days 1997 10 2 12))
    (all "FREQ=DAILY;INTERVAL=10;COUNT=5" "19970902")))

(test "every day in January for 3 years, both spellings"
  (let ([january (append (apply days 1998 1 (range 1 31)) (apply days 1999 1 (range 1 31))
                   (apply days 2000 1 (range 1 31)))])
    (check-equal? january (all "FREQ=YEARLY;UNTIL=20000131T140000Z;BYMONTH=1;BYDAY=SU,MO,TU,WE,TH,FR,SA" "19980101"))
    (check-equal? january (all "FREQ=DAILY;UNTIL=20000131T140000Z;BYMONTH=1" "19980101"))))

(test "weekly for 10 occurrences"
  (check-equal? (append (days 1997 9 2 9 16 23 30) (days 1997 10 7 14 21 28) (days 1997 11 4))
    (all "FREQ=WEEKLY;COUNT=10" "19970902")))

(test "weekly until December 24, 1997"
  (check-equal? (append (days 1997 9 2 9 16 23 30) (days 1997 10 7 14 21 28) (days 1997 11 4 11 18 25)
                  (days 1997 12 2 9 16 23))
    (all "FREQ=WEEKLY;UNTIL=19971224T000000Z" "19970902")))

(test "every other week"
  (check-equal? (append (days 1997 9 2 16 30) (days 1997 10 14 28) (days 1997 11 11 25)
                  (days 1997 12 9 23) (days 1998 1 6 20) (days 1998 2 3 17))
    (first 13 "FREQ=WEEKLY;INTERVAL=2;WKST=SU" "19970902")))

(test "Tuesday and Thursday for five weeks, both spellings"
  (let ([expected (append (days 1997 9 2 4 9 11 16 18 23 25 30) (days 1997 10 2))])
    (check-equal? expected (all "FREQ=WEEKLY;UNTIL=19971007T000000Z;WKST=SU;BYDAY=TU,TH" "19970902"))
    (check-equal? expected (all "FREQ=WEEKLY;COUNT=10;WKST=SU;BYDAY=TU,TH" "19970902"))))

(test "every other week on Monday, Wednesday and Friday until December 24, 1997"
  (check-equal? (append (days 1997 9 1 3 5 15 17 19 29) (days 1997 10 1 3 13 15 17 27 29 31)
                  (days 1997 11 10 12 14 24 26 28) (days 1997 12 8 10 12 22))
    (all "FREQ=WEEKLY;INTERVAL=2;UNTIL=19971224T000000Z;WKST=SU;BYDAY=MO,WE,FR" "19970901")))

(test "every other week on Tuesday and Thursday, 8 occurrences"
  (check-equal? (append (days 1997 9 2 4 16 18 30) (days 1997 10 2 14 16))
    (all "FREQ=WEEKLY;INTERVAL=2;COUNT=8;WKST=SU;BYDAY=TU,TH" "19970902")))

(test "monthly on the first Friday for 10 occurrences"
  (check-equal? (append (days 1997 9 5) (days 1997 10 3) (days 1997 11 7) (days 1997 12 5)
                  (days 1998 1 2) (days 1998 2 6) (days 1998 3 6) (days 1998 4 3) (days 1998 5 1)
                  (days 1998 6 5))
    (all "FREQ=MONTHLY;COUNT=10;BYDAY=1FR" "19970905")))

(test "monthly on the first Friday until December 24, 1997"
  (check-equal? (append (days 1997 9 5) (days 1997 10 3) (days 1997 11 7) (days 1997 12 5))
    (all "FREQ=MONTHLY;UNTIL=19971224T000000Z;BYDAY=1FR" "19970905")))

(test "every other month on the first and last Sunday"
  (check-equal? (append (days 1997 9 7 28) (days 1997 11 2 30) (days 1998 1 4 25) (days 1998 3 1 29)
                  (days 1998 5 3 31))
    (all "FREQ=MONTHLY;INTERVAL=2;COUNT=10;BYDAY=1SU,-1SU" "19970907")))

(test "monthly on the second to last Monday for 6 months"
  (check-equal? (append (days 1997 9 22) (days 1997 10 20) (days 1997 11 17) (days 1997 12 22)
                  (days 1998 1 19) (days 1998 2 16))
    (all "FREQ=MONTHLY;COUNT=6;BYDAY=-2MO" "19970922")))

(test "monthly on the third to last day"
  (check-equal? (append (days 1997 9 28) (days 1997 10 29) (days 1997 11 28) (days 1997 12 29)
                  (days 1998 1 29) (days 1998 2 26))
    (first 6 "FREQ=MONTHLY;BYMONTHDAY=-3" "19970928")))

(test "monthly on the 2nd and 15th"
  (check-equal? (append (days 1997 9 2 15) (days 1997 10 2 15) (days 1997 11 2 15) (days 1997 12 2 15)
                  (days 1998 1 2 15))
    (all "FREQ=MONTHLY;COUNT=10;BYMONTHDAY=2,15" "19970902")))

(test "monthly on the first and last day"
  (check-equal? (append (days 1997 9 30) (days 1997 10 1 31) (days 1997 11 1 30) (days 1997 12 1 31)
                  (days 1998 1 1 31) (days 1998 2 1))
    (all "FREQ=MONTHLY;COUNT=10;BYMONTHDAY=1,-1" "19970930")))

(test "every 18 months on the 10th to the 15th"
  (check-equal? (append (days 1997 9 10 11 12 13 14 15) (days 1999 3 10 11 12 13))
    (all "FREQ=MONTHLY;INTERVAL=18;COUNT=10;BYMONTHDAY=10,11,12,13,14,15" "19970910")))

(test "every Tuesday, every other month"
  (check-equal? (append (days 1997 9 2 9 16 23 30) (days 1997 11 4 11 18 25) (days 1998 1 6 13 20 27)
                  (days 1998 3 3 10 17 24 31))
    (first 18 "FREQ=MONTHLY;INTERVAL=2;BYDAY=TU" "19970902")))

(test "yearly in June and July"
  (check-equal? (append (days 1997 6 10) (days 1997 7 10) (days 1998 6 10) (days 1998 7 10)
                  (days 1999 6 10) (days 1999 7 10) (days 2000 6 10) (days 2000 7 10) (days 2001 6 10)
                  (days 2001 7 10))
    (all "FREQ=YEARLY;COUNT=10;BYMONTH=6,7" "19970610")))

(test "every other year in January, February and March"
  (check-equal? (append (days 1997 3 10) (days 1999 1 10) (days 1999 2 10) (days 1999 3 10)
                  (days 2001 1 10) (days 2001 2 10) (days 2001 3 10) (days 2003 1 10) (days 2003 2 10)
                  (days 2003 3 10))
    (all "FREQ=YEARLY;INTERVAL=2;COUNT=10;BYMONTH=1,2,3" "19970310")))

(test "every third year on the 1st, 100th and 200th day"
  (check-equal? (append (days 1997 1 1) (days 1997 4 10) (days 1997 7 19) (days 2000 1 1) (days 2000 4 9)
                  (days 2000 7 18) (days 2003 1 1) (days 2003 4 10) (days 2003 7 19) (days 2006 1 1))
    (all "FREQ=YEARLY;INTERVAL=3;COUNT=10;BYYEARDAY=1,100,200" "19970101")))

(test "every 20th Monday of the year"
  (check-equal? (append (days 1997 5 19) (days 1998 5 18) (days 1999 5 17))
    (first 3 "FREQ=YEARLY;BYDAY=20MO" "19970519")))

(test "Monday of week 20"
  (check-equal? (append (days 1997 5 12) (days 1998 5 11) (days 1999 5 17))
    (first 3 "FREQ=YEARLY;BYWEEKNO=20;BYDAY=MO" "19970512")))

(test "every Thursday in March"
  (check-equal? (append (days 1997 3 13 20 27) (days 1998 3 5 12 19 26) (days 1999 3 4 11 18 25))
    (first 11 "FREQ=YEARLY;BYMONTH=3;BYDAY=TH" "19970313")))

(test "every Thursday in June, July and August"
  (check-equal? (append (days 1997 6 5 12 19 26) (days 1997 7 3 10 17 24 31) (days 1997 8 7 14 21 28)
                  (days 1998 6 4 11 18 25) (days 1998 7 2 9 16 23 30) (days 1998 8 6 13 20 27)
                  (days 1999 6 3 10 17 24) (days 1999 7 1 8 15 22 29) (days 1999 8 5 12 19 26))
    (first 39 "FREQ=YEARLY;BYDAY=TH;BYMONTH=6,7,8" "19970605")))

(test "every Friday the 13th, DTSTART excluded"
  (check-equal? (append (days 1998 2 13) (days 1998 3 13) (days 1998 11 13) (days 1999 8 13)
                  (days 2000 10 13))
    (instances 5 #f (at "19970902") "EXDATE;TZID=America/New_York:19970902T090000"
      "RRULE:FREQ=MONTHLY;BYDAY=FR;BYMONTHDAY=13")))

(test "the first Saturday after the first Sunday"
  (check-equal? (append (days 1997 9 13) (days 1997 10 11) (days 1997 11 8) (days 1997 12 13)
                  (days 1998 1 10) (days 1998 2 7) (days 1998 3 7) (days 1998 4 11) (days 1998 5 9)
                  (days 1998 6 13))
    (first 10 "FREQ=MONTHLY;BYDAY=SA;BYMONTHDAY=7,8,9,10,11,12,13" "19970913")))

(test "US presidential election day"
  (check-equal? (append (days 1996 11 5) (days 2000 11 7) (days 2004 11 2))
    (first 3 "FREQ=YEARLY;INTERVAL=4;BYMONTH=11;BYDAY=TU;BYMONTHDAY=2,3,4,5,6,7,8" "19961105")))

(test "the third of Tuesday, Wednesday or Thursday in a month"
  (check-equal? (append (days 1997 9 4) (days 1997 10 7) (days 1997 11 6))
    (all "FREQ=MONTHLY;COUNT=3;BYDAY=TU,WE,TH;BYSETPOS=3" "19970904")))

(test "the second to last weekday of the month"
  (check-equal? (append (days 1997 9 29) (days 1997 10 30) (days 1997 11 27) (days 1997 12 30)
                  (days 1998 1 29) (days 1998 2 26) (days 1998 3 30))
    (first 7 "FREQ=MONTHLY;BYDAY=MO,TU,WE,TH,FR;BYSETPOS=-2" "19970929")))

(define (times rule)
  (instances 1000 #t (at "19970902") (string-append "RRULE:" rule)))

(test "every 3 hours from 9 to 5, errata 3883"
  (check-equal? '("19970902T0900" "19970902T1200" "19970902T1500")
    (times "FREQ=HOURLY;INTERVAL=3;UNTIL=19970902T210000Z")))

(test "every 15 minutes, 6 occurrences"
  (check-equal? '("19970902T0900" "19970902T0915" "19970902T0930" "19970902T0945" "19970902T1000"
                  "19970902T1015")
    (times "FREQ=MINUTELY;INTERVAL=15;COUNT=6")))

(test "every hour and a half, 4 occurrences"
  (check-equal? '("19970902T0900" "19970902T1030" "19970902T1200" "19970902T1330")
    (times "FREQ=MINUTELY;INTERVAL=90;COUNT=4")))

(test "every 20 minutes from 9:00 to 16:40, both spellings"
  (let ([expected (apply append
                    (map (lambda (day)
                           (apply append
                             (map (lambda (h)
                                    (map (lambda (m) (format "199709~2,'0dT~2,'0d~2,'0d" day h m)) '(0 20 40)))
                               (range 9 16))))
                      '(2 3)))])
    (check-equal? expected
      (instances 48 #t (at "19970902") "RRULE:FREQ=DAILY;BYHOUR=9,10,11,12,13,14,15,16;BYMINUTE=0,20,40"))
    (check-equal? expected
      (instances 48 #t (at "19970902") "RRULE:FREQ=MINUTELY;INTERVAL=20;BYHOUR=9,10,11,12,13,14,15,16"))))

(test "WKST changes the result"
  (check-equal? (days 1997 8 5 10 19 24)
    (all "FREQ=WEEKLY;INTERVAL=2;COUNT=4;BYDAY=TU,SU;WKST=MO" "19970805"))
  (check-equal? (days 1997 8 5 17 19 31)
    (all "FREQ=WEEKLY;INTERVAL=2;COUNT=4;BYDAY=TU,SU;WKST=SU" "19970805")))

(test "an invalid date is ignored and not counted"
  (check-equal? (append (days 2007 1 15 30) (days 2007 2 15) (days 2007 3 15 30))
    (all "FREQ=MONTHLY;BYMONTHDAY=15,30;COUNT=5" "20070115")))

(test "BYHOUR and BYMINUTE with every other January"
  (check-equal? '("19970105T0830" "19970105T0930" "19970112T0830" "19970112T0930")
    (instances 4 #t (dtstart "19970105T083000") "RRULE:FREQ=YEARLY;INTERVAL=2;BYMONTH=1;BYDAY=SU;BYHOUR=8,9;BYMINUTE=30"))
  (check-equal? '("19990103T0830")
    (let ([all (instances 40 #t (dtstart "19970105T083000") "RRULE:FREQ=YEARLY;INTERVAL=2;BYMONTH=1;BYDAY=SU;BYHOUR=8,9;BYMINUTE=30")])
      (list (list-ref all 8)))))
