#!chezscheme
;; Day numbers count from 1970-01-01, and wall seconds are local time
;; counted the same way without an offset.
(library (ical civil)
  (export days-from-civil civil-from-days weekday-from-days days-in-year
    date->days days->date date-time->wall wall->date-time)
  (import (chezscheme) (only (datetime) make-plain-date plain-date-year plain-date-month plain-date-day
                         make-plain-date-time plain-date-time-year plain-date-time-month
                         plain-date-time-day plain-date-time-hour plain-date-time-minute
                         plain-date-time-second leap-year?))

  ;; Howard Hinnant, "chrono-Compatible Low-Level Date Algorithms". The
  ;; rule engine does this for every candidate, and chez-datetime publishes
  ;; no day numbers.
  (define (days-from-civil year month day)
    (let* ([y (if (fx<= month 2) (fx- year 1) year)]
           [era (fxdiv y 400)]
           [yoe (fx- y (fx* era 400))]
           [doy (fx+ (fxquotient (fx+ (fx* 153 (fx+ month (if (fx> month 2) -3 9))) 2) 5) (fx- day 1))]
           [doe (fx+ (fx- (fx+ (fx* yoe 365) (fxquotient yoe 4)) (fxquotient yoe 100)) doy)])
      (fx+ (fx* era 146097) (fx- doe 719468))))

  (define (civil-from-days days)
    (let* ([z (fx+ days 719468)]
           [era (fxdiv z 146097)]
           [doe (fx- z (fx* era 146097))]
           [yoe (fxquotient (fx- (fx+ (fx- doe (fxquotient doe 1460)) (fxquotient doe 36524))
                                  (fxquotient doe 146096))
                  365)]
           [doy (fx- doe (fx- (fx+ (fx* 365 yoe) (fxquotient yoe 4)) (fxquotient yoe 100)))]
           [mp (fxquotient (fx+ (fx* 5 doy) 2) 153)]
           [day (fx+ (fx- doy (fxquotient (fx+ (fx* 153 mp) 2) 5)) 1)]
           [month (if (fx< mp 10) (fx+ mp 3) (fx- mp 9))]
           [year (fx+ yoe (fx* era 400))])
      (values (if (fx<= month 2) (fx+ year 1) year) month day)))

  ;; Monday is 1 and Sunday 7, as ISO 8601 numbers them.
  (define (weekday-from-days days) (fx+ (fxmod (fx+ days 3) 7) 1))

  (define (days-in-year year) (if (leap-year? year) 366 365))

  (define (date->days d)
    (days-from-civil (plain-date-year d) (plain-date-month d) (plain-date-day d)))

  (define (days->date days)
    (let-values ([(y m d) (civil-from-days days)]) (make-plain-date y m d)))

  (define (date-time->wall dt)
    (fx+ (fx* 86400 (days-from-civil (plain-date-time-year dt) (plain-date-time-month dt)
                      (plain-date-time-day dt)))
         (fx+ (fx* 3600 (plain-date-time-hour dt))
              (fx+ (fx* 60 (plain-date-time-minute dt)) (plain-date-time-second dt)))))

  (define (wall->date-time wall)
    (let ([s (fxmod wall 86400)])
      (let-values ([(y m d) (civil-from-days (fxdiv wall 86400))])
        (make-plain-date-time y m d (fxquotient s 3600) (fxremainder (fxquotient s 60) 60)
          (fxremainder s 60))))))
