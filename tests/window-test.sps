(import (chezscheme) (datetime) (ical) (test) (helpers))

(define (seconds z) (instant-seconds (zoned-date-time-instant z)))

(define (occurrences cal from to viewer)
  (map (lambda (o)
         (let ([x (lambda (t)
                    (seconds (cond [(zoned-date-time? t) t]
                                   [(plain-date? t) (plain-date->zoned-date-time t viewer)]
                                   [else (plain-date-time->zoned-date-time t viewer)])))])
           (cons (x (ical-occurrence-start o)) (x (ical-occurrence-end o)))))
    (ical-occurrences cal (make-instant from 0) (make-instant to 0) viewer)))

(define (touching all from to)
  (filter (lambda (o)
            (and (< (car o) to) (or (> (cdr o) from) (and (= (car o) (cdr o)) (>= (car o) from)))))
    all))

(define (random-element v) (vector-ref v (random (vector-length v))))

(define (local-string instant zone)
  (let ([t (instant->zoned-date-time instant zone)])
    (format "~4,'0d~2,'0d~2,'0dT~2,'0d~2,'0d00" (zoned-date-time-year t) (zoned-date-time-month t)
      (zoned-date-time-day t) (zoned-date-time-hour t) (zoned-date-time-minute t))))

;; A query near a clock change must give what a wider query gives there.
;; The changes are past ones: zone data releases disagree about the future,
;; and in some a zone here stops changing.
(define (check-windows zone-name series-zone? rules lengths trials)
  (define zone (time-zone zone-name))
  (do ([i 0 (+ i 1)]) ((= i trials))
    (let* ([after (make-instant (+ (instant-seconds (iso8601->instant "2023-01-01T00:00:00Z")) (random 63000000)) 0)]
           [change (instant-seconds (time-zone-next-transition zone after))]
           [rule (random-element rules)]
           [duration (random-element lengths)]
           [start (make-instant (- change (+ (* 86400 (random 5)) (* 60 (random 200)))) 0)]
           [dtstart (if series-zone?
                        (format "DTSTART;TZID=~a:~a" zone-name (local-string start zone))
                        (format "DTSTART:~a" (local-string start zone)))]
           [cal (event dtstart (string-append "RRULE:" rule) duration)]
           [viewer (if series-zone? utc zone)]
           [all (occurrences cal (- change (* 12 86400)) (+ change (* 6 86400)) viewer)])
      (do ([j 0 (+ j 1)]) ((= j 8))
        (let* ([from (+ change (- (random 172800) 86400) (random-element (vector 0 0 259200)))]
               [to (+ from (random-element (vector 60 900 3600)) )])
          (check-equal? (list dtstart rule duration from to (touching all from to))
            (list dtstart rule duration from to (occurrences cal from to viewer))))))))

(define rules '#("FREQ=MINUTELY;INTERVAL=7" "FREQ=HOURLY" "FREQ=DAILY;BYHOUR=1,2,3" "FREQ=DAILY" "FREQ=WEEKLY"))

(define lengths
  '#("DURATION:PT0S" "DURATION:PT30M" "DURATION:PT26H" "DURATION:PT72H" "DURATION:P1D" "DURATION:P3D"))

(test "queries near clock changes, series in a zone"
  (random-seed 3)
  (for-each (lambda (zone) (check-windows zone #t rules lengths 12))
    '("Europe/Berlin" "Africa/Casablanca" "Australia/Lord_Howe" "America/Havana")))

(test "queries near clock changes, floating series"
  (random-seed 4)
  (for-each (lambda (zone) (check-windows zone #f rules lengths 12))
    '("Europe/Berlin" "Africa/Casablanca")))

(test "a long instance is found after a spring change"
  (check-equal? '("2025-03-28T12:00+0100")
    (starts (event "DTSTART;TZID=Europe/Berlin:20250328T120000" "DURATION:PT72H" "RRULE:FREQ=WEEKLY;COUNT=1")
      (make-plain-date-time 2025 3 31 12 30) (make-plain-date-time 2025 3 31 12 45) berlin)))

(test "of two local times that name one instant, a narrow query moves the one a wide query moves"
  ;; 02:00 and 03:00 are one instant in Berlin on 29 March 2026.
  (let ([cal (car (ical-read
                    (lines "BEGIN:VCALENDAR"
                      "BEGIN:VEVENT" "UID:s" "DTSTART;TZID=Europe/Berlin:20260328T020000"
                      "RRULE:FREQ=DAILY;BYHOUR=2,3;COUNT=6" "END:VEVENT"
                      "BEGIN:VEVENT" "UID:s" "RECURRENCE-ID;TZID=Europe/Berlin;RANGE=THISANDFUTURE:20260328T020000"
                      "DTSTART;TZID=Europe/Berlin:20260326T000000" "END:VEVENT"
                      "END:VCALENDAR")))])
    (check-equal? '("2026-03-27T00:00+0100")
      (starts cal (make-plain-date-time 2026 3 27 0 0) (make-plain-date-time 2026 3 27 0 30) berlin))
    (check-equal? '()
      (starts cal (make-plain-date-time 2026 3 27 0 30) (make-plain-date-time 2026 3 27 2 0) berlin))))
