;; A calendar of 10,000 events, 500 of them repeating, read, written and
;; expanded. CPU and elapsed milliseconds, the fastest of five runs.
(import (chezscheme) (datetime) (ical))

(define (pad n) (format "~2,'0d" n))

(define (day y m d) (format "~d~a~a" y (pad m) (pad d)))

(define (event-lines i repeating?)
  (let* ([year (+ 2016 (random 11))]
         [month (+ 1 (random 12))]
         [date (day year month (+ 1 (random 28)))]
         [time (format "~a~a00" (pad (+ 7 (random 12))) (pad (* 15 (random 4))))]
         [zone (case (random 5) [(0) "Z"] [(1) "date"] [else "Europe/Berlin"])])
    (define (stamp d t)
      (cond
        [(string=? zone "date") (format ";VALUE=DATE:~a" d)]
        [(string=? zone "Z") (format ":~aT~aZ" d t)]
        [else (format ";TZID=~a:~aT~a" zone d t)]))
    (append
      (list "BEGIN:VEVENT"
        (format "UID:~a@example.com" i)
        "DTSTAMP:20260101T000000Z"
        (format "DTSTART~a" (stamp date time))
        "DURATION:PT1H"
        (format "SUMMARY:Event ~a with a title of ordinary length" i)
        "LOCATION:Room 12\\, second floor"
        (format "DESCRIPTION:~a" (make-string (random 200) #\x)))
      (if repeating?
          (list
            (string-append "RRULE:"
              (vector-ref '#("FREQ=DAILY;COUNT=200" "FREQ=WEEKLY" "FREQ=WEEKLY;BYDAY=MO,WE,FR"
                             "FREQ=MONTHLY;BYDAY=2TU" "FREQ=YEARLY" "FREQ=WEEKLY;INTERVAL=2;COUNT=50"
                             "FREQ=MONTHLY;BYDAY=MO,TU,WE,TH,FR;BYSETPOS=-1")
                (random 7)))
            (format "EXDATE~a" (stamp date time)))
          '())
      (list "END:VEVENT"))))

(define (calendar-text)
  (random-seed 1)
  (let-values ([(port extract) (open-string-output-port)])
    (define (line s) (put-string port s) (put-string port "\r\n"))
    (line "BEGIN:VCALENDAR")
    (line "VERSION:2.0")
    (line "PRODID:-//example//bench//EN")
    (do ([i 0 (+ i 1)]) ((= i 10000))
      (for-each line (event-lines i (= (mod i 20) 0))))
    (line "END:VCALENDAR")
    (extract)))

(define (ms time) (+ (* 1000.0 (time-second time)) (/ (time-nanosecond time) 1e6)))

(define (measure name thunk)
  (let loop ([k 0] [cpu #f] [real #f] [result #f])
    (if (= k 5)
        (begin (printf "~22a ~8,2f ms CPU ~8,2f ms elapsed  ~a\n" name cpu real result) (flush-output-port (current-output-port)))
        (begin
          (collect (collect-maximum-generation))
          (let* ([before (statistics)]
                 [value (thunk)]
                 [used (sstats-difference (statistics) before)])
            (loop (+ k 1) (min (or cpu 1e12) (ms (sstats-cpu used))) (min (or real 1e12) (ms (sstats-real used)))
              value))))))

(define berlin (time-zone "Europe/Berlin"))

(define bytes (string->utf8 (calendar-text)))
(printf "~a bytes, ~a\n" (bytevector-length bytes) (scheme-version))

(define calendar (car (ical-read bytes)))

(measure "read" (lambda () (length (ical-read bytes)) ""))
(measure "write as read" (lambda () (bytevector-length (ical->bytevector calendar))))
(define (occurrences from to) (length (ical-occurrences calendar from to berlin)))
(measure "a day" (lambda () (occurrences (make-plain-date 2026 3 10) (make-plain-date 2026 3 11))))
(measure "a week" (lambda () (occurrences (make-plain-date 2026 3 9) (make-plain-date 2026 3 16))))
(measure "a month" (lambda () (occurrences (make-plain-date 2026 3 1) (make-plain-date 2026 4 1))))
(measure "a year" (lambda () (occurrences (make-plain-date 2026 1 1) (make-plain-date 2027 1 1))))
(measure "first 10 from a date"
  (lambda ()
    (let ([next (ical-occurrence-generator calendar (make-plain-date 2026 3 10) (make-plain-date 2100 1 1) berlin)])
      (do ([i 0 (+ i 1)]) ((= i 10)) (next))
      "")))
