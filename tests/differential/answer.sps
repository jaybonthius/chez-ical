;; The library's side of the comparison: reads requests on standard input and
;; answers each with one line.
(import (chezscheme) (datetime) (ical))

(define utc (time-zone "UTC"))

(define (pad n width)
  (let ([s (number->string n)])
    (string-append (make-string (max 0 (- width (string-length s))) #\0) s)))

(define (date-stamp year month day) (string-append (pad year 4) (pad month 2) (pad day 2)))

(define (stamp x)
  (cond
    [(plain-date? x) (date-stamp (plain-date-year x) (plain-date-month x) (plain-date-day x))]
    [(plain-date-time? x)
     (string-append (date-stamp (plain-date-time-year x) (plain-date-time-month x) (plain-date-time-day x))
       "T" (pad (plain-date-time-hour x) 2) (pad (plain-date-time-minute x) 2) (pad (plain-date-time-second x) 2))]
    [(instant? x) (string-append (stamp (zoned-date-time->plain-date-time (instant->zoned-date-time x utc))) "Z")]
    [(zoned-date-time? x) (stamp (zoned-date-time-instant x))]))

(define (split s separator)
  (let loop ([i (- (string-length s) 1)] [end (string-length s)] [parts '()])
    (cond
      [(< i 0) (cons (substring s 0 end) parts)]
      [(char=? (string-ref s i) separator) (loop (- i 1) i (cons (substring s (+ i 1) end) parts))]
      [else (loop (- i 1) end parts)])))

(define (parse-bound s)
  (make-plain-date (string->number (substring s 0 4)) (string->number (substring s 4 6))
    (string->number (substring s 6 8))))

(define (read-file path)
  (call-with-port (open-file-input-port path) get-bytevector-all))

(define (first-n next n)
  (let loop ([i 0] [out '()])
    (let ([o (and (< i n) (next))])
      (if o (loop (+ i 1) (cons o out)) (reverse out)))))

;; (rule dtstart-line rrule from to limit): the starts of the instances.
(define (rule-answer start rule from to limit)
  (let* ([cal (car (ical-read (string-append "BEGIN:VCALENDAR\r\nBEGIN:VEVENT\r\n" start "\r\nRRULE:" rule
                                 "\r\nEND:VEVENT\r\nEND:VCALENDAR\r\n")))]
         [problems (ical-problems cal)])
    (if (pair? problems)
        (format "unreadable: ~a" (ical-problem-message (car problems)))
        (format "~{~a~^ ~}"
          (map (lambda (o) (stamp (ical-occurrence-start o)))
            (first-n (ical-occurrence-generator cal (parse-bound from) (parse-bound to) utc) (string->number limit)))))))

;; (file path from to): every instance as start/end/summary.
(define (file-answer path from to)
  (format "~{~a~^ ~}"
    (map (lambda (o)
           (format "~a/~a/~a" (stamp (ical-occurrence-start o)) (stamp (ical-occurrence-end o))
             (ical-value (ical-occurrence-component o) "SUMMARY" "")))
      (ical-occurrences (ical-read (read-file path)) (parse-bound from) (parse-bound to) utc))))

(define (quoted s)
  (let-values ([(port extract) (open-string-output-port)])
    (string-for-each
      (lambda (c)
        (if (or (memv c '(#\| #\\ #\;)) (< (char->integer c) 32))
            (fprintf port "\\~x;" (char->integer c))
            (put-char port c)))
      s)
    (extract)))

(define (span-seconds-total s)
  (+ (* 604800 (span-weeks s)) (* 86400 (span-days s)) (* 3600 (span-hours s)) (* 60 (span-minutes s))
     (span-seconds s)))

(define (describe value)
  (cond
    [(string? value) (quoted value)]
    [(or (plain-date? value) (plain-date-time? value) (instant? value)) (stamp value)]
    [(span? value) (format "~as" (span-seconds-total value))]
    [(ical-period? value) (format "~a/~a" (describe (ical-period-start value)) (describe (ical-period-end value)))]
    [(ical-recur? value)
     (format "~a ~a ~a ~a ~a" (ical-recur-frequency value) (ical-recur-interval value) (ical-recur-count value)
       (cond [(ical-recur-until value) => stamp] [else #f])
       (list (ical-recur-by-second value) (ical-recur-by-minute value) (ical-recur-by-hour value)
         (map (lambda (d) (list (car d) (cdr d))) (ical-recur-by-day value)) (ical-recur-by-month-day value)
         (ical-recur-by-year-day value) (ical-recur-by-week-number value) (ical-recur-by-month value)
         (ical-recur-by-set-position value) (ical-recur-week-start value)))]
    [(list? value) (format "~{~a~^,~}" (map describe value))]
    [else (format "~a" value)]))

;; (properties path): each property of each component as
;; component|name|parameters|value.
(define (properties-answer path)
  (let ([out '()])
    (let walk ([components (ical-read (read-file path))])
      (for-each
        (lambda (c)
          (for-each
            (lambda (p)
              (set! out
                (cons (format "~a|~a|~{~a~^;~}|~a" (ical-component-name c) (ical-property-name p)
                        (list-sort string<?
                          (map (lambda (param) (format "~a=~{~a~^,~}" (car param) (map quoted (cdr param))))
                            (remp (lambda (param) (string=? (car param) "VALUE")) (ical-property-params p))))
                        (describe (ical-property-value p)))
                  out)))
            (ical-component-properties c))
          (walk (ical-component-components c)))
        components))
    (format "~{~a~^\t~}" (reverse out))))

;; (rewrite path out): reads path and writes it to out.
(define (rewrite-answer path out)
  (call-with-port (open-file-output-port out (file-options no-fail))
    (lambda (port) (ical-write (ical-read (read-file path)) port)))
  "ok")

(let loop ()
  (let ([line (get-line (current-input-port))])
    (unless (eof-object? line)
      (let ([request (split line #\tab)])
        (display
          (guard (c [#t (format "error: ~a" (call-with-string-output-port (lambda (p) (display-condition c p))))])
            (apply (case (car request)
                     [("rule") rule-answer]
                     [("file") file-answer]
                     [("properties") properties-answer]
                     [("rewrite") rewrite-answer])
              (cdr request))))
        (newline)
        (flush-output-port (current-output-port)))
      (loop))))
