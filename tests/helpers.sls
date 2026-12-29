#!chezscheme
(library (helpers)
  (export lines calendar event occurrence-strings starts time-string utc berlin new-york)
  (import (chezscheme) (datetime) (ical))

  (define utc (time-zone "UTC"))
  (define berlin (time-zone "Europe/Berlin"))
  (define new-york (time-zone "America/New_York"))

  ;; CRLF-terminated content lines as one string.
  (define (lines . items)
    (apply string-append (map (lambda (s) (string-append s "\r\n")) items)))

  ;; A calendar holding the given content lines.
  (define (calendar . items)
    (car (ical-read (apply lines "BEGIN:VCALENDAR" (append items (list "END:VCALENDAR"))))))

  (define (event . items)
    (apply calendar "BEGIN:VEVENT" "UID:event@example.com" (append items (list "END:VEVENT"))))

  (define (time-string x)
    (cond
      [(plain-date? x) (plain-date->iso8601 x)]
      [(plain-date-time? x) (substring (plain-date-time->iso8601 x) 0 16)]
      [(zoned-date-time? x)
       (let* ([local (substring (plain-date-time->iso8601 (zoned-date-time->plain-date-time x)) 0 16)]
              [offset (zoned-date-time-offset x)]
              [minutes (quotient (abs offset) 60)])
         (format "~a~a~2,'0d~2,'0d" local (if (< offset 0) "-" "+") (quotient minutes 60) (remainder minutes 60)))]
      [else x]))

  (define (occurrence-strings occurrences)
    (map (lambda (o)
           (string-append (time-string (ical-occurrence-start o)) " " (time-string (ical-occurrence-end o))))
      occurrences))

  ;; The starts of the event's instances from from to to, as local times.
  (define (starts cal from to zone)
    (map (lambda (o) (time-string (ical-occurrence-start o)))
      (ical-occurrences cal from to zone))))
