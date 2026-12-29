#!chezscheme
;; A TZID's zone, from the system database or from a VTIMEZONE, and writing a
;; VTIMEZONE for a database zone. A file-defined zone keeps a cache, so one
;; zone record belongs to one thread.
(library (ical zone)
  (export find-zone database-zone zone-wall->seconds zone-offset zone-zoned zone-name
    wall->seconds-in seconds->wall-in ical-vtimezone)
  (import (chezscheme) (datetime) (ical data) (ical values) (ical civil) (ical rule))

  ;; Tz is a chez-datetime zone, or #f for a zone the file defines.
  (define-record-type zone
    (sealed #t)
    (fields name tz observances cache))

  (define-record-type observance
    (sealed #t)
    (fields from to start rule rdates until))

  (define (database-zone tz)
    (make-zone (time-zone-name tz) tz '() #f))

  (define (utc-seconds-year seconds)
    (let-values ([(y m d) (civil-from-days (fxdiv seconds 86400))]) y))

  (define (january year) (fx* 86400 (days-from-civil year 1 1)))

  ;; Names that are files in the zone directory without naming a place.
  (define (place-name? name)
    (and (fx> (string-length name) 0)
         (not (memv (string-ref name 0) '(#\+ #\-)))
         (not (member (string-downcase name) '("localtime" "posixrules" "factory")))))

  (define (lookup name)
    (and (place-name? name)
         (guard (c [(or (datetime-error? c) (i/o-error? c)) #f])
           (time-zone name))))

  ;; "/mozilla.org/20070129_1/America/New_York" ends in a database name.
  (define (suffix-zone tzid)
    (and (fx> (string-length tzid) 0) (char=? (string-ref tzid 0) #\/)
         (let ([slashes (let loop ([i (fx- (string-length tzid) 1)] [found '()])
                          (if (fx< i 0)
                              (reverse found)
                              (loop (fx- i 1) (if (char=? (string-ref tzid i) #\/) (cons i found) found))))])
           ;; Slashes are listed from the last one back.
           (define (suffix parts)
             (and (fx>= (length slashes) parts)
                  (lookup (substring tzid (fx+ (list-ref slashes (fx- parts 1)) 1) (string-length tzid)))))
           (or (suffix 3) (suffix 2)))))

  (define (definition calendar tzid)
    (find (lambda (c)
            (and (string=? (ical-component-name c) "VTIMEZONE")
                 (exists (lambda (p)
                           (and (string=? (ical-property-name p) "TZID")
                                (string? (ical-property-value p))
                                (string-ci=? (ical-property-value p) tzid)))
                   (ical-component-properties c))))
      (ical-component-components calendar)))

  (define (value component name)
    (let ([p (find (lambda (p) (string=? (ical-property-name p) name)) (ical-component-properties component))])
      (and p (ical-property-value p))))

  (define (local-wall x)
    (cond
      [(plain-date-time? x) (date-time->wall x)]
      [(plain-date? x) (fx* 86400 (date->days x))]
      [else #f]))

  (define (parse-observance component)
    (let ([start (local-wall (value component "DTSTART"))]
          [from (value component "TZOFFSETFROM")]
          [to (value component "TZOFFSETTO")])
      (and start (fixnum? from) (fixnum? to)
           (let* ([rule (value component "RRULE")]
                  ;; Every producer's onsets are yearly; another frequency
                  ;; could make billions of them.
                  [rule (and (ical-recur? rule) (eq? (ical-recur-frequency rule) 'yearly) rule)]
                  [until (and rule (ical-recur-until rule))])
             (make-observance from to start rule
               (fold-left
                 (lambda (out p)
                   (if (and (string=? (ical-property-name p) "RDATE") (list? (ical-property-value p)))
                       (fold-left (lambda (out v)
                                    (let ([w (local-wall (if (ical-period? v) (ical-period-start v) v))])
                                      (if w (cons w out) out)))
                         out (ical-property-value p))
                       out))
                 '() (ical-component-properties component))
               (cond
                 [(not until) #f]
                 [(instant? until) (fx+ (instant-seconds until) from)]
                 [(plain-date? until) (fx+ (local-wall until) 86399)]
                 [else (local-wall until)]))))))

  (define (file-zone tzid component)
    (let ([observances
            (fold-left (lambda (out c)
                         (let ([o (and (member (ical-component-name c) '("STANDARD" "DAYLIGHT"))
                                       (parse-observance c))])
                           (if o (cons o out) out)))
              '() (ical-component-components component))])
      (and (pair? observances) (make-zone tzid #f observances (make-eqv-hashtable)))))

  ;; The zone of a TZID in calendar, or #f: the database's for a name it
  ;; knows, else the calendar's definition.
  (define (find-zone calendar tzid)
    (cond
      [(lookup tzid) => database-zone]
      [(and calendar (definition calendar tzid)) => (lambda (c) (file-zone tzid c))]
      [(suffix-zone tzid) => database-zone]
      [else #f]))

  ;; The wall times of an observance's rule from low to before high.
  (define (rule-onsets o low high)
    (let ([rule (observance-rule o)])
      (if (not rule)
          '()
          (let ([next (rule-stream rule (observance-start o) #f low high (observance-until o))])
            (let loop ([out '()])
              (let ([w (next)])
                (if w (loop (cons w out)) out)))))))

  (define (given-onsets o)
    (cons (observance-start o) (observance-rdates o)))

  ;; The latest onset before the wall time bound, or #f, searching back
  ;; from it in widening runs of years.
  (define (last-onset-before o bound)
    (let* ([until (observance-until o)]
           [high (if until (fxmin bound (fx+ until 1)) bound)]
           [first-year (utc-seconds-year (observance-start o))]
           [by-rule
             (and (observance-rule o)
                  (fx> high (observance-start o))
                  (let ([high-year (utc-seconds-year (fx- high 1))])
                    (let search ([span 2])
                      (let* ([low-year (fxmax first-year (fx- high-year span))]
                             [found (rule-onsets o (january low-year) high)])
                        (cond
                          [(pair? found) (apply fxmax found)]
                          [(fx= low-year first-year) #f]
                          [else (search (fx* span 8))])))))])
      (fold-left (lambda (best w) (if (and (fx< w bound) (or (not best) (fx> w best))) w best))
        by-rule (given-onsets o))))

  ;; The onsets that decide offsets in year, as (instant . observance) in
  ;; order: those from the year before to the year after, and each
  ;; observance's last one before them.
  (define (transitions zone year)
    (or (hashtable-ref (zone-cache zone) year #f)
        (let* ([low (january (fx- year 1))]
               [high (january (fx+ year 2))]
               [found
                 (fold-left
                   (lambda (out o)
                     (define (add out w) (cons (cons (fx- w (observance-from o)) o) out))
                     (let* ([out (fold-left add out (rule-onsets o low high))]
                            [out (fold-left (lambda (out w) (if (and (fx>= w low) (fx< w high)) (add out w) out))
                                   out (given-onsets o))]
                            [earlier (last-onset-before o low)])
                       (if earlier (add out earlier) out)))
                   '() (zone-observances zone))]
               [sorted (list->vector (list-sort (lambda (a b) (fx< (car a) (car b))) found))])
          (hashtable-set! (zone-cache zone) year sorted)
          sorted)))

  ;; Before the first onset the offset is the one the earliest observance
  ;; leaves.
  (define (initial-offset zone)
    (observance-from
      (fold-left (lambda (best o)
                   (if (fx< (fx- (observance-start o) (observance-from o))
                            (fx- (observance-start best) (observance-from best)))
                       o
                       best))
        (car (zone-observances zone)) (zone-observances zone))))

  (define (zone-offset zone seconds)
    (if (zone-tz zone)
        (time-zone-offset (zone-tz zone) (make-instant seconds 0))
        (let ([v (transitions zone (utc-seconds-year seconds))])
          (let search ([low 0] [high (vector-length v)])
            (cond
              [(fx< low high)
               (let ([middle (fxquotient (fx+ low high) 2)])
                 (if (fx<= (car (vector-ref v middle)) seconds)
                     (search (fx+ middle 1) high)
                     (search low middle)))]
              [(fx= low 0) (initial-offset zone)]
              [else (observance-to (cdr (vector-ref v (fx- low 1))))])))))

  ;; A local time in a gap takes the offset before it, and one in a fold is
  ;; its first occurrence (RFC 5545 section 3.3.5).
  (define (zone-wall->seconds zone wall)
    (if (zone-tz zone)
        (instant-seconds
          (zoned-date-time-instant (plain-date-time->zoned-date-time (wall->date-time wall) (zone-tz zone))))
        (let* ([earlier (zone-offset zone (fx- wall 172800))]
               [transitions (transitions zone (utc-seconds-year wall))])
          (define (gap)
            (let loop ([i 0])
              (and (fx< i (vector-length transitions))
                   (let* ([at (car (vector-ref transitions i))]
                          [to (observance-to (cdr (vector-ref transitions i)))]
                          [from (and (fx< (fxabs (fx- at wall)) 259200) (zone-offset zone (fx- at 1)))])
                     (if (and from (fx<= (fx+ at from) wall) (fx< wall (fx+ at to)))
                         (fx- wall from)
                         (loop (fx+ i 1)))))))
          (define (occurs? offset) (fx= (zone-offset zone (fx- wall offset)) offset))
          (or (gap)
              (let* ([later (zone-offset zone (fx+ wall 172800))]
                     [valid (filter occurs?
                              (cons* earlier later
                                (let loop ([i (fx- (vector-length transitions) 1)] [out '()])
                                  (cond
                                    [(fx< i 0) out]
                                    [(fx< (fxabs (fx- (car (vector-ref transitions i)) wall)) 259200)
                                     (loop (fx- i 1) (cons (observance-to (cdr (vector-ref transitions i))) out))]
                                    [else (loop (fx- i 1) out)]))))])
                (fx- wall (if (null? valid) earlier (apply fxmax valid))))))))

  ;; The instant in zone as a zoned date-time; a file-defined zone has the
  ;; fixed offset it has then.
  (define (zone-zoned zone seconds)
    (instant->zoned-date-time (make-instant seconds 0)
      (or (zone-tz zone) (fixed-time-zone (zone-offset zone seconds)))))

  ;; The same with a chez-datetime zone, for the viewer's.
  (define (wall->seconds-in tz wall)
    (instant-seconds (zoned-date-time-instant (plain-date-time->zoned-date-time (wall->date-time wall) tz))))

  (define (seconds->wall-in tz seconds)
    (fx+ seconds (time-zone-offset tz (make-instant seconds 0))))

  ;; Writing.

  ;; Each change of offset in [low, high) as (wall before after name), wall
  ;; being local time in the offset before.
  (define (changes tz low high)
    (let loop ([at (make-instant low 0)] [out '()])
      (let ([next (time-zone-next-transition tz at)])
        (if (and next (< (instant-seconds next) high))
            (let* ([t (instant-seconds next)]
                   [before (time-zone-offset tz (make-instant (- t 1) 0))])
              (loop next
                (cons (list (fx+ t before) before (time-zone-offset tz next) (time-zone-abbreviation tz next))
                  out)))
            (reverse out)))))

  ;; The year, month, time of day, week of the month from 1 and whether the
  ;; day is in the month's last seven.
  (define (describe wall)
    (let-values ([(y m d) (civil-from-days (fxdiv wall 86400))])
      (values y m (fxmod wall 86400) (fx+ (fxquotient (fx- d 1) 7) 1) (fx> (fx+ d 7) (days-in-month y m)))))

  ;; The longest run at the head of walls that one yearly rule gives:
  ;; consecutive years, the same month, weekday and time, and the same week
  ;; of the month or always the last. Returns its length and the BYDAY
  ;; ordinal.
  (define (yearly-run walls)
    (let-values ([(year month clock week last?) (describe (car walls))])
      (let loop ([rest (cdr walls)] [n 1] [year year] [week? #t] [last-week? last?])
        (define (stop) (values n (if last-week? -1 week)))
        (if (null? rest)
            (stop)
            (let-values ([(y m c w l?) (describe (car rest))])
              (let ([week? (and week? (fx= w week))] [last-week? (and last-week? l?)])
                (if (and (fx= y (fx+ year 1)) (fx= m month) (fx= c clock)
                         (fx= (weekday-from-days (fxdiv (car rest) 86400))
                              (weekday-from-days (fxdiv (car walls) 86400)))
                         (or week? last-week?))
                    (loop (cdr rest) (fx+ n 1) y week? last-week?)
                    (stop))))))))

  (define (observance-component before after name walls rule-ordinal)
    (let ([start (car walls)])
      (make-ical-component (if (> after before) "DAYLIGHT" "STANDARD")
        (append
          (list (make-ical-property "DTSTART" (wall->date-time start))
                (make-ical-property "TZOFFSETFROM" before)
                (make-ical-property "TZOFFSETTO" after)
                (make-ical-property "TZNAME" name))
          (cond
            [rule-ordinal
             (let-values ([(y month d) (civil-from-days (fxdiv start 86400))])
               (list (make-ical-property "RRULE"
                       (make-ical-recur
                         `((frequency . yearly)
                           (by-month . (,month))
                           (by-day . ((,rule-ordinal . ,(weekday-from-days (fxdiv start 86400)))))
                           (until . ,(make-instant (- (car (reverse walls)) before) 0)))))))]
            [(pair? (cdr walls))
             (list (make-ical-property "RDATE" (map wall->date-time (cdr walls))))]
            [else '()]))
        '())))

  ;; The observances of one (before after name) group: a rule for each run
  ;; of three years or more, and the other onsets in one with RDATE.
  (define (group-observances before after name walls)
    (let loop ([walls walls] [rest '()] [out '()])
      (if (null? walls)
          (if (null? rest)
              (reverse out)
              (reverse (cons (observance-component before after name (reverse rest) #f) out)))
          (let-values ([(n ordinal) (yearly-run walls)])
            (if (fx>= n 3)
                (loop (list-tail walls n) rest
                  (cons (observance-component before after name (list-head walls n) ordinal) out))
                (loop (cdr walls) (cons (car walls) rest) out))))))

  ;; A VTIMEZONE that gives tz's offsets from the start of from-year to the
  ;; end of to-year.
  (define (ical-vtimezone tz from-year to-year)
    (define who 'ical-vtimezone)
    (unless (and (time-zone? tz) (time-zone-name tz))
      (assertion-violationf who "~s is not a named time zone" tz))
    (unless (and (fixnum? from-year) (fixnum? to-year) (fx<= 1 from-year to-year 9998))
      (assertion-violationf who "~s to ~s is not a span of years from 1 to 9998" from-year to-year))
    (let* ([low (wall->seconds-in tz (january from-year))]
           [offset (time-zone-offset tz (make-instant low 0))]
           [found (changes tz low (january (fx+ to-year 1)))]
           [groups (make-hashtable equal-hash equal?)]
           [keys (fold-left (lambda (keys change)
                              (let* ([key (cdr change)] [walls (hashtable-ref groups key #f)])
                                (hashtable-set! groups key (cons (car change) (or walls '())))
                                (if walls keys (cons key keys))))
                   '() found)])
      (make-ical-component "VTIMEZONE"
        (list (make-ical-property "TZID" (time-zone-name tz)))
        (cons
          (observance-component offset offset (time-zone-abbreviation tz (make-instant low 0))
            (list (january from-year)) #f)
          (fold-left (lambda (out key)
                       (append (group-observances (car key) (cadr key) (caddr key)
                                 (reverse (hashtable-ref groups key '())))
                         out))
            '() keys))))))
