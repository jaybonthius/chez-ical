#!chezscheme
;; A component's times in the terms its series is computed in: a point is a
;; wall time with the zone that gives it, and an id is what RECURRENCE-ID and
;; EXDATE are matched on.
(library (ical series)
  (export make-zones zone-of
    make-point point? point-kind point-wall point-zone point-tzid point-seconds point-id point-series-wall
    property-point value-point point-value point-time
    component-property component-value component-all
    component-start component-end-spec instance-end rule-values rule-walls
    spec-reach utc-zone)
  (import (chezscheme) (datetime) (ical data) (ical values) (ical civil) (ical rule) (ical zone))

  (define (component-property component name)
    (find (lambda (p) (string=? (ical-property-name p) name)) (ical-component-properties component)))

  (define (component-value component name)
    (let ([p (component-property component name)])
      (and p (ical-property-value p))))

  (define (component-all component name)
    (filter (lambda (p) (string=? (ical-property-name p) name)) (ical-component-properties component)))

  (define utc-zone (database-zone (time-zone "UTC")))

  ;; The TZID lookups of one calendar, each done once.
  (define (make-zones calendar)
    (cons calendar (make-hashtable string-hash string=?)))

  (define (zone-of zones tzid)
    (let ([known (hashtable-ref (cdr zones) tzid 'unknown)])
      (if (eq? known 'unknown)
          (let ([zone (find-zone (car zones) tzid)])
            (hashtable-set! (cdr zones) tzid zone)
            zone)
          known)))

  ;; Kind is date, floating or zoned. Zone is #f unless zoned, and tzid is
  ;; the TZID as written, also when it names no known zone.
  (define-record-type point
    (sealed #t)
    (fields kind wall zone tzid))

  ;; The value of one DATE or DATE-TIME with its property's TZID.
  (define (value-point zones value tzid)
    (cond
      [(plain-date? value) (make-point 'date (fx* 86400 (date->days value)) #f #f)]
      [(instant? value) (make-point 'zoned (instant-seconds value) utc-zone #f)]
      [(plain-date-time? value)
       (let ([zone (and tzid (zone-of zones tzid))])
         (make-point (if zone 'zoned 'floating) (date-time->wall value) zone tzid))]
      [else #f]))

  ;; The point of a single-valued date property, or #f.
  (define (property-point zones property)
    (and property
         (value-point zones (ical-property-value property)
           (property-param (ical-property-params property) "TZID"))))

  (define (utc? zone) (eq? zone utc-zone))

  ;; Seconds since the epoch; a date and a floating time take place in the
  ;; viewer's zone.
  (define (point-seconds point viewer)
    (cond
      [(not (eq? (point-kind point) 'zoned)) (wall->seconds-in viewer (point-wall point))]
      [(utc? (point-zone point)) (point-wall point)]
      [else (zone-wall->seconds (point-zone point) (point-wall point))]))

  (define (zoned-seconds point)
    (if (utc? (point-zone point))
        (point-wall point)
        (zone-wall->seconds (point-zone point) (point-wall point))))

  ;; The wall time of point as a series starting at start counts it.
  (define (point-series-wall start point)
    (case (point-kind start)
      [(date) (fx* 86400 (fxdiv (point-wall point) 86400))]
      [(floating) (point-wall point)]
      [else
       (case (point-kind point)
         [(zoned)
          (if (or (eq? (point-zone point) (point-zone start))
                  (and (point-tzid point) (equal? (point-tzid point) (point-tzid start))))
              (point-wall point)
              (let ([s (zoned-seconds point)])
                (if (utc? (point-zone start)) s (fx+ s (zone-offset (point-zone start) s)))))]
         [(date) (fx+ (point-wall point) (fxmod (point-wall start) 86400))]
         [else (point-wall point)])]))

  ;; Dates and floating times are matched on the wall time, zoned ones on the
  ;; instant.
  (define (point-id start point)
    (case (point-kind start)
      [(date floating) (point-series-wall start point)]
      [else
       (if (eq? (point-kind point) 'zoned)
           (zoned-seconds point)
           (let ([wall (point-series-wall start point)])
             (if (utc? (point-zone start)) wall (zone-wall->seconds (point-zone start) wall))))]))

  ;; A wall time of start's series as a property value of start's form.
  (define (point-value start wall)
    (case (point-kind start)
      [(date) (days->date (fxdiv wall 86400))]
      [else (if (utc? (point-zone start)) (make-instant wall 0) (wall->date-time wall))]))

  ;; What a point is to a reader: a plain date, a plain date-time when
  ;; floating, else a zoned date-time. Seconds is the point's instant.
  (define (point-time point seconds)
    (case (point-kind point)
      [(date) (days->date (fxdiv (point-wall point) 86400))]
      [(floating) (wall->date-time (point-wall point))]
      [else (zone-zoned (point-zone point) seconds)]))

  (define (component-start zones component)
    (property-point zones (component-property component "DTSTART")))

  ;; How long an instance of component lasts, from its start point:
  ;; (exact seconds zone), with the zone the end is shown in, or (nominal
  ;; days seconds). A VTODO with only DUE has its start there.
  (define (component-end-spec zones component start)
    (let* ([name (ical-component-name component)]
           [end (property-point zones (component-property component (if (string=? name "VTODO") "DUE" "DTEND")))]
           [duration (component-value component "DURATION")]
           [date? (eq? (point-kind start) 'date)])
      (define (days-only spec) (if (and date? (fx<= (cadr spec) 0)) '(nominal 1 0) spec))
      (cond
        [(and end date?)
         (days-only (list 'nominal (fx- (fxdiv (point-wall end) 86400) (fxdiv (point-wall start) 86400)) 0))]
        [(and end (eq? (point-kind start) 'floating))
         (list 'exact (fxmax 0 (fx- (point-wall end) (point-wall start))) #f)]
        [end
         (let* ([zone (if (eq? (point-kind end) 'zoned) (point-zone end) (point-zone start))]
                [end-seconds (if (eq? (point-kind end) 'zoned)
                                 (zoned-seconds end)
                                 (zone-wall->seconds (point-zone start) (point-wall end)))])
           (list 'exact (fxmax 0 (fx- end-seconds (zoned-seconds start))) zone))]
        [(span? duration)
         (let ([days (fx+ (fx* 7 (span-weeks duration)) (span-days duration))]
               [seconds (fx+ (fx* 3600 (span-hours duration))
                             (fx+ (fx* 60 (span-minutes duration)) (span-seconds duration)))])
           (cond
             [(or (fx< days 0) (fx< seconds 0)) '(nominal 0 0)]
             [date? (days-only (list 'nominal (fx+ days (fxdiv (fx+ seconds 86399) 86400)) 0))]
             [else (list 'nominal days seconds)]))]
        [(and date? (not (string=? name "VTODO"))) '(nominal 1 0)]
        [else '(nominal 0 0)])))

  ;; The end of the instance starting at start and at seconds: its point and
  ;; its instant.
  (define (instance-end spec start seconds viewer)
    (define (at wall zone)
      (make-point (point-kind start) wall zone (point-tzid start)))
    (case (car spec)
      [(exact)
       (let ([length (cadr spec)])
         (if (eq? (point-kind start) 'zoned)
             (let* ([zone (or (caddr spec) (point-zone start))]
                    [end (fx+ seconds length)])
               (values (at (fx+ end (if (utc? zone) 0 (zone-offset zone end))) zone) end))
             (let ([end (at (fx+ (point-wall start) length) #f)])
               (values end (point-seconds end viewer)))))]
      [else
       (let* ([days (cadr spec)]
              [time (caddr spec)]
              [wall (fx+ (point-wall start) (fx* 86400 days))]
              [end (at wall (point-zone start))])
         (case (point-kind start)
           [(date) (values end (point-seconds end viewer))]
           [(floating) (let ([end (at (fx+ wall time) #f)]) (values end (point-seconds end viewer)))]
           [else
            (let* ([end (fx+ (if (fx= days 0) seconds (point-seconds end viewer)) time)]
                   [zone (point-zone start)])
              (values (at (fx+ end (if (utc? zone) 0 (zone-offset zone end))) zone) end))]))]))

  ;; At least as long as any instance of spec, in seconds.
  (define (spec-reach spec)
    (if (eq? (car spec) 'exact)
        (cadr spec)
        (fx+ (fx* 86400 (fx+ (cadr spec) 1)) (caddr spec))))

  ;; The rules of component that can be expanded from start.
  (define (rule-values component start)
    (fold-right
      (lambda (p out)
        (let ([rule (ical-property-value p)])
          (cond
            [(not (ical-recur? rule)) out]
            [(assoc "RSCALE" (ical-recur-other rule))
             (raise-unsupported 'ical-occurrences "a calendar scale other than the Gregorian" (ical-recur-other rule))]
            [(and (eq? (point-kind start) 'date) (memq (ical-recur-frequency rule) '(secondly minutely hourly)))
             out]
            [else (cons rule out)])))
      '()
      (component-all component "RRULE")))

  ;; A procedure that returns the walls of rule's instances in [low, high)
  ;; that UNTIL allows, in order, then #f.
  (define (rule-walls rule start low high)
    (let* ([until (ical-recur-until rule)]
           [kind (point-kind start)]
           ;; A zoned start's UNTIL is an instant, and the walls near it are
           ;; not in the order of their instants.
           [last-seconds (and (instant? until) (eq? kind 'zoned) (instant-seconds until))]
           [until-wall
             (cond
               [(not until) #f]
               [(eq? kind 'date)
                (fx* 86400 (cond
                             [(plain-date? until) (date->days until)]
                             [(instant? until) (fxdiv (instant-seconds until) 86400)]
                             [else (fxdiv (date-time->wall until) 86400)]))]
               [(plain-date? until) (fx+ (fx* 86400 (date->days until)) 86399)]
               [last-seconds
                (let ([zone (point-zone start)])
                  (if (utc? zone)
                      last-seconds
                      (fx+ last-seconds (fx+ (zone-offset zone last-seconds) 86400))))]
               [(instant? until) (instant-seconds until)]
               [else (date-time->wall until)])]
           [next (rule-stream rule (point-wall start) (eq? kind 'date) low high until-wall)])
      (if (and last-seconds (not (utc? (point-zone start))))
          (lambda ()
            (let loop ()
              (let ([wall (next)])
                (if (and wall
                         (not (fx= wall (point-wall start)))
                         (fx> wall (fx- until-wall 172800))
                         (fx> (zone-wall->seconds (point-zone start) wall) last-seconds))
                    (loop)
                    wall))))
          next))))
