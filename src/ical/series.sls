#!chezscheme
(library (ical series)
  (export make-zones zone-of
    make-point point? point-kind point-wall point-zone point-tzid point-seconds point-id point-series-wall
    property-point value-point point-value point-time
    component-all component-start
    component-end-spec period-spec end-spec-exact? end-spec-days end-spec-seconds nominal-spec exact-spec
    instance-end rule-values rule-walls spec-reach utc-zone exclusions excluded?
    this-and-future? check-calendar-scale)
  (import (chezscheme) (datetime) (ical data) (ical values) (ical civil) (ical rule) (ical zone))

  (define (component-all component name)
    (filter (lambda (p) (string=? (ical-property-name p) name)) (ical-component-properties component)))

  (define utc-zone (database-zone (time-zone "UTC")))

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

  (define (value-point zones value tzid)
    (cond
      [(plain-date? value) (make-point 'date (fx* 86400 (date->days value)) #f #f)]
      [(instant? value) (make-point 'zoned (instant-seconds value) utc-zone #f)]
      [(plain-date-time? value)
       (let ([zone (and tzid (zone-of zones tzid))])
         (make-point (if zone 'zoned 'floating) (date-time->wall value) zone tzid))]
      [else #f]))

  (define (property-point zones property)
    (and property
         (value-point zones (ical-property-value property)
           (property-param (ical-property-params property) "TZID"))))

  (define (utc? zone) (eq? zone utc-zone))

  ;; RFC 5545 gives a floating time and a date to the zone of whoever reads it.
  (define (point-seconds point viewer)
    (cond
      [(not (eq? (point-kind point) 'zoned)) (wall->seconds-in viewer (point-wall point))]
      [(utc? (point-zone point)) (point-wall point)]
      [else (zone-wall->seconds (point-zone point) (point-wall point))]))

  (define (zoned-seconds point)
    (if (utc? (point-zone point))
        (point-wall point)
        (zone-wall->seconds (point-zone point) (point-wall point))))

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

  (define (point-id start point)
    (case (point-kind start)
      [(date floating) (point-series-wall start point)]
      [else
       (if (eq? (point-kind point) 'zoned)
           (zoned-seconds point)
           (let ([wall (point-series-wall start point)])
             (if (utc? (point-zone start)) wall (zone-wall->seconds (point-zone start) wall))))]))

  (define (point-value start wall)
    (case (point-kind start)
      [(date) (days->date (fxdiv wall 86400))]
      [else (if (utc? (point-zone start)) (make-instant wall 0) (wall->date-time wall))]))

  (define (point-time point seconds)
    (case (point-kind point)
      [(date) (days->date (fxdiv (point-wall point) 86400))]
      [(floating) (wall->date-time (point-wall point))]
      [else (zone-zoned (point-zone point) seconds)]))

  (define (component-start zones component)
    (property-point zones (component-property component "DTSTART")))

  ;; An exact length is kept in seconds and shown in zone, or in the start's
  ;; when zone is #f. A nominal one moves the date by days first, then by
  ;; seconds, so that its exact length depends on the start (section 3.8.5.3).
  (define-record-type end-spec
    (sealed #t)
    (fields exact? days seconds zone))

  (define (nominal-spec days seconds) (make-end-spec #f days seconds #f))

  (define (exact-spec seconds zone) (make-end-spec #t 0 seconds zone))

  (define (component-end-spec zones component start)
    (let* ([name (ical-component-name component)]
           [end (property-point zones (component-property component (if (string=? name "VTODO") "DUE" "DTEND")))]
           [duration (component-value component "DURATION")]
           [date? (eq? (point-kind start) 'date)])
      (define (whole-days days) (nominal-spec (if (and date? (fx<= days 0)) 1 days) 0))
      (cond
        [(and end date?)
         (whole-days (fx- (fxdiv (point-wall end) 86400) (fxdiv (point-wall start) 86400)))]
        [(and end (eq? (point-kind start) 'floating))
         (exact-spec (fxmax 0 (fx- (point-wall end) (point-wall start))) #f)]
        [end
         (let ([zone (if (eq? (point-kind end) 'zoned) (point-zone end) (point-zone start))]
               [end-seconds (if (eq? (point-kind end) 'zoned)
                                (zoned-seconds end)
                                (zone-wall->seconds (point-zone start) (point-wall end)))])
           (exact-spec (fxmax 0 (fx- end-seconds (zoned-seconds start))) zone))]
        [(span? duration)
         (let ([days (fx+ (fx* 7 (span-weeks duration)) (span-days duration))]
               [seconds (fx+ (fx* 3600 (span-hours duration))
                             (fx+ (fx* 60 (span-minutes duration)) (span-seconds duration)))])
           (cond
             [(or (fx< days 0) (fx< seconds 0)) (nominal-spec 0 0)]
             [date? (whole-days (fx+ days (fxdiv (fx+ seconds 86399) 86400)))]
             [else (nominal-spec days seconds)]))]
        [date? (nominal-spec 1 0)]
        [else (nominal-spec 0 0)])))

  (define (instance-end spec start seconds viewer)
    (define (at wall zone)
      (make-point (point-kind start) wall zone (point-tzid start)))
    (define (in-zone zone end)
      (values (at (fx+ end (if (utc? zone) 0 (zone-offset zone end))) zone) end))
    (define (local wall)
      (let ([end (at wall #f)])
        (values end (point-seconds end viewer))))
    (if (end-spec-exact? spec)
        (if (eq? (point-kind start) 'zoned)
            (in-zone (or (end-spec-zone spec) (point-zone start)) (fx+ seconds (end-spec-seconds spec)))
            (local (fx+ (point-wall start) (end-spec-seconds spec))))
        (let* ([days (end-spec-days spec)]
               [wall (fx+ (point-wall start) (fx* 86400 days))]
               [end (at wall (point-zone start))])
          (case (point-kind start)
            [(date) (values end (point-seconds end viewer))]
            [(floating) (local (fx+ wall (end-spec-seconds spec)))]
            [else
             (in-zone (point-zone start)
               (fx+ (if (fx= days 0) seconds (point-seconds end viewer)) (end-spec-seconds spec)))]))))

  (define (period-spec zones period tzid start)
    (let ([end (ical-period-end period)])
      (if (span? end)
          (nominal-spec (fx+ (fx* 7 (span-weeks end)) (span-days end))
            (fx+ (fx* 3600 (span-hours end)) (fx+ (fx* 60 (span-minutes end)) (span-seconds end))))
          (let ([end (value-point zones end tzid)])
            (exact-spec
              (fxmax 0 (if (eq? (point-kind start) 'zoned)
                           (fx- (point-id start end) (point-id start start))
                           (fx- (point-wall end) (point-wall start))))
              #f)))))

  ;; An upper bound, so that no instance reaching into a span is skipped.
  (define (spec-reach spec)
    (if (end-spec-exact? spec)
        (end-spec-seconds spec)
        ;; A clock change can lengthen days on the calendar by up to a day.
        (fx+ (fx* 86400 (if (fx= (end-spec-days spec) 0) 0 (fx+ (end-spec-days spec) 1)))
             (end-spec-seconds spec))))

  (define (this-and-future? component)
    (let ([p (component-property component "RECURRENCE-ID")])
      (and p
           (let ([range (property-param (ical-property-params p) "RANGE")])
             (and range (string-ci=? range "THISANDFUTURE"))))))

  (define (check-calendar-scale who calendar)
    (let ([scale (component-value calendar "CALSCALE")])
      (when (and scale (not (and (string? scale) (string-ci=? scale "GREGORIAN"))))
        (raise-unsupported who "a calendar scale other than the Gregorian" scale))))

  (define-record-type exclusion-set
    (sealed #t)
    (fields ids dates))

  (define (exclusions zones master start)
    (let ([ids (make-eqv-hashtable)] [dates (make-eqv-hashtable)])
      (for-each
        (lambda (p)
          (let ([value (ical-property-value p)]
                [tzid (property-param (ical-property-params p) "TZID")])
            (when (list? value)
              (for-each
                (lambda (v)
                  (let ([point (value-point zones v tzid)])
                    (when point
                      (if (and (eq? (point-kind point) 'date) (not (eq? (point-kind start) 'date)))
                          (hashtable-set! dates (fxdiv (point-wall point) 86400) #t)
                          (hashtable-set! ids (point-id start point) #t)))))
                value))))
        (component-all master "EXDATE"))
      (make-exclusion-set ids dates)))

  ;; Wall is the instance's in series terms.
  (define (excluded? set id wall)
    (or (hashtable-contains? (exclusion-set-ids set) id)
        (hashtable-contains? (exclusion-set-dates set) (fxdiv wall 86400))))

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
