#!chezscheme
;; "This and later ones": a series cut in two at an instance.
(library (ical split)
  (export ical-split-series)
  (import (chezscheme) (datetime) (ical data) (ical values) (ical civil) (ical zone) (ical series))

  (define who 'ical-split-series)

  (define (day-of wall) (fxdiv wall 86400))

  ;; The property with its value replaced, its parameters kept.
  (define (revalue property value)
    (make-ical-property (ical-property-name property) (ical-property-params property) value))

  (define (with-properties component properties)
    (make-ical-component (ical-component-name component) properties (ical-component-components component)))

  ;; Replaces each property that (change property) gives a list for.
  (define (change-properties component change)
    (with-properties component (apply append (map change (ical-component-properties component)))))

  (define (rid-point zones component)
    (property-point zones (component-property component "RECURRENCE-ID")))

  (define (range? component)
    (let ([p (component-property component "RECURRENCE-ID")])
      (and p (property-param (ical-property-params p) "RANGE") #t)))

  (define (recur-with rule count until)
    (%make-ical-recur (ical-recur-frequency rule) until count (ical-recur-interval rule)
      (ical-recur-by-second rule) (ical-recur-by-minute rule) (ical-recur-by-hour rule)
      (ical-recur-by-day rule) (ical-recur-by-month-day rule) (ical-recur-by-year-day rule)
      (ical-recur-by-week-number rule) (ical-recur-by-month rule) (ical-recur-by-set-position rule)
      (ical-recur-week-start rule) (ical-recur-other rule)))

  ;; The walls of rule's instances from start whose ids come before id, and
  ;; the first that does not.
  (define (rule-split rule start split-id limit)
    (let ([next (rule-walls rule start (point-wall start) limit)])
      (let loop ([count 0])
        (let ([wall (next)])
          (cond
            [(not wall) (values count #f)]
            [(fx< (point-id start (make-point (point-kind start) wall (point-zone start) (point-tzid start))) split-id)
             (loop (fx+ count 1))]
            [else (values count wall)])))))

  (define (ical-split-series calendar uid recurrence-id new-uid)
    (unless (and (ical-component? calendar) (string=? (ical-component-name calendar) "VCALENDAR"))
      (assertion-violationf who "~s is not a calendar" calendar))
    (unless (string? uid) (assertion-violationf who "~s is not a string" uid))
    (unless (string? new-uid) (assertion-violationf who "~s is not a string" new-uid))
    (let* ([zones (make-zones calendar)]
           [members (filter (lambda (c)
                              (and (member (ical-component-name c) '("VEVENT" "VTODO" "VJOURNAL"))
                                   (equal? (component-value c "UID") uid)))
                      (ical-component-components calendar))]
           [master (find (lambda (c) (not (component-property c "RECURRENCE-ID"))) members)]
           [overrides (remq master members)]
           [start (and master (component-start zones master))])
      (unless (and start (or (component-property master "RRULE") (component-property master "RDATE")))
        (assertion-violationf who "no repeating component has the UID ~s" uid))
      (let ([split (value-point zones recurrence-id (point-tzid start))])
        (unless (and split (eq? (eq? (point-kind split) 'date) (eq? (point-kind start) 'date)))
          (assertion-violationf who "~s is not a recurrence id of the series" recurrence-id))
        (split-at calendar zones members master overrides start split recurrence-id new-uid))))

  (define (split-at calendar zones members master overrides start split recurrence-id new-uid)
    (define split-id (point-id start split))
    (define split-wall (point-series-wall start split))
    (define (id-of-wall wall)
      (point-id start (make-point (point-kind start) wall (point-zone start) (point-tzid start))))
    (define (id-of value tzid)
      (let ([point (value-point zones (if (ical-period? value) (ical-period-start value) value) tzid)])
        (and point (point-id start point))))
    (define (before? value tzid)
      (let ([id (id-of value tzid)]) (and id (< id split-id))))
    (define rules (rule-values master start))
    ;; For each rule, how many of its instances come before the split and the
    ;; wall of the first that does not.
    (define splits
      (map (lambda (rule)
             (let-values ([(count wall) (rule-split rule start split-id (fx+ split-wall (fx* 86400 366 400)))])
               (list rule count wall)))
        rules))
    (define rdates
      (apply append
        (map (lambda (p)
               (let ([tzid (property-param (ical-property-params p) "TZID")]
                     [value (ical-property-value p)])
                 (if (list? value)
                     (filter values (map (lambda (v) (id-of v tzid)) value))
                     '())))
          (component-all master "RDATE"))))
    (define instance?
      (or (memv split-id rdates)
          (= split-id (id-of-wall (point-wall start)))
          (exists (lambda (s) (and (caddr s) (= (id-of-wall (caddr s)) split-id))) splits)))
    (define first-before?
      (or (< (id-of-wall (point-wall start)) split-id)
          (exists (lambda (id) (< id split-id)) rdates)))
    (define anchor
      (cond
        [(null? rules) split-wall]
        [else
         (let ([walls (filter values (map caddr splits))])
           (if (null? walls) split-wall (apply fxmin walls)))]))
    (define until-before
      (case (point-kind start)
        [(date) (days->date (fx- (day-of split-wall) 1))]
        [(floating) (wall->date-time (fx- split-wall 1))]
        [else (make-instant (fx- split-id 1) 0)]))
    (define (rule-properties p keep)
      (let* ([rule (ical-property-value p)]
             [s (assq rule splits)])
        (cond
          [(not s) (list p)]
          [else (let ([changed (keep rule (cadr s) (caddr s))])
                  (cond
                    [(not changed) '()]
                    [(eq? changed rule) (list p)]
                    [else (list (revalue p changed))]))])))
    (define (rule-before rule count wall)
      (cond
        [(not wall) rule]
        [(ical-recur-count rule) (recur-with rule count #f)]
        [else (recur-with rule #f until-before)]))
    (define (rule-after rule count wall)
      (cond
        [(not wall) #f]
        [(ical-recur-count rule)
         (let ([left (fx- (ical-recur-count rule) count)])
           (and (fx> left 0) (recur-with rule left (ical-recur-until rule))))]
        [else rule]))
    ;; The RDATE or EXDATE values on one side of the split. A date in a timed
    ;; series on the day of the split counts for both.
    (define (date-properties p after?)
      (let ([tzid (property-param (ical-property-params p) "TZID")]
            [value (ical-property-value p)])
        (if (not (list? value))
            (list p)
            (let ([kept (filter
                          (lambda (v)
                            (if (and (plain-date? v) (not (eq? (point-kind start) 'date)))
                                (let ([day (date->days v)])
                                  (if after? (>= day (day-of split-wall)) (<= day (day-of split-wall))))
                                (if after? (not (before? v tzid)) (before? v tzid))))
                          value)])
              (cond
                [(null? kept) '()]
                [(= (length kept) (length value)) (list p)]
                [else (list (revalue p kept))])))))
    (define end-name (if (string=? (ical-component-name master) "VTODO") "DUE" "DTEND"))
    (define (start-property p wall)
      (revalue p (point-value start wall)))
    ;; The end property of component moved so that it ends as long after wall
    ;; as it ends after own-start.
    (define (end-property p component own-start wall)
      (let ([spec (component-end-spec zones component own-start)]
            [end (property-point zones p)])
        (case (point-kind own-start)
          [(date) (revalue p (days->date (fx+ (day-of wall) (fx- (day-of (point-wall end)) (day-of (point-wall own-start))))))]
          [(floating) (revalue p (wall->date-time (fx+ wall (cadr spec))))]
          [else
           (let* ([new-start (make-point 'zoned wall (point-zone own-start) (point-tzid own-start))]
                  [seconds (fx+ (point-seconds new-start (time-zone "UTC")) (cadr spec))]
                  [zone (if (eq? (point-kind end) 'zoned) (point-zone end) (point-zone own-start))])
             (revalue p
               (if (eq? zone utc-zone)
                   (make-instant seconds 0)
                   (wall->date-time (fx+ seconds (zone-offset zone seconds))))))])))
    (define (uid-property p) (revalue p new-uid))
    (define before-master
      (change-properties master
        (lambda (p)
          (case (ical-property-name p)
            [("RRULE") (rule-properties p rule-before)]
            [("RDATE" "EXDATE") (date-properties p #f)]
            [else (list p)]))))
    (define after-master
      (change-properties master
        (lambda (p)
          (let ([name (ical-property-name p)])
            (cond
              [(string=? name "UID") (list (uid-property p))]
              [(string=? name "DTSTART") (list (start-property p anchor))]
              [(string=? name end-name) (list (end-property p master start anchor))]
              [(string=? name "RRULE") (rule-properties p rule-after)]
              [(member name '("RDATE" "EXDATE")) (date-properties p #t)]
              [else (list p)])))))
    (define (rid-before? c)
      (let ([point (rid-point zones c)])
        (and point (< (point-id start point) split-id))))
    (define after-overrides
      (map (lambda (c)
             (change-properties c
               (lambda (p) (if (string=? (ical-property-name p) "UID") (list (uid-property p)) (list p)))))
        (remp rid-before? overrides)))
    ;; The THISANDFUTURE override in force at the split goes on in the new
    ;; series, from its first instance that has no override of its own.
    (define carried
      (let ([active
              (fold-left (lambda (best c)
                           (if (and (range? c) (rid-before? c)
                                    (or (not best)
                                        (> (point-id start (rid-point zones c)) (point-id start (rid-point zones best)))))
                               c
                               best))
                #f overrides)])
        (cond
          [(not active) '()]
          [(exists (lambda (c)
                     (and (rid-point zones c) (= (point-id start (rid-point zones c)) (id-of-wall anchor))))
             overrides)
           (let ([at (find (lambda (c)
                             (and (rid-point zones c) (= (point-id start (rid-point zones c)) (id-of-wall anchor))))
                       overrides)])
             (if (range? at)
                 '()
                 (let ([next (next-instance rules start anchor overrides zones id-of-wall)])
                   (if next (list (carry active next)) '()))))]
          [else (list (carry active anchor))])))
    (define (carry active wall)
      (let* ([own (component-start zones active)]
             [delta (fx- (point-series-wall start own)
                         (point-series-wall start (rid-point zones active)))]
             [moved (fx+ wall delta)])
        (change-properties active
          (lambda (p)
            (let ([name (ical-property-name p)])
              (cond
                [(string=? name "UID") (list (uid-property p))]
                [(string=? name "RECURRENCE-ID")
                 (list (make-ical-property "RECURRENCE-ID"
                         (cons '("RANGE" "THISANDFUTURE")
                           (remp (lambda (x) (string=? (car x) "RANGE"))
                             (ical-property-params (component-property master "DTSTART"))))
                         (point-value start wall)))]
                [(string=? name "DTSTART")
                 (list (make-ical-property "DTSTART" (ical-property-params (component-property master "DTSTART"))
                         (point-value start moved)))]
                [(string=? name end-name)
                 (let ([spec (component-end-spec zones active own)])
                   (list (make-ical-property end-name (ical-property-params (component-property master "DTSTART"))
                           (point-value start
                             (fx+ moved (if (eq? (car spec) 'exact)
                                            (cadr spec)
                                            (fx* 86400 (cadr spec))))))))]
                [else (list p)]))))))
    (unless instance?
      (assertion-violationf who "~s is not an instance of the series" recurrence-id))
    (if (not first-before?)
        (values #f calendar)
        (values
          (make-ical-component "VCALENDAR" (ical-component-properties calendar)
            (fold-right (lambda (c out)
                          (cond
                            [(eq? c master) (cons before-master out)]
                            [(memq c overrides) (if (rid-before? c) (cons c out) out)]
                            [else (cons c out)]))
              '() (ical-component-components calendar)))
          (make-ical-component "VCALENDAR" (ical-component-properties calendar)
            (append
              (filter (lambda (c) (string=? (ical-component-name c) "VTIMEZONE"))
                (ical-component-components calendar))
              (cons after-master (append carried after-overrides)))))))

  ;; The first rule instance after wall that no override names.
  (define (next-instance rules start wall overrides zones id-of-wall)
    (let ([taken (filter values (map (lambda (c)
                                       (let ([point (rid-point zones c)])
                                         (and point (point-id start point))))
                                  overrides))])
      (fold-left
        (lambda (best rule)
          (let ([next (rule-walls rule start (fx+ wall 1) (fx+ wall (fx* 86400 366 400)))])
            (let loop ()
              (let ([w (next)])
                (cond
                  [(not w) best]
                  [(or (<= w wall) (memv (id-of-wall w) taken)) (loop)]
                  [(or (not best) (< w best)) w]
                  [else best])))))
        #f rules))))
