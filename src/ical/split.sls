#!chezscheme
(library (ical split)
  (export ical-split-series)
  (import (chezscheme) (datetime) (ical data) (ical values) (ical civil) (ical zone) (ical series))

  (define who 'ical-split-series)

  (define (day-of wall) (fxdiv wall 86400))

  (define (revalue property value)
    (make-ical-property (ical-property-name property) (ical-property-params property) value))

  (define (with-properties component properties)
    (make-ical-component (ical-component-name component) properties (ical-component-components component)))

  (define (change-properties component change)
    (with-properties component (apply append (map change (ical-component-properties component)))))

  (define (rid-point zones component)
    (property-point zones (component-property component "RECURRENCE-ID")))

  (define (recur-with rule count until)
    (%make-ical-recur (ical-recur-frequency rule) until count (ical-recur-interval rule)
      (ical-recur-by-second rule) (ical-recur-by-minute rule) (ical-recur-by-hour rule)
      (ical-recur-by-day rule) (ical-recur-by-month-day rule) (ical-recur-by-year-day rule)
      (ical-recur-by-week-number rule) (ical-recur-by-month rule) (ical-recur-by-set-position rule)
      (ical-recur-week-start rule) (ical-recur-other rule)))

  ;; Where a rule is cut. Wall is its first whose id is not before the split,
  ;; or #f, and ahead counts those before it. In a clock's gap a rule below
  ;; DAILY gives walls ids later than those of walls after them, so ids from
  ;; both sides of the split interleave: through counts the walls up to the
  ;; last that belongs before, and below and above list the ids on each side
  ;; that the other series would otherwise take.
  (define-record-type cut
    (sealed #t)
    (fields rule ahead wall through below above at-split?))

  ;; Gap is the most that walls near the split can be out of the order of ids.
  (define (rule-cut rule start split-id limit id-of-wall gap)
    (let ([next (rule-walls rule start (point-wall start) limit)])
      (let loop ([count 0])
        (let ([first (next)])
          (cond
            [(not first) (make-cut rule count #f count '() '() #f)]
            [(< (id-of-wall first) split-id) (loop (fx+ count 1))]
            [else
             (let scan ([wall first] [n count] [through count] [below '()] [above '()] [since '()] [at-split? #f])
               (if (and wall (<= wall (+ first gap)))
                   (let* ([id (id-of-wall wall)]
                          [at-split? (or at-split? (= id split-id))])
                     (if (< id split-id)
                         (scan (next) (fx+ n 1) (fx+ n 1) (cons id below) (append since above) '() at-split?)
                         (scan (next) (fx+ n 1) through below above (cons id since) at-split?)))
                   (make-cut rule count first through below above at-split?)))])))))

  (define (ical-split-series calendar uid recurrence-id new-uid)
    (unless (and (ical-component? calendar) (string=? (ical-component-name calendar) "VCALENDAR"))
      (assertion-violationf who "~s is not a calendar" calendar))
    (unless (string? uid) (assertion-violationf who "~s is not a string" uid))
    (unless (string? new-uid) (assertion-violationf who "~s is not a string" new-uid))
    (check-calendar-scale who calendar)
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
    (define gap
      (if (eq? (point-kind start) 'zoned)
          (let ([offsets (map (lambda (days) (zone-offset (point-zone start) (+ split-id (* 86400 days))))
                           '(-1 0 1))])
            (- (apply max offsets) (apply min offsets)))
          0))
    (define cuts
      (map (lambda (rule)
             (rule-cut rule start split-id (fx+ split-wall (fx* 86400 366 400)) id-of-wall gap))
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
          (exists cut-at-split? cuts)))
    (define anchor
      (cond
        [(null? rules) split-wall]
        [else
         (let ([walls (filter values (map cut-wall cuts))])
           (if (null? walls) split-wall (apply fxmin walls)))]))
    (define until-before
      (case (point-kind start)
        [(date) (days->date (fx- (day-of split-wall) 1))]
        [(floating) (wall->date-time (fx- split-wall 1))]
        [else (make-instant (fx- split-id 1) 0)]))
    (define (rule-properties p keep)
      (let* ([rule (ical-property-value p)]
             [c (find (lambda (c) (eq? (cut-rule c) rule)) cuts)])
        (cond
          [(not c) (list p)]
          [else (let ([changed (keep rule c)])
                  (cond
                    [(not changed) '()]
                    [(eq? changed rule) (list p)]
                    [else (list (revalue p changed))]))])))
    (define (rule-before rule c)
      (cond
        [(not (cut-wall c)) rule]
        [(ical-recur-count rule) (recur-with rule (cut-through c) #f)]
        [else (recur-with rule #f until-before)]))
    (define (rule-after rule c)
      (cond
        [(not (cut-wall c)) #f]
        [(ical-recur-count rule)
         (let ([left (fx- (ical-recur-count rule) (cut-ahead c))])
           (and (fx> left 0) (recur-with rule left (ical-recur-until rule))))]
        [else rule]))
    (define (with-excluded series ids)
      (if (null? ids)
          series
          (with-properties series
            (append (ical-component-properties series)
              (list (make-ical-property "EXDATE" (map (lambda (id) (make-instant id 0)) ids)))))))
    ;; UNTIL already leaves out what comes after the split, COUNT does not.
    (define before-excluded
      (apply append (map (lambda (c) (if (ical-recur-count (cut-rule c)) (cut-above c) '())) cuts)))
    (define after-excluded (apply append (map cut-below cuts)))
    ;; A date in a timed series may exclude instances on both sides of a split in
    ;; its day.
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
                [else (rebuilt p kept)])))))
    ;; Reading accepts a list that mixes kinds of time, but under a TZID they
    ;; cannot be written as one (section 3.2.19). A wall time cannot say the
    ;; second of two equal local times, so UTC times are not turned into them.
    (define (rebuilt p items)
      (let ([tzid (property-param (ical-property-params p) "TZID")])
        (if tzid
            (let*-values ([(items) (map (lambda (v) (if (ical-period? v) (one-kind v tzid) v)) items)]
                          [(walls others)
                           (partition (lambda (v) (plain-date-time? (if (ical-period? v) (ical-period-start v) v)))
                             items)]
                          [(dates instants) (partition plain-date? others)])
              (map (lambda (group) (revalue p group)) (filter pair? (list walls instants dates))))
            (list (revalue p items)))))
    ;; A period from a wall time to a UTC one, or back, as start and length.
    (define (one-kind period tzid)
      (let ([start (ical-period-start period)] [end (ical-period-end period)])
        (if (or (span? end) (eq? (plain-date-time? start) (plain-date-time? end)))
            period
            (make-ical-period start
              (length->span
                (end-spec-seconds (period-spec zones period tzid (value-point zones start tzid))))))))
    (define end-name (if (string=? (ical-component-name master) "VTODO") "DUE" "DTEND"))
    (define (start-property p wall)
      (revalue p (point-value start wall)))
    ;; An end that cannot be read is kept as it is, as expansion ignores it.
    (define (end-property p component own-start wall)
      (let ([spec (component-end-spec zones component own-start)]
            [end (property-point zones p)])
        (case (and end (point-kind own-start))
          [(#f) p]
          [(date) (revalue p (days->date (fx+ (day-of wall) (fx- (day-of (point-wall end)) (day-of (point-wall own-start))))))]
          [(floating) (revalue p (wall->date-time (fx+ wall (end-spec-seconds spec))))]
          [else
           (let* ([new-start (make-point 'zoned wall (point-zone own-start) (point-tzid own-start))]
                  [seconds (fx+ (point-seconds new-start (time-zone "UTC")) (end-spec-seconds spec))]
                  [zone (if (eq? (point-kind end) 'zoned) (point-zone end) (point-zone own-start))])
             (define wall-end
               (if (eq? zone utc-zone) seconds (fx+ seconds (zone-offset zone seconds))))
             (cond
               [(eq? zone utc-zone) (revalue p (make-instant seconds 0))]
               [(= (zone-wall->seconds zone wall-end) seconds) (revalue p (wall->date-time wall-end))]
               ;; A local time that occurs twice means the first, so the second
               ;; can be said only as a length or in UTC.
               [(eq? zone (point-zone own-start))
                (make-ical-property "DURATION" (length->span (end-spec-seconds spec)))]
               [else (revalue p (make-instant seconds 0))]))])))
    (define (length->span seconds)
      (make-span 0 0 0 0 (quotient seconds 3600) (remainder (quotient seconds 60) 60) (remainder seconds 60) 0 0 0))
    (define (uid-property p) (revalue p new-uid))
    (define (before-master)
      (with-excluded
        (change-properties master
          (lambda (p)
            (case (ical-property-name p)
              [("RRULE") (rule-properties p rule-before)]
              [("RDATE" "EXDATE") (date-properties p #f)]
              [else (list p)])))
        before-excluded))
    (define (after-master)
      (with-excluded
        (change-properties master
          (lambda (p)
            (let ([name (ical-property-name p)])
              (cond
                [(string=? name "UID") (list (uid-property p))]
                [(string=? name "DTSTART") (list (start-property p anchor))]
                [(string=? name end-name) (list (end-property p master start anchor))]
                [(string=? name "RRULE") (rule-properties p rule-after)]
                [(member name '("RDATE" "EXDATE")) (date-properties p #t)]
                [else (list p)]))))
        after-excluded))
    (define (rid-before? c)
      (let ([point (rid-point zones c)])
        (and point (< (point-id start point) split-id))))
    (define (after-overrides)
      (map (lambda (c)
             (change-properties c
               (lambda (p) (if (string=? (ical-property-name p) "UID") (list (uid-property p)) (list p)))))
        (remp rid-before? overrides)))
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
                [(string=? name end-name) (list (end-property p active own moved))]
                [else (list p)]))))))
    (define (rid-id c)
      (let ([point (rid-point zones c)])
        (and point (point-id start point))))
    (define (first-plain-instance)
      (let ([excluded (exclusions zones master start)]
            [overridden (make-eqv-hashtable)])
        (for-each (lambda (c)
                    (let ([id (rid-id c)])
                      (when id (hashtable-set! overridden id #t))))
          overrides)
        (let ([plain? (lambda (id wall)
                        (and (>= id split-id)
                             (not (excluded? excluded id wall))
                             (not (hashtable-contains? overridden id))))]
              [earlier (lambda (a b) (if (and a (<= (car a) (car b))) a b))])
          (fold-left
            (lambda (best rule)
              ;; Walls near a clock change are not in the order of their ids,
              ;; so the search starts early and goes on for the gap's length.
              (let ([next (rule-walls rule start (fx- split-wall gap) (fx+ split-wall (fx* 86400 366 400)))])
                (let loop ([best best] [last #f])
                  (let ([wall (next)])
                    (if (and wall (or (not last) (<= wall last)))
                        (if (plain? (id-of-wall wall) wall)
                            (loop (earlier best (cons (id-of-wall wall) wall)) (or last (+ wall gap)))
                            (loop best last))
                        best)))))
            (fold-left (lambda (best p)
                         (let ([tzid (property-param (ical-property-params p) "TZID")]
                               [value (ical-property-value p)])
                           (fold-left
                             (lambda (best v)
                               (let ([point (value-point zones (if (ical-period? v) (ical-period-start v) v) tzid)])
                                 (if point
                                     (let ([id (point-id start point)] [wall (point-series-wall start point)])
                                       (if (plain? id wall) (earlier best (cons id wall)) best))
                                     best)))
                             best (if (list? value) value '()))))
              #f (component-all master "RDATE"))
            rules))))
    ;; Without the THISANDFUTURE override in force at the split, the new series
    ;; would lose its change to the instances after it. It goes on until the
    ;; next such override.
    ;; Expansion applies a range only when both its times can be read.
    (define (range-override? c)
      (and (this-and-future? c) (rid-point zones c) (component-start zones c) #t))
    (define (carried)
      (let ([active
              (fold-left (lambda (best c)
                           (if (and (range-override? c) (rid-before? c)
                                    (or (not best) (> (rid-id c) (rid-id best))))
                               c
                               best))
                #f overrides)])
        (cond
          [(and active (first-plain-instance)) =>
           (lambda (found)
             (if (exists (lambda (c)
                           (and (range-override? c) (<= split-id (rid-id c) (car found))))
                   overrides)
                 '()
                 (list (carry active (cdr found)))))]
          [else '()])))
    (unless instance?
      (assertion-violationf who "~s is not an instance of the series" recurrence-id))
    (if (<= split-id (id-of-wall (point-wall start)))
        (values #f calendar)
        (values
          (make-ical-component "VCALENDAR" (ical-component-properties calendar)
            (fold-right (lambda (c out)
                          (cond
                            [(eq? c master) (cons (before-master) out)]
                            [(memq c overrides) (if (rid-before? c) (cons c out) out)]
                            [else (cons c out)]))
              '() (ical-component-components calendar)))
          (make-ical-component "VCALENDAR" (ical-component-properties calendar)
            (append
              (filter (lambda (c) (string=? (ical-component-name c) "VTIMEZONE"))
                (ical-component-components calendar))
              (cons (after-master) (append (carried) (after-overrides)))))))))
