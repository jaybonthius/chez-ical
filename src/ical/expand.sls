#!chezscheme
;; Which instances of a calendar's components touch a span.
(library (ical expand)
  (export ical-occurrences ical-occurrence-generator ical-property-time
    ical-occurrence? ical-occurrence-component ical-occurrence-calendar ical-occurrence-start
    ical-occurrence-end ical-occurrence-recurrence-id ical-occurrence-tzid)
  (import (chezscheme) (datetime) (ical data) (ical values) (ical civil) (ical zone) (ical series))

  (define-record-type (ical-occurrence make-occurrence ical-occurrence?)
    (sealed #t)
    (fields (immutable component %component) (immutable calendar %calendar) (immutable start %start)
            (immutable end %end) (immutable recurrence-id %recurrence-id) (immutable tzid %tzid)
            (immutable seconds occurrence-seconds)
            (immutable end-seconds occurrence-end-seconds)))

  ;; Record accessors check their argument only below optimize-level 3;
  ;; these check it at every level.
  (define-syntax define-checked-accessors
    (syntax-rules ()
      [(_ (name raw) ...)
       (begin
         (define (name x)
           (unless (ical-occurrence? x) (assertion-violationf 'name "~s is not an occurrence" x))
           (raw x))
         ...)]))

  (define-checked-accessors (ical-occurrence-component %component) (ical-occurrence-calendar %calendar)
    (ical-occurrence-start %start) (ical-occurrence-end %end)
    (ical-occurrence-recurrence-id %recurrence-id) (ical-occurrence-tzid %tzid))

  (define (occurrence<? a b)
    (or (fx< (occurrence-seconds a) (occurrence-seconds b))
        (and (fx= (occurrence-seconds a) (occurrence-seconds b))
             (fx< (occurrence-end-seconds a) (occurrence-end-seconds b)))))

  (define-record-type query
    (sealed #t)
    (fields from to viewer))

  (define (touches? query start end)
    (and (fx< start (query-to query))
         (or (fx> end (query-from query))
             (and (fx= start end) (fx>= start (query-from query))))))

  ;; A cheap test on wall times, with room for any offset, that keeps zone
  ;; conversions for the instances near the span.
  (define slack 259200)

  (define (near? query wall reach)
    (and (fx< (fx- wall slack) (query-to query))
         (fx> (fx+ wall (fx+ reach slack)) (query-from query))))

  ;; The occurrence starting at start, or #f when it does not touch the span.
  (define (occurrence query component calendar spec start recurrence-id tzid)
    (and (near? query (point-wall start) (spec-reach spec))
         (let* ([viewer (query-viewer query)]
                [seconds (point-seconds start viewer)])
           (let-values ([(end end-seconds) (instance-end spec start seconds viewer)])
             (and (touches? query seconds end-seconds)
                  (make-occurrence component calendar (point-time start seconds)
                    (point-time end end-seconds) recurrence-id tzid seconds end-seconds))))))

  ;; Streams are procedures that give the next occurrence, or #f at the end.

  (define (list-stream items)
    (lambda ()
      (and (pair? items)
           (let ([x (car items)])
             (set! items (cdr items))
             x))))

  ;; A binary heap of pairs of an occurrence and a tag, ordered by the
  ;; occurrence and then, for equal starts, by the tag's number.
  (define-record-type heap
    (sealed #t)
    (fields (mutable items) (mutable size))
    (protocol (lambda (new) (lambda () (new (make-vector 8 #f) 0)))))

  (define-record-type entry
    (sealed #t)
    (fields occurrence order source))

  (define (before? a b)
    (or (occurrence<? (entry-occurrence a) (entry-occurrence b))
        (and (not (occurrence<? (entry-occurrence b) (entry-occurrence a)))
             (fx< (entry-order a) (entry-order b)))))

  (define (heap-first heap)
    (and (fx> (heap-size heap) 0) (vector-ref (heap-items heap) 0)))

  (define (heap-insert! heap x)
    (let ([n (heap-size heap)])
      (when (fx= n (vector-length (heap-items heap)))
        (let ([bigger (make-vector (fx* 2 n) #f)])
          (do ([i 0 (fx+ i 1)]) ((fx= i n)) (vector-set! bigger i (vector-ref (heap-items heap) i)))
          (heap-items-set! heap bigger)))
      (heap-size-set! heap (fx+ n 1))
      (let ([items (heap-items heap)])
        (let up ([i n])
          (let ([parent (fxquotient (fx- i 1) 2)])
            (if (and (fx> i 0) (before? x (vector-ref items parent)))
                (begin (vector-set! items i (vector-ref items parent)) (up parent))
                (vector-set! items i x)))))))

  (define (heap-remove-first! heap)
    (let* ([n (fx- (heap-size heap) 1)]
           [items (heap-items heap)]
           [x (vector-ref items n)])
      (vector-set! items n #f)
      (heap-size-set! heap n)
      (when (fx> n 0)
        (let down ([i 0])
          (let ([left (fx+ (fx* 2 i) 1)])
            (if (fx>= left n)
                (vector-set! items i x)
                (let* ([right (fx+ left 1)]
                       [least (if (and (fx< right n) (before? (vector-ref items right) (vector-ref items left)))
                                  right
                                  left)])
                  (if (before? (vector-ref items least) x)
                      (begin (vector-set! items i (vector-ref items least)) (down least))
                      (vector-set! items i x)))))))))

  ;; Source is in wall order, which differs from the order of instants by
  ;; less than a day, at a clock change. Holding a day back restores it.
  (define (reordered source)
    (let ([held (make-heap)] [latest #f] [count 0] [done? #f])
      (define (next)
        (let ([first (heap-first held)])
          (cond
            [(and first
                  (or done?
                      (fx> (fx- latest (occurrence-seconds (entry-occurrence first))) 86400)))
             (heap-remove-first! held)
             (entry-occurrence first)]
            [done? #f]
            [else
             (let ([x (source)])
               (cond
                 [x
                  (set! latest (occurrence-seconds x))
                  (set! count (fx+ count 1))
                  (heap-insert! held (make-entry x count #f))]
                 [else (set! done? #t)])
               (next))])))
      next))

  ;; Merges streams each in order; equal starts keep the order of the
  ;; streams.
  (define (merged streams)
    (let ([heap (make-heap)])
      (define (take! source order)
        (let ([x (source)])
          (when x (heap-insert! heap (make-entry x order source)))))
      (let loop ([streams streams] [order 0])
        (when (pair? streams)
          (take! (car streams) order)
          (loop (cdr streams) (fx+ order 1))))
      (lambda ()
        (let ([first (heap-first heap)])
          (and first
               (begin
                 (heap-remove-first! heap)
                 (take! (entry-source first) (entry-order first))
                 (entry-occurrence first)))))))

  ;; An override with RANGE=THISANDFUTURE, as the change it makes to the
  ;; instances after id: move their walls by delta and give them its
  ;; component and length.
  (define-record-type range
    (sealed #t)
    (fields id delta component spec))

  ;; The overrides of one series: their ids, and their ranges in order.
  (define (series-ranges zones start overrides)
    (list-sort (lambda (a b) (fx< (range-id a) (range-id b)))
      (fold-left
        (lambda (out component)
          (let* ([p (component-property component "RECURRENCE-ID")]
                 [rid (property-point zones p)]
                 [own (component-start zones component)])
            (if (and rid own (property-param (ical-property-params p) "RANGE"))
                (cons (make-range (point-id start rid)
                        (fx- (point-series-wall start own) (point-series-wall start rid))
                        component
                        (component-end-spec zones component own))
                  out)
                out)))
        '() overrides)))

  ;; The range that changes the instance with id: the last one before it.
  (define (range-of ranges id)
    (let loop ([ranges ranges] [found #f])
      (if (and (pair? ranges) (fx< (range-id (car ranges)) id))
          (loop (cdr ranges) (car ranges))
          found)))

  ;; The dates, as day numbers, of EXDATE values without a time in a timed
  ;; series, and the ids of the others.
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
      (values ids dates)))

  ;; The streams of a recurring series: one for each rule in each stretch
  ;; between ranges, and one for RDATE.
  (define (series-streams query calendar zones master start overridden ranges)
    (let*-values ([(spec) (component-end-spec zones master start)]
                  [(excluded excluded-dates) (exclusions zones master start)]
                  [(tzid) (point-tzid start)]
                  [(from) (query-from query)]
                  [(to) (query-to query)])
      ;; Ids already given by a stream, so that two rules, or a rule and
      ;; RDATE, give an instance once.
      (define given (make-eqv-hashtable))
      ;; A rule below DAILY gives two walls one instant at a clock change.
      (define several?
        (or (pair? (component-all master "RDATE"))
            (let ([rules (rule-values master start)])
              (or (and (pair? rules) (pair? (cdr rules)))
                  (exists (lambda (r) (memq (ical-recur-frequency r) '(secondly minutely hourly))) rules)))))
      (define (wanted? id wall)
        (not (or (hashtable-ref excluded id #f)
                 (hashtable-ref excluded-dates (fxdiv wall 86400) #f)
                 (hashtable-ref overridden id #f)
                 (hashtable-ref given id #f))))
      (define (instance point point-spec range)
        (let* ([wall (point-series-wall start point)]
               [id (point-id start point)])
          (and (wanted? id wall)
               (begin
                 (when several? (hashtable-set! given id #t))
                 (if range
                     (occurrence query (range-component range) calendar (range-spec range)
                       (make-point (point-kind start) (fx+ wall (range-delta range)) (point-zone start) tzid)
                       (point-value start wall) tzid)
                     (occurrence query master calendar point-spec point (point-value start wall) tzid))))))
      (define (rdate-stream)
        (let ([items
                (fold-left
                  (lambda (out p)
                    (let ([value (ical-property-value p)]
                          [tzid (property-param (ical-property-params p) "TZID")])
                      (if (list? value)
                          (fold-left
                            (lambda (out v)
                              (let* ([period (and (ical-period? v) v)]
                                     [point (value-point zones (if period (ical-period-start v) v) tzid)])
                                (if point
                                    (let* ([range (range-of ranges (point-id start point))]
                                           [o (instance point
                                                (if period (period-spec zones period tzid point) spec)
                                                range)])
                                      (if o (cons o out) out))
                                    out)))
                            out value)
                          out)))
                  '() (component-all master "RDATE"))])
          (list-stream (list-sort occurrence<? items))))
      ;; The instances of rule, and DTSTART, between the ranges around one.
      (define (rule-part rule range after before)
        (let* ([delta (if range (range-delta range) 0)]
               [reach (spec-reach (if range (range-spec range) spec))]
               [low (fx- from (fx+ reach (fx+ delta slack)))]
               [high (fx+ to (fx- slack delta))]
               [next (if rule
                         (rule-walls rule start low high)
                         (let ([items (list (point-wall start))])
                           (lambda ()
                             (and (pair? items) (let ([x (car items)]) (set! items '()) x)))))])
          (reordered
            (lambda ()
              (let loop ()
                (let ([wall (next)])
                  (and wall
                       (let* ([point (make-point (point-kind start) wall (point-zone start) tzid)]
                              [id (point-id start point)])
                         (cond
                           [(and after (fx<= id after)) (loop)]
                           [(and before (fx> id before)) (loop)]
                           [else (or (instance point spec range) (loop))]))))))))) 
      (define (rule-parts rule)
        (let loop ([range #f] [rest ranges] [out '()])
          (let ([out (cons (rule-part rule range (and range (range-id range))
                             (and (pair? rest) (range-id (car rest))))
                       out)])
            (if (null? rest)
                (reverse out)
                (loop (car rest) (cdr rest) out)))))
      (let ([rules (rule-values master start)])
        (cons (rdate-stream)
          (apply append (map rule-parts (if (null? rules) '(#f) rules)))))))

  (define (period-spec zones period tzid start)
    (let ([end (ical-period-end period)])
      (if (span? end)
          (list 'nominal (fx+ (fx* 7 (span-weeks end)) (span-days end))
            (fx+ (fx* 3600 (span-hours end)) (fx+ (fx* 60 (span-minutes end)) (span-seconds end))))
          (let ([end (value-point zones end tzid)])
            (list 'exact
              (fxmax 0 (if (eq? (point-kind start) 'zoned)
                           (fx- (point-id start end) (point-id start start))
                           (fx- (point-wall end) (point-wall start))))
              #f)))))

  (define (recurring? component)
    (exists (lambda (p)
              (let ([name (ical-property-name p)])
                (or (string=? name "RRULE") (string=? name "RDATE"))))
      (ical-component-properties component)))

  (define (instantiable? component)
    (and (member (ical-component-name component) '("VEVENT" "VTODO" "VJOURNAL")) #t))

  ;; The start of a component that has no series: DTSTART, or a VTODO's DUE.
  (define (single-start zones component)
    (or (component-start zones component)
        (and (string=? (ical-component-name component) "VTODO")
             (property-point zones (component-property component "DUE")))))

  ;; Adds to singles the occurrences of the components that stand alone, and
  ;; to streams those of each series.
  (define (calendar-streams query calendar singles streams)
    (let* ([zones (make-zones calendar)]
           [components
             (filter instantiable?
               (if (string=? (ical-component-name calendar) "VCALENDAR")
                   (ical-component-components calendar)
                   (list calendar)))]
           [masters (make-hashtable equal-hash equal?)]
           [overrides (make-hashtable equal-hash equal?)])
      (define (key component)
        (let ([uid (component-value component "UID")])
          (and uid (cons (ical-component-name component) uid))))
      (define (override? component)
        (and (component-property component "RECURRENCE-ID") #t))
      (define (single component singles)
        (let ([start (single-start zones component)])
          (if start
              (let ([o (occurrence query component calendar (component-end-spec zones component start)
                         start #f (point-tzid start))])
                (if o (cons o singles) singles))
              singles)))
      (for-each
        (lambda (c)
          (let ([k (key c)])
            (when k
              (if (override? c)
                  (hashtable-update! overrides k (lambda (items) (cons c items)) '())
                  (hashtable-update! masters k (lambda (master) (or master c)) #f)))))
        components)
      (let loop ([rest components] [singles singles] [streams streams])
        (if (null? rest)
            (values singles streams)
            (let* ([c (car rest)]
                   [k (key c)]
                   [start (component-start zones c)])
              (cond
                [(override? c)
                 (loop (cdr rest)
                   (single-override query calendar zones c (and k (hashtable-ref masters k #f)) singles)
                   streams)]
                [(and start (or (recurring? c) (and k (hashtable-contains? overrides k))))
                 (let ([own (if k (reverse (hashtable-ref overrides k '())) '())]
                       [overridden (make-eqv-hashtable)])
                   (for-each
                     (lambda (o)
                       (let ([rid (property-point zones (component-property o "RECURRENCE-ID"))])
                         (when rid (hashtable-set! overridden (point-id start rid) #t))))
                     own)
                   (loop (cdr rest) singles
                     (append (series-streams query calendar zones c start overridden
                               (series-ranges zones start own))
                       streams)))]
                [else (loop (cdr rest) (single c singles) streams)]))))))

  ;; An override is an instance of its own, listed by its own times. Its
  ;; recurrence id is given as the master writes times.
  (define (single-override query calendar zones component master singles)
    (let* ([p (component-property component "RECURRENCE-ID")]
           [rid (property-point zones p)]
           [start (or (single-start zones component) rid)]
           [series (and master (component-start zones master))])
      (if start
          (let ([o (occurrence query component calendar
                     (component-end-spec zones component start) start
                     (cond
                       [(not rid) #f]
                       [series (point-value series (point-series-wall series rid))]
                       [else (ical-property-value p)])
                     (cond [series (point-tzid series)] [rid (point-tzid rid)] [else #f]))])
            (if o (cons o singles) singles))
          singles)))

  (define (bound who viewer x)
    (cond
      [(plain-date? x) (wall->seconds-in viewer (fx* 86400 (date->days x)))]
      [(plain-date-time? x) (wall->seconds-in viewer (date-time->wall x))]
      [(instant? x) (instant-seconds x)]
      [(zoned-date-time? x) (instant-seconds (zoned-date-time-instant x))]
      [else (assertion-violationf who "~s is not a date, date-time or instant" x)]))

  (define (make-generator who calendars from to viewer)
    (unless (time-zone? viewer) (assertion-violationf who "~s is not a time zone" viewer))
    (let ([calendars (if (ical-component? calendars) (list calendars) calendars)])
      (unless (and (list? calendars) (for-all ical-component? calendars))
        (assertion-violationf who "~s is not a component or a list of them" calendars))
      (let* ([from-seconds (bound who viewer from)]
             [to-seconds (bound who viewer to)]
             [query (make-query from-seconds to-seconds viewer)])
        (unless (fx<= from-seconds to-seconds)
          (assertion-violationf who "~s is after ~s" from to))
        (let loop ([rest calendars] [singles '()] [streams '()])
          (if (null? rest)
              (merged (cons (list-stream (list-sort occurrence<? (reverse singles))) (reverse streams)))
              (let-values ([(singles streams) (calendar-streams query (car rest) singles streams)])
                (loop (cdr rest) singles streams)))))))

  ;; A procedure that returns the occurrences touching [from, to) one at a
  ;; time in order of start, then #f.
  (define (ical-occurrence-generator calendars from to viewer)
    (make-generator 'ical-occurrence-generator calendars from to viewer))

  (define (ical-occurrences calendars from to viewer)
    (let ([next (make-generator 'ical-occurrences calendars from to viewer)])
      (let loop ([out '()])
        (let ([o (next)])
          (if o (loop (cons o out)) (reverse out))))))

  ;; The value of a DATE or DATE-TIME property of a component in calendar: a
  ;; plain date, a plain date-time when floating, else a zoned date-time.
  (define (ical-property-time property calendar)
    (define who 'ical-property-time)
    (unless (ical-property? property) (assertion-violationf who "~s is not a property" property))
    (unless (ical-component? calendar) (assertion-violationf who "~s is not a component" calendar))
    (let ([zones (make-zones calendar)]
          [tzid (property-param (ical-property-params property) "TZID")])
      (define (time value)
        (let ([point (value-point zones value tzid)])
          (unless point (assertion-violationf who "~s is not a date or date-time" value))
          (point-time point
            (if (eq? (point-kind point) 'zoned) (point-seconds point (time-zone "UTC")) 0))))
      (let ([value (ical-property-value property)])
        (if (list? value) (map time value) (time value))))))
