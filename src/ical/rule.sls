#!chezscheme
(library (ical rule)
  (export rule-stream)
  (import (chezscheme) (only (datetime) days-in-month) (ical data) (ical civil))

  (define last-day (days-from-civil 9999 12 31))

  ;; A value given twice in a BY part must not multiply the work.
  (define (distinct items)
    (if (or (null? items) (null? (cdr items)))
        items
        (let ([seen (make-hashtable equal-hash equal?)])
          (filter (lambda (x) (and (not (hashtable-ref seen x #f)) (begin (hashtable-set! seen x #t) #t)))
            items))))

  ;; A leap second is read as 59.
  (define (without-repeats rule)
    (%make-ical-recur (ical-recur-frequency rule) (ical-recur-until rule) (ical-recur-count rule)
      (ical-recur-interval rule)
      (distinct (map (lambda (s) (fxmin s 59)) (ical-recur-by-second rule)))
      (distinct (ical-recur-by-minute rule)) (distinct (ical-recur-by-hour rule))
      (distinct (ical-recur-by-day rule)) (distinct (ical-recur-by-month-day rule))
      (distinct (ical-recur-by-year-day rule)) (distinct (ical-recur-by-week-number rule))
      (distinct (ical-recur-by-month rule)) (distinct (ical-recur-by-set-position rule))
      (ical-recur-week-start rule) (ical-recur-other rule)))

  (define (sorted-unique numbers)
    (let loop ([sorted (list-sort fx< numbers)] [out '()])
      (cond
        [(null? sorted) (list->vector (reverse out))]
        [(and (pair? out) (fx= (car sorted) (car out))) (loop (cdr sorted) out)]
        [else (loop (cdr sorted) (cons (car sorted) out))])))

  (define (days-from first count)
    (let loop ([i (fx- count 1)] [out '()])
      (if (fx< i 0) out (loop (fx- i 1) (cons (fx+ first i) out)))))

  (define (ordinal->index n size)
    (let ([i (if (fx> n 0) (fx- n 1) (fx+ size n))])
      (and (fx< -1 i size) i)))

  (define (resolve-days ordinals first size)
    (fold-left (lambda (out n)
                 (let ([i (ordinal->index n size)])
                   (if i (cons (fx+ first i) out) out)))
      '() ordinals))

  (define (weekdays-in by-day first size)
    (fold-left
      (lambda (out entry)
        (let* ([n (car entry)]
               [start (fxmod (fx- (cdr entry) (weekday-from-days first)) 7)]
               [count (if (fx< start size) (fx+ (fxquotient (fx- (fx- size 1) start) 7) 1) 0)]
               [start (fx+ first start)])
          (cond
            [(fx= n 0)
             (let loop ([i 0] [out out])
               (if (fx= i count) out (loop (fx+ i 1) (cons (fx+ start (fx* 7 i)) out))))]
            [(ordinal->index n count) => (lambda (i) (cons (fx+ start (fx* 7 i)) out))]
            [else out])))
      '() by-day))

  (define (matches-weekday? by-day day first size)
    (let ([weekday (weekday-from-days day)])
      (exists (lambda (entry)
                (and (fx= (cdr entry) weekday)
                     (let ([n (car entry)])
                       (cond
                         [(fx= n 0) #t]
                         [(fx> n 0) (fx= (fxquotient (fx- day first) 7) (fx- n 1))]
                         [else (fx= (fxquotient (fx- (fx+ first (fx- size 1)) day) 7) (fx- -1 n))]))))
        by-day)))

  (define (matches-ordinal? ordinals value size)
    (or (memv value ordinals) (memv (fx- value (fx+ size 1)) ordinals)))

  (define (day-matches? rule day month-numbered?)
    (let-values ([(year month monthday) (civil-from-days day)])
      (and (or (null? (ical-recur-by-month rule)) (memv month (ical-recur-by-month rule)))
           (or (null? (ical-recur-by-year-day rule))
               (matches-ordinal? (ical-recur-by-year-day rule)
                 (fx+ (fx- day (days-from-civil year 1 1)) 1) (days-in-year year)))
           (or (null? (ical-recur-by-month-day rule))
               (matches-ordinal? (ical-recur-by-month-day rule) monthday (days-in-month year month)))
           (or (null? (ical-recur-by-day rule))
               (if month-numbered?
                   (matches-weekday? (ical-recur-by-day rule) day (days-from-civil year month 1)
                     (days-in-month year month))
                   (matches-weekday? (ical-recur-by-day rule) day (days-from-civil year 1 1)
                     (days-in-year year)))))))

  ;; ISO 8601 week numbering from any week start: week 1 is the first with
  ;; four days in the year.
  (define (first-week year week-start)
    (let* ([january (days-from-civil year 1 1)]
           [offset (fxmod (fx- (weekday-from-days january) week-start) 7)])
      (if (fx<= offset 3) (fx- january offset) (fx+ january (fx- 7 offset)))))

  (define (yearly-days rule year start-day)
    (let ([by-month (ical-recur-by-month rule)]
          [by-year-day (ical-recur-by-year-day rule)]
          [by-month-day (ical-recur-by-month-day rule)]
          [by-day (ical-recur-by-day rule)]
          [january (days-from-civil year 1 1)])
      (define (month-days month)
        (values (days-from-civil year month 1) (days-in-month year month)))
      (define (months) (if (null? by-month) '(1 2 3 4 5 6 7 8 9 10 11 12) by-month))
      (define (each-month proc)
        (fold-left (lambda (out month)
                     (let-values ([(first size) (month-days month)]) (append (proc first size) out)))
          '() (months)))
      (cond
        [(pair? (ical-recur-by-week-number rule))
         (let* ([week-1 (first-week year (ical-recur-week-start rule))]
                [weeks (fxquotient (fx- (first-week (fx+ year 1) (ical-recur-week-start rule)) week-1) 7)]
                [days-chosen? (or (pair? by-day) (pair? by-month-day) (pair? by-year-day))])
           (filter (lambda (day)
                     (and (or days-chosen? (fx= (weekday-from-days day) (weekday-from-days start-day)))
                          (day-matches? rule day #f)))
             (fold-left (lambda (out n)
                          (let ([i (ordinal->index n weeks)])
                            (if i (append (days-from (fx+ week-1 (fx* 7 i)) 7) out) out)))
               '() (ical-recur-by-week-number rule))))]
        [else
         (let-values ([(start-year start-month start-monthday) (civil-from-days start-day)])
           (filter (lambda (day) (day-matches? rule day (pair? by-month)))
             (cond
               [(pair? by-year-day) (resolve-days by-year-day january (days-in-year year))]
               [(pair? by-month-day)
                (each-month (lambda (first size) (resolve-days by-month-day first size)))]
               [(pair? by-day)
                (if (pair? by-month)
                    (each-month (lambda (first size) (weekdays-in by-day first size)))
                    (weekdays-in by-day january (days-in-year year)))]
               [else
                (fold-left (lambda (out month)
                             (if (fx<= start-monthday (days-in-month year month))
                                 (cons (days-from-civil year month start-monthday) out)
                                 out))
                  '() (if (null? by-month) (list start-month) by-month))])))])))

  (define (monthly-days rule year month start-day)
    (let ([first (days-from-civil year month 1)]
          [size (days-in-month year month)]
          [by-month-day (ical-recur-by-month-day rule)]
          [by-day (ical-recur-by-day rule)])
      (cond
        [(and (pair? (ical-recur-by-month rule)) (not (memv month (ical-recur-by-month rule)))) '()]
        [(pair? by-month-day)
         (filter (lambda (day) (or (null? by-day) (matches-weekday? by-day day first size)))
           (resolve-days by-month-day first size))]
        [(pair? by-day) (weekdays-in by-day first size)]
        [else
         (let-values ([(y m monthday) (civil-from-days start-day)])
           (if (fx<= monthday size) (list (fx+ first (fx- monthday 1))) '()))])))

  (define (weekly-days rule week start-day)
    (let ([weekdays (if (null? (ical-recur-by-day rule))
                        (list (weekday-from-days start-day))
                        (map cdr (ical-recur-by-day rule)))])
      (filter (lambda (day)
                (and (memv (weekday-from-days day) weekdays)
                     (or (null? (ical-recur-by-month rule))
                         (let-values ([(y m d) (civil-from-days day)]) (memv m (ical-recur-by-month rule))))))
        (days-from week 7))))

  (define (positions by-set-position count)
    (sorted-unique
      (fold-left (lambda (out n)
                   (let ([i (ordinal->index n count)]) (if i (cons i out) out)))
        '() by-set-position)))

  (define (or-else items default) (if (null? items) (list default) items))

  ;; Instances by index, so that a period costs the memory of its days and of
  ;; each part's values, not of their product.
  (define-record-type chunk
    (sealed #t)
    (fields count ref))

  (define (vector-chunk v)
    (make-chunk (vector-length v) (lambda (i) (vector-ref v i))))

  (define (product outer scale inner)
    (let ([n (chunk-count inner)])
      (make-chunk (fx* (vector-length outer) n)
        ;; One time of day, as nearly every rule has, needs no division.
        (if (fx= n 1)
            (let ([only ((chunk-ref inner) 0)])
              (lambda (i) (fx+ (fx* scale (vector-ref outer i)) only)))
            (lambda (i)
              (fx+ (fx* scale (vector-ref outer (fxquotient i n)))
                   ((chunk-ref inner) (fxremainder i n))))))))

  (define (select chunk by-set-position)
    (if (null? by-set-position)
        chunk
        (let ([kept (positions by-set-position (chunk-count chunk))])
          (make-chunk (vector-length kept) (lambda (i) ((chunk-ref chunk) (vector-ref kept i)))))))

  (define (chunk-after c wall)
    (let ([n (chunk-count c)])
      (cond
        ;; A walk toward a span passes most chunks whole.
        [(or (fx= n 0) (fx<= ((chunk-ref c) (fx- n 1)) wall)) n]
        [else
         (let loop ([low 0] [high (fx- n 1)])
           (if (fx= low high)
               low
               (let ([middle (fxquotient (fx+ low high) 2)])
                 (if (fx> ((chunk-ref c) middle) wall) (loop low middle) (loop (fx+ middle 1) high)))))])))

  ;; The year of DTSTART's interval. With BYWEEKNO it is the week year, which
  ;; around New Year is not the calendar year of the date.
  (define (interval-year rule day)
    (let-values ([(year month monthday) (civil-from-days day)])
      (cond
        [(null? (ical-recur-by-week-number rule)) year]
        [(fx< day (first-week year (ical-recur-week-start rule))) (fx- year 1)]
        [(fx>= day (first-week (fx+ year 1) (ical-recur-week-start rule))) (fx+ year 1)]
        [else year])))

  ;; A source gives chunk k as its earliest possible wall time, a thunk that
  ;; makes it and the k that follows, or #f past year 9999.
  (define (period-source rule start date?)
    (let*-values ([(start-day) (fxdiv start 86400)]
                  [(clock) (fxmod start 86400)]
                  [(year month monthday) (civil-from-days start-day)])
      (define interval (ical-recur-interval rule))
      (define times
        (if date?
            (vector-chunk '#(0))
            (product (sorted-unique (or-else (ical-recur-by-hour rule) (fxquotient clock 3600))) 3600
              (product (sorted-unique (or-else (ical-recur-by-minute rule) (fxremainder (fxquotient clock 60) 60))) 60
                (vector-chunk (sorted-unique (or-else (ical-recur-by-second rule) (fxremainder clock 60))))))))
      (define (chunk days)
        (select (product (sorted-unique days) 86400 times) (ical-recur-by-set-position rule)))
      (case (ical-recur-frequency rule)
        [(yearly)
         (lambda (k)
           (let ([y (fx+ (interval-year rule start-day) (fx* k interval))])
             (if (fx> y 9999)
                 (values #f #f #f)
                 ;; Week 1 may begin in the year before.
                 (values (fx* 86400 (fx- (days-from-civil y 1 1) 4))
                   (lambda () (chunk (yearly-days rule y start-day)))
                   (fx+ k 1)))))]
        [(monthly)
         (lambda (k)
           (let* ([m (fx+ (fx* 12 year) (fx+ (fx- month 1) (fx* k interval)))]
                  [y (fxdiv m 12)]
                  [mm (fx+ (fxmod m 12) 1)])
             (if (fx> y 9999)
                 (values #f #f #f)
                 (values (fx* 86400 (days-from-civil y mm 1))
                   (lambda () (chunk (monthly-days rule y mm start-day)))
                   (fx+ k 1)))))]
        [(weekly)
         (let ([week-0 (fx- start-day (fxmod (fx- (weekday-from-days start-day) (ical-recur-week-start rule)) 7))])
           (lambda (k)
             (let ([week (fx+ week-0 (fx* 7 (fx* k interval)))])
               (if (fx> week last-day)
                   (values #f #f #f)
                   (values (fx* 86400 week) (lambda () (chunk (weekly-days rule week start-day))) (fx+ k 1))))))]
        [else
         (lambda (k)
           (let ([day (fx+ start-day (fx* k interval))])
             (if (fx> day last-day)
                 (values #f #f #f)
                 (values (fx* 86400 day)
                   (lambda () (chunk (if (day-matches? rule day #t) (list day) '())))
                   (fx+ k 1)))))])))

  ;; Below DAILY a chunk is one hour from DTSTART's, so that a series costs
  ;; little memory however many instances a day holds.
  (define (hour-source rule start)
    (let*-values ([(frequency) (ical-recur-frequency rule)]
                  [(interval) (ical-recur-interval rule)]
                  [(unit) (case frequency [(hourly) 3600] [(minutely) 60] [else 1])]
                  [(per-hour) (fxquotient 3600 unit)]
                  [(start-hour) (fxdiv start 3600)]
                  [(clock) (fxmod start 86400)]
                  [(first-period) (fxdiv start unit)])
      (define (allows? items value) (or (null? items) (and (memv value items) #t)))
      (define (hour-allowed? h) (allows? (ical-recur-by-hour rule) h))
      (define (next-allowed-hour h)
        (cond [(or (fx= h 24) (hour-allowed? h)) h] [else (next-allowed-hour (fx+ h 1))]))
      (define (period-allowed? i)
        (case frequency
          [(hourly) #t]
          [(minutely) (allows? (ical-recur-by-minute rule) i)]
          [else (and (allows? (ical-recur-by-minute rule) (fxquotient i 60))
                     (allows? (ical-recur-by-second rule) (fxremainder i 60)))]))
      (define within-period
        (let ([seconds (lambda ()
                         (vector-chunk (sorted-unique (or-else (ical-recur-by-second rule) (fxremainder clock 60)))))])
          (select
            (case frequency
              [(hourly)
               (product (sorted-unique (or-else (ical-recur-by-minute rule) (fxremainder (fxquotient clock 60) 60))) 60
                 (seconds))]
              [(minutely) (seconds)]
              [else (vector-chunk '#(0))])
            (ical-recur-by-set-position rule))))
      ;; Every day's periods are congruent to first-period modulo this
      ;; divisor, so a rule that allows none of those never matches.
      (define reachable?
        (let ([g (gcd interval (fx* 24 per-hour))])
          (or (fx= g 1)
              (let loop ([i (fxmod first-period g)])
                (and (fx< i (fx* 24 per-hour))
                     (or (and (hour-allowed? (fxquotient i per-hour)) (period-allowed? (fxremainder i per-hour)))
                         (loop (fx+ i g))))))))
      ;; Hours often share a residue.
      (define periods
        (let ([last-residue #f] [last '#()])
          (lambda (residue)
            (unless (eqv? residue last-residue)
              (set! last-residue residue)
              (set! last
                (let loop ([i (fx+ residue (fx* interval (fxquotient (fx- (fx- per-hour 1) residue) interval)))]
                           [out '()])
                  (if (fx< i 0)
                      (list->vector out)
                      (loop (fx- i interval) (if (period-allowed? i) (cons (fx* unit i) out) out))))))
            last)))
      (define day-allowed?
        (let ([last-day-seen #f] [allowed? #f])
          (lambda (day)
            (unless (eqv? day last-day-seen)
              (set! last-day-seen day)
              (set! allowed? (day-matches? rule day #t)))
            allowed?)))
      (define empty (vector-chunk '#()))
      (lambda (k)
        (let* ([hour (fx+ start-hour k)]
               [day (fxdiv hour 24)]
               [residue (fxmod (fx- first-period (fx* hour per-hour)) interval)])
          (define (skip-to later)
            (values (fx* 3600 hour) (lambda () empty) (fx+ k (fx- later hour))))
          (cond
            [(or (fx> day last-day) (fx= (chunk-count within-period) 0) (not reachable?)) (values #f #f #f)]
            [(fx>= residue per-hour) (skip-to (fx+ hour (fxquotient residue per-hour)))]
            [(not (day-allowed? day)) (skip-to (fx* 24 (fx+ day 1)))]
            [(not (hour-allowed? (fxmod hour 24)))
             (skip-to (fx+ (fx* 24 day) (next-allowed-hour (fxmod hour 24))))]
            [else
             (values (fx* 3600 hour)
               (lambda () (product (vector hour) 3600 (product (periods residue) 1 within-period)))
               (fx+ k 1))])))))

  (define (period-near rule start wall)
    (let*-values ([(start-day) (fxdiv start 86400)]
                  [(day) (fxdiv wall 86400)]
                  [(year month monthday) (civil-from-days start-day)]
                  [(to-year to-month to-monthday) (civil-from-days day)])
      (let ([interval (ical-recur-interval rule)])
        (fxmax 0
          (fx- (case (ical-recur-frequency rule)
                 [(yearly) (fxdiv (fx- (interval-year rule day) (interval-year rule start-day)) interval)]
                 [(monthly) (fxdiv (fx+ (fx* 12 (fx- to-year year)) (fx- to-month month)) interval)]
                 [(weekly) (fxdiv (fxdiv (fx- day start-day) 7) interval)]
                 [(daily) (fxdiv (fx- day start-day) interval)]
                 [else (fx- (fxdiv wall 3600) (fxdiv start 3600))])
            1)))))

  ;; Start, low, high and until, the last wall time an instance may have, are
  ;; wall seconds.
  (define (rule-stream given start date? low high until)
    (let* ([rule (without-repeats given)]
           [source (if (memq (ical-recur-frequency rule) '(secondly minutely hourly))
                       (hour-source rule start)
                       (period-source rule start date?))]
           [end (fxmin (fx* 86400 (fx+ last-day 1)) high (if until (fx+ until 1) (greatest-fixnum)))]
           [remaining (if (ical-recur-count rule) (fx- (ical-recur-count rule) 1) (greatest-fixnum))]
           [k (if (ical-recur-count rule) 0 (period-near rule start (fxmax low start)))]
           [current #f]
           [index 0]
           [count 0]
           [first? #t]
           [done? #f])
      (define (finish!)
        (set! done? #t)
        #f)
      (define (next-chunk!)
        (let-values ([(first make after) (source k)])
          (if (or (not first) (fx>= first end))
              (finish!)
              (begin
                (set! k after)
                (let* ([c (make)]
                       [past-start (chunk-after c start)]
                       [from (fxmax past-start (chunk-after c (fx- low 1)))])
                  (set! current c)
                  (set! index from)
                  (set! count (chunk-count c))
                  (set! remaining (fx- remaining (fx- from past-start)))
                  #t)))))
      (define (next)
        (cond
          [done? #f]
          [first?
           (set! first? #f)
           (cond
             [(fx>= start high) (finish!)]
             [(fx>= start low) start]
             [else (next)])]
          [(fx<= remaining 0) (finish!)]
          [(and current (fx< index count))
           (let ([wall ((chunk-ref current) index)])
             (set! index (fx+ index 1))
             (set! remaining (fx- remaining 1))
             (if (fx>= wall end) (finish!) wall))]
          [(next-chunk!) (next)]
          [else #f]))
      next)))
