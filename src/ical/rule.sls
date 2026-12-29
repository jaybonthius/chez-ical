#!chezscheme
;; The instances of a recurrence rule in wall seconds, one FREQ period (or,
;; below DAILY, one day) at a time. A period is found by arithmetic from the
;; start, and its instances are the days times the times of day, so none
;; are built before they are asked for.
(library (ical rule)
  (export rule-stream)
  (import (chezscheme) (only (datetime) days-in-month) (ical data) (ical civil))

  (define last-day (days-from-civil 9999 12 31))

  (define (sorted-unique numbers)
    (let loop ([sorted (list-sort fx< numbers)] [out '()])
      (cond
        [(null? sorted) (list->vector (reverse out))]
        [(and (pair? out) (fx= (car sorted) (car out))) (loop (cdr sorted) out)]
        [else (loop (cdr sorted) (cons (car sorted) out))])))

  (define (days-from first count)
    (let loop ([i (fx- count 1)] [out '()])
      (if (fx< i 0) out (loop (fx- i 1) (cons (fx+ first i) out)))))

  ;; A positive ordinal counts from the start of length items and a negative
  ;; one from the end; returns an index from 0, or #f when out of range.
  (define (ordinal->index n length)
    (let ([i (if (fx> n 0) (fx- n 1) (fx+ length n))])
      (and (fx< -1 i length) i)))

  (define (resolve-days ordinals first length)
    (fold-left (lambda (out n)
                 (let ([i (ordinal->index n length)])
                   (if i (cons (fx+ first i) out) out)))
      '() ordinals))

  ;; The days of by-day among the length days from first, numbered ones
  ;; counting within that run.
  (define (weekdays-in by-day first length)
    (fold-left
      (lambda (out entry)
        (let* ([n (car entry)]
               [start (fxmod (fx- (cdr entry) (weekday-from-days first)) 7)]
               [count (if (fx< start length) (fx+ (fxquotient (fx- (fx- length 1) start) 7) 1) 0)]
               [start (fx+ first start)])
          (cond
            [(fx= n 0)
             (let loop ([i 0] [out out])
               (if (fx= i count) out (loop (fx+ i 1) (cons (fx+ start (fx* 7 i)) out))))]
            [(ordinal->index n count) => (lambda (i) (cons (fx+ start (fx* 7 i)) out))]
            [else out])))
      '() by-day))

  (define (matches-weekday? by-day day first length)
    (let ([weekday (weekday-from-days day)])
      (exists (lambda (entry)
                (and (fx= (cdr entry) weekday)
                     (let ([n (car entry)])
                       (cond
                         [(fx= n 0) #t]
                         [(fx> n 0) (fx= (fxquotient (fx- day first) 7) (fx- n 1))]
                         [else (fx= (fxquotient (fx- (fx+ first (fx- length 1)) day) 7) (fx- -1 n))]))))
        by-day)))

  (define (matches-ordinal? ordinals value length)
    (or (memv value ordinals) (memv (fx- value (fx+ length 1)) ordinals)))

  ;; BYMONTH, BYYEARDAY, BYMONTHDAY and BYDAY as limits on one day. A
  ;; numbered BYDAY counts within the month when month-numbered? is true,
  ;; else within the year.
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
                     (let-values ([(first length) (month-days month)]) (append (proc first length) out)))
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
                (each-month (lambda (first length) (resolve-days by-month-day first length)))]
               [(pair? by-day)
                (if (pair? by-month)
                    (each-month (lambda (first length) (weekdays-in by-day first length)))
                    (weekdays-in by-day january (days-in-year year)))]
               [else
                (fold-left (lambda (out month)
                             (if (fx<= start-monthday (days-in-month year month))
                                 (cons (days-from-civil year month start-monthday) out)
                                 out))
                  '() (if (null? by-month) (list start-month) by-month))])))])))

  (define (monthly-days rule year month start-day)
    (let ([first (days-from-civil year month 1)]
          [length (days-in-month year month)]
          [by-month-day (ical-recur-by-month-day rule)]
          [by-day (ical-recur-by-day rule)])
      (cond
        [(and (pair? (ical-recur-by-month rule)) (not (memv month (ical-recur-by-month rule)))) '()]
        [(pair? by-month-day)
         (filter (lambda (day) (or (null? by-day) (matches-weekday? by-day day first length)))
           (resolve-days by-month-day first length))]
        [(pair? by-day) (weekdays-in by-day first length)]
        [else
         (let-values ([(y m monthday) (civil-from-days start-day)])
           (if (fx<= monthday length) (list (fx+ first (fx- monthday 1))) '()))])))

  (define (weekly-days rule week start-day)
    (let ([weekdays (if (null? (ical-recur-by-day rule))
                        (list (weekday-from-days start-day))
                        (map cdr (ical-recur-by-day rule)))])
      (filter (lambda (day)
                (and (memv (weekday-from-days day) weekdays)
                     (or (null? (ical-recur-by-month rule))
                         (let-values ([(y m d) (civil-from-days day)]) (memv m (ical-recur-by-month rule))))))
        (days-from week 7))))

  ;; The sorted indices of BYSETPOS among count instances.
  (define (positions by-set-position count)
    (sorted-unique
      (fold-left (lambda (out n)
                   (let ([i (ordinal->index n count)]) (if i (cons i out) out)))
        '() by-set-position)))

  (define (combine hours minutes seconds)
    (sorted-unique
      (fold-left
        (lambda (out h)
          (fold-left (lambda (out m)
                       (fold-left (lambda (out s) (cons (fx+ (fx* 3600 h) (fx+ (fx* 60 m) s)) out))
                         out seconds))
            out minutes))
        '() hours)))

  (define (or-else items default) (if (null? items) (list default) items))

  ;; A leap second is read as 59.
  (define (clamp-seconds seconds) (map (lambda (s) (fxmin s 59)) seconds))

  ;; A chunk is days times times of day, less what BYSETPOS drops.
  (define-record-type chunk
    (sealed #t)
    (fields days times selection))

  (define (chunk-count c)
    (cond
      [(chunk-selection c) => vector-length]
      [else (fx* (vector-length (chunk-days c)) (vector-length (chunk-times c)))]))

  (define (chunk-ref c i)
    (let ([j (if (chunk-selection c) (vector-ref (chunk-selection c) i) i)]
          [n (vector-length (chunk-times c))])
      (fx+ (fx* 86400 (vector-ref (chunk-days c) (fxquotient j n)))
           (vector-ref (chunk-times c) (fxremainder j n)))))

  ;; The first index whose instance is after wall.
  (define (chunk-after c wall)
    (let loop ([low 0] [high (chunk-count c)])
      (if (fx= low high)
          low
          (let ([middle (fxquotient (fx+ low high) 2)])
            (if (fx> (chunk-ref c middle) wall) (loop low middle) (loop (fx+ middle 1) high))))))

  ;; The year of DTSTART's interval. With BYWEEKNO it is the week year, which
  ;; around New Year is not the calendar year of the date.
  (define (interval-year rule day)
    (let-values ([(year month monthday) (civil-from-days day)])
      (cond
        [(null? (ical-recur-by-week-number rule)) year]
        [(fx< day (first-week year (ical-recur-week-start rule))) (fx- year 1)]
        [(fx>= day (first-week (fx+ year 1) (ical-recur-week-start rule))) (fx+ year 1)]
        [else year])))

  ;; For DAILY and above: a procedure from a period number to that period's
  ;; first possible day and a thunk for its chunk, or #f past year 9999.
  (define (period-source rule start date?)
    (let*-values ([(start-day) (fxdiv start 86400)]
                  [(clock) (fxmod start 86400)]
                  [(year month monthday) (civil-from-days start-day)])
      (define interval (ical-recur-interval rule))
      (define times
        (if date?
            '#(0)
            (combine (or-else (ical-recur-by-hour rule) (fxquotient clock 3600))
              (or-else (ical-recur-by-minute rule) (fxremainder (fxquotient clock 60) 60))
              (clamp-seconds (or-else (ical-recur-by-second rule) (fxremainder clock 60))))))
      (define (chunk days)
        (let ([days (sorted-unique days)])
          (make-chunk days times
            (and (pair? (ical-recur-by-set-position rule))
                 (positions (ical-recur-by-set-position rule)
                   (fx* (vector-length days) (vector-length times)))))))
      (case (ical-recur-frequency rule)
        [(yearly)
         (lambda (k)
           (let ([y (fx+ (interval-year rule start-day) (fx* k interval))])
             (if (fx> y 9999)
                 (values #f #f)
                 ;; Week 1 may begin in the year before.
                 (values (fx- (days-from-civil y 1 1) 4)
                   (lambda () (chunk (yearly-days rule y start-day)))))))]
        [(monthly)
         (lambda (k)
           (let* ([m (fx+ (fx* 12 year) (fx+ (fx- month 1) (fx* k interval)))]
                  [y (fxdiv m 12)]
                  [mm (fx+ (fxmod m 12) 1)])
             (if (fx> y 9999)
                 (values #f #f)
                 (values (days-from-civil y mm 1) (lambda () (chunk (monthly-days rule y mm start-day)))))))]
        [(weekly)
         (let ([week-0 (fx- start-day (fxmod (fx- (weekday-from-days start-day) (ical-recur-week-start rule)) 7))])
           (lambda (k)
             (let ([week (fx+ week-0 (fx* 7 (fx* k interval)))])
               (if (fx> week last-day)
                   (values #f #f)
                   (values week (lambda () (chunk (weekly-days rule week start-day))))))))]
        [else
         (lambda (k)
           (let ([day (fx+ start-day (fx* k interval))])
             (if (fx> day last-day)
                 (values #f #f)
                 (values day (lambda () (chunk (if (day-matches? rule day #t) (list day) '())))))))])))

  ;; Below DAILY a chunk is one day: the periods of the day that the interval
  ;; reaches and the BY parts allow, each expanded to the same offsets.
  (define (day-source rule start)
    (let*-values ([(frequency) (ical-recur-frequency rule)]
                  [(interval) (ical-recur-interval rule)]
                  [(unit) (case frequency [(hourly) 3600] [(minutely) 60] [else 1])]
                  [(per-day) (fxquotient 86400 unit)]
                  [(start-day) (fxdiv start 86400)]
                  [(clock) (fxmod start 86400)]
                  [(first-period) (fxdiv start unit)])
      (define (allows? items value) (or (null? items) (memv value items)))
      (define allowed
        (let loop ([i (fx- per-day 1)] [out '()])
          (if (fx< i 0)
              (list->vector out)
              (let ([t (fx* i unit)])
                (loop (fx- i 1)
                  (if (and (allows? (ical-recur-by-hour rule) (fxquotient t 3600))
                           (or (eq? frequency 'hourly)
                               (allows? (ical-recur-by-minute rule) (fxremainder (fxquotient t 60) 60)))
                           (or (not (eq? frequency 'secondly))
                               (allows? (clamp-seconds (ical-recur-by-second rule)) (fxremainder t 60))))
                      (cons i out)
                      out))))))
      (define allowed?
        (let ([bits (make-bytevector per-day 0)])
          (vector-for-each (lambda (i) (bytevector-u8-set! bits i 1)) allowed)
          (lambda (i) (fx= (bytevector-u8-ref bits i) 1))))
      (define offsets
        (let ([all (case frequency
                     [(hourly)
                      (combine '(0) (or-else (ical-recur-by-minute rule) (fxremainder (fxquotient clock 60) 60))
                        (clamp-seconds (or-else (ical-recur-by-second rule) (fxremainder clock 60))))]
                     [(minutely)
                      (combine '(0) '(0) (clamp-seconds (or-else (ical-recur-by-second rule) (fxremainder clock 60))))]
                     [else (vector 0)])])
          (if (null? (ical-recur-by-set-position rule))
              all
              (vector-map (lambda (i) (vector-ref all i))
                (positions (ical-recur-by-set-position rule) (vector-length all))))))
      (define (times-of residue)
        (let ([periods
                (if (fx< (fxquotient per-day interval) (vector-length allowed))
                    (let loop ([i residue] [out '()])
                      (if (fx>= i per-day)
                          (reverse out)
                          (loop (fx+ i interval) (if (allowed? i) (cons i out) out))))
                    (filter (lambda (i) (fx= (fxmod i interval) residue)) (vector->list allowed)))])
          (let* ([n (vector-length offsets)]
                 [out (make-vector (fx* n (length periods)))])
            (let loop ([periods periods] [k 0])
              (if (null? periods)
                  out
                  (let ([base (fx* unit (car periods))])
                    (do ([j 0 (fx+ j 1)])
                        ((fx= j n))
                      (vector-set! out (fx+ k j) (fx+ base (vector-ref offsets j))))
                    (loop (cdr periods) (fx+ k n))))))))
      ;; Days whose first period falls at the same point of the interval
      ;; share their times.
      (define cache (make-eqv-hashtable))
      (define (times day)
        (let ([residue (fxmod (fx- first-period (fx* day per-day)) interval)])
          (or (hashtable-ref cache residue #f)
              (let ([out (times-of residue)])
                (when (fx= (hashtable-size cache) 64) (hashtable-clear! cache))
                (hashtable-set! cache residue out)
                out))))
      (lambda (k)
        (let ([day (fx+ start-day k)])
          (if (or (fx> day last-day) (fx= (vector-length offsets) 0) (fx= (vector-length allowed) 0))
              (values #f #f)
              (values day
                (lambda ()
                  (let ([t (if (day-matches? rule day #t) (times day) '#())])
                    (make-chunk (if (fx= (vector-length t) 0) '#() (vector day)) t #f)))))))))

  ;; The period from which a rule without COUNT is walked: the one before
  ;; wall's.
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
                 [else (fx- day start-day)])
            1)))))

  ;; A procedure that returns the instances from low up to but not high, in
  ;; order, then #f. Start, the first instance whether the rule produces it
  ;; or not, is in wall seconds, as are low, high and until, the last wall
  ;; time an instance may have, or #f.
  (define (rule-stream rule start date? low high until)
    (let* ([source (if (memq (ical-recur-frequency rule) '(secondly minutely hourly))
                       (day-source rule start)
                       (period-source rule start date?))]
           [end (fxmin (fx* 86400 (fx+ last-day 1)) high (if until (fx+ until 1) (greatest-fixnum)))]
           ;; How many instances COUNT still allows after those walked.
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
        (let-values ([(day make) (source k)])
          (if (or (not day) (fx>= (fx* 86400 day) end))
              (finish!)
              (begin
                (set! k (fx+ k 1))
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
           (let ([wall (chunk-ref current index)])
             (set! index (fx+ index 1))
             (set! remaining (fx- remaining 1))
             (if (fx>= wall end) (finish!) wall))]
          [(next-chunk!) (next)]
          [else #f]))
      next)))
