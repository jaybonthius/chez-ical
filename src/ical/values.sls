#!chezscheme
(library (ical values)
  (export decode-value encode-value property-param weekday-names token? name-char?
    make-ical-component make-ical-property make-ical-period make-ical-time make-ical-recur)
  (import (chezscheme) (except (datetime) parse-date-time format-date-time) (ical data) (ical civil))

  (define weekday-names '#("MO" "TU" "WE" "TH" "FR" "SA" "SU"))

  (define (token? s)
    (and (fx> (string-length s) 0)
         (let loop ([i 0])
           (or (fx= i (string-length s))
               (let ([c (string-ref s i)])
                 (and (or (char<=? #\a c #\z) (char<=? #\A c #\Z) (char<=? #\0 c #\9) (char=? c #\-))
                      (loop (fx+ i 1))))))))

  (define (name-char? c)
    (or (char<=? #\a c #\z) (char<=? #\A c #\Z) (char<=? #\0 c #\9) (char=? c #\-) (char=? c #\_)))

  (define (trim-blanks s)
    (let ([blank? (lambda (i) (memv (string-ref s i) '(#\space #\tab)))])
      (let left ([start 0])
        (if (and (fx< start (string-length s)) (blank? start))
            (left (fx+ start 1))
            (let right ([end (string-length s)])
              (if (and (fx> end start) (blank? (fx- end 1)))
                  (right (fx- end 1))
                  (substring s start end)))))))

  (define (property-param params name)
    (let ([p (assoc name params)])
      (and p (pair? (cdr p)) (cadr p))))

  (define (default-type name)
    (case name
      [("COMPLETED" "CREATED" "DTSTAMP" "LAST-MODIFIED" "DTSTART" "DTEND" "DUE" "EXDATE" "RDATE"
        "RECURRENCE-ID")
       'date-time]
      [("DURATION" "TRIGGER" "REFRESH-INTERVAL") 'duration]
      [("FREEBUSY") 'period]
      [("PERCENT-COMPLETE" "PRIORITY" "REPEAT" "SEQUENCE") 'integer]
      [("GEO") 'geo]
      [("ATTENDEE" "ORGANIZER") 'cal-address]
      [("URL" "ATTACH" "TZURL" "SOURCE" "IMAGE" "CONFERENCE") 'uri]
      [("TZOFFSETFROM" "TZOFFSETTO") 'utc-offset]
      [("RRULE") 'recur]
      [("CALSCALE" "METHOD" "PRODID" "VERSION" "CATEGORIES" "CLASS" "COMMENT" "DESCRIPTION"
        "LOCATION" "RESOURCES" "STATUS" "SUMMARY" "TRANSP" "TZID" "TZNAME" "CONTACT" "RELATED-TO"
        "UID" "ACTION" "REQUEST-STATUS" "NAME" "COLOR")
       'text]
      [else #f]))

  ;; RFC 7986 gives these no default, so a writer must name their type.
  (define (names-its-type? name)
    (and (member name '("REFRESH-INTERVAL" "SOURCE" "IMAGE" "CONFERENCE")) #t))

  (define (list-valued? name)
    (and (member name '("CATEGORIES" "RESOURCES" "EXDATE" "RDATE" "FREEBUSY")) #t))

  (define (value-type-name name)
    (case (string-upcase name)
      [("BINARY") 'binary] [("BOOLEAN") 'boolean] [("CAL-ADDRESS") 'cal-address] [("DATE") 'date]
      [("DATE-TIME") 'date-time] [("DURATION") 'duration] [("FLOAT") 'float] [("INTEGER") 'integer]
      [("PERIOD") 'period] [("RECUR") 'recur] [("TEXT") 'text] [("TIME") 'time] [("URI") 'uri]
      [("UTC-OFFSET") 'utc-offset]
      [else #f]))

  ;; The limit keeps a hostile run of digits from building a bignum in
  ;; quadratic time.
  (define (digits s start end)
    (and (fx< start end) (fx<= (fx- end start) 17)
         (let loop ([i start] [n 0])
           (if (fx= i end)
               n
               (let ([c (string-ref s i)])
                 (and (char<=? #\0 c #\9)
                      (loop (fx+ i 1) (fx+ (fx* n 10) (fx- (char->integer c) 48)))))))))

  (define (signed s start end)
    (and (fx< start end)
         (case (string-ref s start)
           [(#\+) (digits s (fx+ start 1) end)]
           [(#\-) (let ([n (digits s (fx+ start 1) end)]) (and n (fx- 0 n)))]
           [else (digits s start end)])))

  (define (date-at s start)
    (let ([y (digits s start (fx+ start 4))]
          [m (digits s (fx+ start 4) (fx+ start 6))]
          [d (digits s (fx+ start 6) (fx+ start 8))])
      (and y m d (fx<= 1 m 12) (fx<= 1 d (days-in-month y m)) (make-plain-date y m d))))

  ;; A leap second is read as 59, as section 3.3.5 asks of an implementation
  ;; without them.
  (define (clock-at s start)
    (let ([h (digits s start (fx+ start 2))]
          [m (digits s (fx+ start 2) (fx+ start 4))]
          [sec (digits s (fx+ start 4) (fx+ start 6))])
      (and h m sec (fx<= h 23) (fx<= m 59) (fx<= sec 60) (vector h m (fxmin sec 59)))))

  (define (parse-date s)
    (and (fx= (string-length s) 8) (date-at s 0)))

  (define (parse-date-time s)
    (let ([n (string-length s)])
      (and (or (fx= n 15) (and (fx= n 16) (char-ci=? (string-ref s 15) #\Z)))
           (char-ci=? (string-ref s 8) #\T)
           (let ([date (date-at s 0)] [clock (clock-at s 9)])
             (and date clock
                  (let ([dt (make-plain-date-time (plain-date-year date) (plain-date-month date)
                              (plain-date-day date) (vector-ref clock 0) (vector-ref clock 1)
                              (vector-ref clock 2))])
                    (if (fx= n 16) (make-instant (date-time->wall dt) 0) dt)))))))

  ;; A DATE without VALUE=DATE, and a DATE-TIME under it, both mean what
  ;; their text says.
  (define (parse-date-or-date-time s)
    (if (fx= (string-length s) 8) (parse-date s) (parse-date-time s)))

  (define (parse-time s)
    (let ([n (string-length s)])
      (and (or (fx= n 6) (and (fx= n 7) (char-ci=? (string-ref s 6) #\Z)))
           (let ([clock (clock-at s 0)])
             (and clock
                  (%make-ical-time (make-plain-time (vector-ref clock 0) (vector-ref clock 1) (vector-ref clock 2))
                    (fx= n 7)))))))

  ;; Ten thousand years, the reach of the dates iCalendar can write, so that
  ;; adding a duration to one of them stays in range.
  (define longest-duration (* 10000 366 86400))

  (define (parse-duration s)
    (let ([n (string-length s)])
      (let*-values ([(sign i) (cond
                                [(fx= n 0) (values 1 0)]
                                [(char=? (string-ref s 0) #\-) (values -1 1)]
                                [(char=? (string-ref s 0) #\+) (values 1 1)]
                                [else (values 1 0)])])
        (and (fx< i n) (char-ci=? (string-ref s i) #\P)
             (let loop ([i (fx+ i 1)] [time? #f] [parts '()])
               (cond
                 [(fx= i n)
                  (and (pair? parts)
                       (let ([field (lambda (unit)
                                      (* sign (fold-left (lambda (sum p) (if (char=? (car p) unit) (+ sum (cdr p)) sum))
                                                0 parts)))])
                         (let ([w (field #\W)] [d (field #\D)] [h (field #\H)] [m (field #\M)] [sec (field #\S)])
                           (and (<= (abs (+ (* 604800 w) (* 86400 d) (* 3600 h) (* 60 m) sec)) longest-duration)
                                (make-span 0 0 w d h m sec 0 0 0)))))]
                 [(char-ci=? (string-ref s i) #\T) (and (not time?) (loop (fx+ i 1) #t parts))]
                 [else
                  (let digits-end ([j i])
                    (cond
                      [(and (fx< j n) (char<=? #\0 (string-ref s j) #\9)) (digits-end (fx+ j 1))]
                      [(fx= j n) #f]
                      [else
                       (let ([v (digits s i j)] [unit (char-upcase (string-ref s j))])
                         (and v (memv unit (if time? '(#\H #\M #\S) '(#\W #\D)))
                              (loop (fx+ j 1) time? (cons (cons unit v) parts))))]))]))))))

  (define (parse-utc-offset s)
    (let ([n (string-length s)])
      (and (or (fx= n 5) (fx= n 7))
           (memv (string-ref s 0) '(#\+ #\-))
           (let ([h (digits s 1 3)] [m (digits s 3 5)] [sec (if (fx= n 7) (digits s 5 7) 0)])
             (and h m sec (fx<= h 23) (fx<= m 59) (fx<= sec 59)
                  (let ([offset (fx+ (fx* 3600 h) (fx+ (fx* 60 m) sec))])
                    (if (char=? (string-ref s 0) #\-) (fx- 0 offset) offset)))))))

  (define (parse-integer s)
    (signed s 0 (string-length s)))

  (define (parse-float s)
    (let ([n (string-length s)])
      (and (fx< 0 n 64)
           (let loop ([i (if (memv (string-ref s 0) '(#\+ #\-)) 1 0)] [digit? #f] [point? #f])
             (cond
               [(fx= i n)
                (and digit? (not (char=? (string-ref s (fx- n 1)) #\.))
                     (inexact (string->number s 10)))]
               [(char<=? #\0 (string-ref s i) #\9) (loop (fx+ i 1) #t point?)]
               [(and (char=? (string-ref s i) #\.) digit? (not point?)) (loop (fx+ i 1) digit? #t)]
               [else #f])))))

  (define (split-on s separator)
    (let loop ([i (fx- (string-length s) 1)] [end (string-length s)] [parts '()])
      (cond
        [(fx< i 0) (cons (substring s 0 end) parts)]
        [(char=? (string-ref s i) separator)
         (loop (fx- i 1) i (cons (substring s (fx+ i 1) end) parts))]
        [else (loop (fx- i 1) end parts)])))

  (define (parse-text s separator)
    (let ([n (string-length s)])
      (let loop ([i 0] [start 0] [chunks '()] [parts '()])
        (define (chunk end) (if (fx= start end) chunks (cons (substring s start end) chunks)))
        (define (join chunks)
          (cond
            [(null? chunks) (string-copy "")]
            [(null? (cdr chunks)) (car chunks)]
            [else (apply string-append (reverse chunks))]))
        (cond
          [(fx= i n)
           (reverse (cons (join (chunk n)) parts))]
          [(and (char=? (string-ref s i) #\\) (fx< (fx+ i 1) n))
           (let ([next (string-ref s (fx+ i 1))])
             (case next
               [(#\\ #\; #\,) (loop (fx+ i 2) (fx+ i 1) (chunk i) parts)]
               [(#\n #\N) (loop (fx+ i 2) (fx+ i 2) (cons "\n" (chunk i)) parts)]
               [else (loop (fx+ i 2) start chunks parts)]))]
          [(and separator (char=? (string-ref s i) separator))
           (loop (fx+ i 1) (fx+ i 1) '() (cons (join (chunk i)) parts))]
          [else (loop (fx+ i 1) start chunks parts)]))))

  (define (parse-period s)
    (let ([parts (split-on s #\/)])
      (and (fx= (length parts) 2)
           (let ([start (parse-date-time (car parts))]
                 [rest (cadr parts)])
             (and start (fx> (string-length rest) 0)
                  (if (memv (string-ref rest 0) '(#\P #\p #\+ #\-))
                      (let ([d (parse-duration rest)])
                        (and d (%make-ical-period start d)))
                      (let ([end (parse-date-time rest)])
                        (and end (%make-ical-period start end)))))))))

  (define base64-alphabet "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/")

  (define (base64-value c)
    (cond
      [(char<=? #\A c #\Z) (fx- (char->integer c) 65)]
      [(char<=? #\a c #\z) (fx- (char->integer c) 71)]
      [(char<=? #\0 c #\9) (fx+ (char->integer c) 4)]
      [(char=? c #\+) 62]
      [(char=? c #\/) 63]
      [else #f]))

  (define (parse-base64 s)
    (let-values ([(port extract) (open-bytevector-output-port)])
      (let ([n (let trim ([n (string-length s)])
                 (if (and (fx> n 0) (char=? (string-ref s (fx- n 1)) #\=)) (trim (fx- n 1)) n))])
        (let loop ([i 0] [bits 0] [held 0])
          (if (fx= i n)
              (and (not (fx= (fxmod n 4) 1)) (extract))
              (let ([v (base64-value (string-ref s i))])
                (and v
                     (let ([bits (fxior (fxsll bits 6) v)] [held (fx+ held 6)])
                       (if (fx>= held 8)
                           (let ([held (fx- held 8)])
                             (put-u8 port (fxsra bits held))
                             (loop (fx+ i 1) (fxand bits (fx- (fxsll 1 held) 1)) held))
                           (loop (fx+ i 1) bits held))))))))))

  (define (parse-weekday s)
    (let ([n (string-length s)])
      (and (fx>= n 2)
           (let ([day (let scan ([i 0])
                        (cond
                          [(fx= i 7) #f]
                          [(string-ci=? (substring s (fx- n 2) n) (vector-ref weekday-names i)) (fx+ i 1)]
                          [else (scan (fx+ i 1))]))]
                 [ordinal (if (fx= n 2) 0 (and (fx<= n 5) (signed s 0 (fx- n 2))))])
             (and day ordinal
                  (or (fx= n 2) (fx<= 1 (fxabs ordinal) 53))
                  (cons ordinal day))))))

  (define (parse-numbers s low high signed?)
    (let ([items (map (lambda (part)
                        (let ([v (if signed? (signed part 0 (string-length part)) (digits part 0 (string-length part)))])
                          (and v
                               (or (fx<= low v high)
                                   (and signed? (fx<= (fx- 0 high) v (fx- 0 low))))
                               v)))
                   (split-on s #\,))])
      (and (for-all values items) items)))

  (define (rule-fault frequency count until by-day by-month-day by-year-day by-week-number)
    (cond
      [(and count until) "COUNT and UNTIL together"]
      [(and (pair? by-week-number) (not (eq? frequency 'yearly))) "BYWEEKNO outside YEARLY"]
      [(and (pair? by-year-day) (memq frequency '(daily weekly monthly)))
       "BYYEARDAY in a DAILY, WEEKLY or MONTHLY rule"]
      [(and (pair? by-month-day) (eq? frequency 'weekly)) "BYMONTHDAY in a WEEKLY rule"]
      [(and (exists (lambda (d) (not (fx= (car d) 0))) by-day)
            (or (not (memq frequency '(monthly yearly))) (pair? by-week-number)))
       "a numbered BYDAY outside a MONTHLY or YEARLY rule"]
      [else #f]))

  (define (parse-recur s)
    (define seen (make-hashtable string-hash string=?))
    (let loop ([parts (split-on s #\;)] [fields '()] [other '()])
      (define (field key default) (cond [(assq key fields) => cdr] [else default]))
      (cond
        [(null? parts)
         (let ([frequency (field 'frequency #f)])
           (cond
             [(not frequency) "a rule without FREQ"]
             [(rule-fault frequency (field 'count #f) (field 'until #f) (field 'by-day '())
                (field 'by-month-day '()) (field 'by-year-day '()) (field 'by-week-number '()))]
             [else
              (%make-ical-recur frequency (field 'until #f) (field 'count #f) (field 'interval 1)
                (field 'by-second '()) (field 'by-minute '()) (field 'by-hour '()) (field 'by-day '())
                (field 'by-month-day '()) (field 'by-year-day '()) (field 'by-week-number '())
                (field 'by-month '()) (field 'by-set-position '()) (field 'week-start 1) (reverse other))]))]
        [(string=? (trim-blanks (car parts)) "") (loop (cdr parts) fields other)]
        [else
         (let* ([part (car parts)]
                [equals (let scan ([i 0])
                      (cond
                        [(fx= i (string-length part)) #f]
                        [(char=? (string-ref part i) #\=) i]
                        [else (scan (fx+ i 1))]))])
           (if (not equals)
               "a rule part without ="
               (let* ([key (string-upcase (trim-blanks (substring part 0 equals)))]
                      [text (substring part (fx+ equals 1) (string-length part))])
                 (define (keep name value)
                   (if value
                       (loop (cdr parts) (cons (cons name value) fields) other)
                       (format "a bad ~a" key)))
                 (define (positive limit)
                   (let ([v (digits text 0 (string-length text))])
                     (and v (fx<= 1 v limit) v)))
                 (if (hashtable-ref seen key #f)
                     (format "~a twice" key)
                     (case (begin (hashtable-set! seen key #t) key)
                       [("FREQ")
                        (keep 'frequency
                          (case (string-upcase text)
                            [("SECONDLY") 'secondly] [("MINUTELY") 'minutely] [("HOURLY") 'hourly]
                            [("DAILY") 'daily] [("WEEKLY") 'weekly] [("MONTHLY") 'monthly]
                            [("YEARLY") 'yearly]
                            [else #f]))]
                       [("UNTIL") (keep 'until (parse-date-or-date-time text))]
                       [("COUNT") (keep 'count (positive 1000000000))]
                       [("INTERVAL") (keep 'interval (positive 1000000000))]
                       [("BYSECOND") (keep 'by-second (parse-numbers text 0 60 #f))]
                       [("BYMINUTE") (keep 'by-minute (parse-numbers text 0 59 #f))]
                       [("BYHOUR") (keep 'by-hour (parse-numbers text 0 23 #f))]
                       [("BYDAY")
                        (keep 'by-day
                          (let ([days (map parse-weekday (split-on text #\,))])
                            (and (for-all values days) days)))]
                       [("BYMONTHDAY") (keep 'by-month-day (parse-numbers text 1 31 #t))]
                       [("BYYEARDAY") (keep 'by-year-day (parse-numbers text 1 366 #t))]
                       [("BYWEEKNO") (keep 'by-week-number (parse-numbers text 1 53 #t))]
                       [("BYMONTH") (keep 'by-month (parse-numbers text 1 12 #f))]
                       [("BYSETPOS") (keep 'by-set-position (parse-numbers text 1 366 #t))]
                       [("WKST")
                        (keep 'week-start
                          (let ([d (parse-weekday text)]) (and d (fx= (car d) 0) (cdr d))))]
                       [else (loop (cdr parts) fields (cons (cons key text) other))])))))])))

  ;; #f means the text is not of the type, so FALSE is the symbol false until
  ;; decode-value.
  (define (decode-one type text)
    (case type
      [(text) (car (parse-text text #f))]
      [(date-time) (parse-date-or-date-time text)]
      [(date) (parse-date-or-date-time text)]
      [(duration) (parse-duration text)]
      [(period) (parse-period text)]
      [(integer) (parse-integer text)]
      [(float) (parse-float text)]
      [(geo)
       (let ([parts (split-on text #\;)])
         (and (fx= (length parts) 2)
              (let ([latitude (parse-float (car parts))] [longitude (parse-float (cadr parts))])
                (and latitude longitude (list latitude longitude)))))]
      [(utc-offset) (parse-utc-offset text)]
      [(boolean) (cond [(string-ci=? text "TRUE") #t] [(string-ci=? text "FALSE") 'false] [else #f])]
      [(time) (parse-time text)]
      [(binary) (parse-base64 text)]
      [else text]))

  (define (decode-value name params text)
    (let* ([declared (property-param params "VALUE")]
           [type (if declared (value-type-name declared) (default-type name))])
      (define (fail why) (values text (or why (format "not a ~a value" (or declared type)))))
      (cond
        [(not type) (values text #f)]
        [(eq? type 'recur)
         (let ([rule (parse-recur text)])
           (if (string? rule) (fail rule) (values rule #f)))]
        [(string=? name "REQUEST-STATUS") (values (parse-text text #\;) #f)]
        [(and (eq? type 'text) (list-valued? name)) (values (parse-text text #\,) #f)]
        [(list-valued? name)
         (let ([items (map (lambda (part) (decode-one type part)) (split-on text #\,))])
           (if (for-all values items)
               (values (map (lambda (x) (if (eq? x 'false) #f x)) items) #f)
               (fail #f)))]
        [else
         (let ([value (decode-one type text)])
           (cond
             [(eq? value 'false) (values #f #f)]
             [value (values value #f)]
             [else (fail #f)]))])))

  (define (control? c)
    (and (or (char<? c #\space) (char=? c #\delete)) (not (char=? c #\tab))))

  (define (check-line who s)
    (do ([i 0 (fx+ i 1)])
        ((fx= i (string-length s)))
      (when (control? (string-ref s i))
        (assertion-violationf who "~s holds a control character" s))))

  ;; Reading keeps a rule part it does not know whatever its name, so only
  ;; what would change the line is refused.
  (define (check-part who s separators)
    (check-line who s)
    (when (exists (lambda (c) (memv c separators)) (string->list s))
      (assertion-violationf who "~s would start another rule part" s)))

  (define (escape-text who s)
    (let-values ([(port extract) (open-string-output-port)])
      (let ([n (string-length s)])
        (do ([i 0 (fx+ i 1)])
            ((fx= i n) (extract))
          (let ([c (string-ref s i)])
            (case c
              [(#\\ #\; #\,) (put-char port #\\) (put-char port c)]
              [(#\newline) (put-string port "\\n")]
              [(#\return)
               (unless (and (fx< (fx+ i 1) n) (char=? (string-ref s (fx+ i 1)) #\newline))
                 (put-string port "\\n"))]
              [else
               (when (control? c) (assertion-violationf who "~s holds a control character" s))
               (put-char port c)]))))))

  (define (join items separator)
    (let-values ([(port extract) (open-string-output-port)])
      (let loop ([items items] [first? #t])
        (when (pair? items)
          (unless first? (put-char port separator))
          (put-string port (car items))
          (loop (cdr items) #f)))
      (extract)))

  (define (pad n width)
    (let ([s (number->string n)])
      (if (fx< (string-length s) width)
          (string-append (make-string (fx- width (string-length s)) #\0) s)
          s)))

  (define (format-date who d)
    (unless (fx<= 0 (plain-date-year d) 9999)
      (assertion-violationf who "~s is outside the years 0000 to 9999" d))
    (string-append (pad (plain-date-year d) 4) (pad (plain-date-month d) 2) (pad (plain-date-day d) 2)))

  (define (format-clock h m s) (string-append (pad h 2) (pad m 2) (pad s 2)))

  (define (format-date-time who dt)
    (string-append (format-date who (plain-date-time-date dt)) "T"
      (format-clock (plain-date-time-hour dt) (plain-date-time-minute dt) (plain-date-time-second dt))))

  (define (format-instant who i)
    (string-append (format-date-time who (wall->date-time (instant-seconds i))) "Z"))

  (define (format-duration who s)
    (unless (and (eqv? (span-years s) 0) (eqv? (span-months s) 0) (eqv? (span-milliseconds s) 0)
                 (eqv? (span-microseconds s) 0) (eqv? (span-nanoseconds s) 0))
      (assertion-violationf who "~s has units a DURATION cannot hold" s))
    (let ([w (abs (span-weeks s))] [d (abs (span-days s))] [h (abs (span-hours s))]
          [m (abs (span-minutes s))] [sec (abs (span-seconds s))])
      (let ([sign (if (negative? (span-sign s)) "-" "")])
        (cond
          [(and (> w 0) (= 0 d h m sec)) (format "~aP~aW" sign w)]
          [(= 0 w d h m sec) "PT0S"]
          [else
           (let ([d (+ d (* 7 w))])
             (string-append sign "P"
               (if (> d 0) (format "~aD" d) "")
               (if (= 0 h m sec)
                   ""
                   (string-append "T"
                     (if (> h 0) (format "~aH" h) "")
                     (if (or (> m 0) (and (> h 0) (> sec 0))) (format "~aM" m) "")
                     (if (> sec 0) (format "~aS" sec) "")))))]))))

  (define (format-utc-offset who n)
    (unless (< -86400 n 86400) (assertion-violationf who "~s is not a UTC offset in seconds" n))
    (let ([a (abs n)])
      (string-append (if (< n 0) "-" "+") (pad (quotient a 3600) 2) (pad (remainder (quotient a 60) 60) 2)
        (if (= (remainder a 60) 0) "" (pad (remainder a 60) 2)))))

  (define (format-float who x)
    (unless (and (real? x) (< (abs x) 1e15)) (assertion-violationf who "~s is not a number that can be written" x))
    (if (and (integer? x) (exact? x))
        (number->string x)
        (let ([x (inexact x)])
          (cond
            [(< (abs x) 1e-9) "0.0"]
            [(< (abs x) 1e-4)
             (let ([s (number->string (exact (round (* (abs x) 1000000000))))])
               (string-append (if (< x 0) "-" "") "0." (make-string (- 9 (string-length s)) #\0) s))]
            [else (number->string x)]))))

  (define (format-base64 bv)
    (let-values ([(port extract) (open-string-output-port)])
      (let ([n (bytevector-length bv)])
        (define (byte i) (if (fx< i n) (bytevector-u8-ref bv i) 0))
        (do ([i 0 (fx+ i 3)])
            ((fx>= i n) (extract))
          (let ([v (fxior (fxsll (byte i) 16) (fxsll (byte (fx+ i 1)) 8) (byte (fx+ i 2)))])
            (put-char port (string-ref base64-alphabet (fxsra v 18)))
            (put-char port (string-ref base64-alphabet (fxand (fxsra v 12) 63)))
            (put-char port (if (fx< (fx+ i 1) n) (string-ref base64-alphabet (fxand (fxsra v 6) 63)) #\=))
            (put-char port (if (fx< (fx+ i 2) n) (string-ref base64-alphabet (fxand v 63)) #\=)))))))

  (define (format-temporal who x)
    (cond
      [(plain-date? x) (format-date who x)]
      [(plain-date-time? x) (format-date-time who x)]
      [(instant? x) (format-instant who x)]
      [else (assertion-violationf who "~s is not a date or date-time" x)]))

  (define (format-recur who r)
    (let ([parts '()])
      (define (part! key text) (set! parts (cons (string-append key "=" text) parts)))
      (define (numbers! key items)
        (unless (null? items) (part! key (join (map number->string items) #\,))))
      (part! "FREQ" (string-upcase (symbol->string (ical-recur-frequency r))))
      (when (ical-recur-until r) (part! "UNTIL" (format-temporal who (ical-recur-until r))))
      (when (ical-recur-count r) (part! "COUNT" (number->string (ical-recur-count r))))
      (unless (eqv? (ical-recur-interval r) 1) (part! "INTERVAL" (number->string (ical-recur-interval r))))
      (numbers! "BYSECOND" (ical-recur-by-second r))
      (numbers! "BYMINUTE" (ical-recur-by-minute r))
      (numbers! "BYHOUR" (ical-recur-by-hour r))
      (unless (null? (ical-recur-by-day r))
        (part! "BYDAY"
          (join (map (lambda (d)
                       (string-append (if (fx= (car d) 0) "" (number->string (car d)))
                         (vector-ref weekday-names (fx- (cdr d) 1))))
                  (ical-recur-by-day r))
            #\,)))
      (numbers! "BYMONTHDAY" (ical-recur-by-month-day r))
      (numbers! "BYYEARDAY" (ical-recur-by-year-day r))
      (numbers! "BYWEEKNO" (ical-recur-by-week-number r))
      (numbers! "BYMONTH" (ical-recur-by-month r))
      (numbers! "BYSETPOS" (ical-recur-by-set-position r))
      (unless (eqv? (ical-recur-week-start r) 1)
        (part! "WKST" (vector-ref weekday-names (fx- (ical-recur-week-start r) 1))))
      (for-each (lambda (p)
                  (check-part who (car p) '(#\; #\=))
                  (check-part who (cdr p) '(#\;))
                  (part! (car p) (cdr p)))
        (ical-recur-other r))
      (join (reverse parts) #\;)))

  (define (type-of who name declared value)
    (cond
      [(string? value) (cond [declared] [(default-type name)] [else #f])]
      [(boolean? value) 'boolean]
      [(and (integer? value) (exact? value))
       (cond
         [(memq (or declared (default-type name)) '(utc-offset float)) => car]
         [else 'integer])]
      [(flonum? value) 'float]
      [(plain-date? value) 'date]
      [(or (plain-date-time? value) (instant? value) (zoned-date-time? value)) 'date-time]
      [(span? value) 'duration]
      [(ical-period? value) 'period]
      [(ical-time? value) 'time]
      [(ical-recur? value) 'recur]
      [(bytevector? value) 'binary]
      [else (assertion-violationf who "~s is not a property value" value)]))

  (define (encode-one who name type value)
    (case type
      [(text) (unless (string? value) (assertion-violationf who "~s is not a string" value))
       (escape-text who value)]
      [(uri cal-address #f)
       (unless (string? value) (assertion-violationf who "~s is not a string" value))
       (check-line who value)
       value]
      [(date date-time) (format-temporal who value)]
      [(duration) (unless (span? value) (assertion-violationf who "~s is not a span" value))
       (format-duration who value)]
      [(period)
       (unless (ical-period? value) (assertion-violationf who "~s is not a period" value))
       (let ([end (ical-period-end value)])
         (string-append (format-temporal who (ical-period-start value)) "/"
           (if (span? end) (format-duration who end) (format-temporal who end))))]
      [(integer)
       (unless (and (integer? value) (exact? value) (<= -2147483648 value 2147483647))
         (assertion-violationf who "~s is not an iCalendar integer" value))
       (number->string value)]
      [(float) (format-float who value)]
      [(utc-offset) (unless (and (integer? value) (exact? value))
                      (assertion-violationf who "~s is not a UTC offset in seconds" value))
       (format-utc-offset who value)]
      [(boolean) (unless (boolean? value) (assertion-violationf who "~s is not a boolean" value))
       (if value "TRUE" "FALSE")]
      [(time)
       (unless (ical-time? value) (assertion-violationf who "~s is not a time" value))
       (let ([t (ical-time-time value)])
         (string-append (format-clock (plain-time-hour t) (plain-time-minute t) (plain-time-second t))
           (if (ical-time-utc? value) "Z" "")))]
      [(recur) (unless (ical-recur? value) (assertion-violationf who "~s is not a recurrence rule" value))
       (format-recur who value)]
      [(binary) (unless (bytevector? value) (assertion-violationf who "~s is not a bytevector" value))
       (format-base64 value)]
      [else (assertion-violationf who "~s cannot be written as ~s" value type)]))

  (define (type-name type) (string-upcase (symbol->string type)))

  ;; Parameter names are those reading accepts, so that a property can be
  ;; rebuilt with the parameters it was read with.
  (define (param-name? s)
    (and (fx> (string-length s) 0) (for-all name-char? (string->list s))))

  (define (check-params who params)
    (unless (and (list? params)
                 (for-all (lambda (p)
                            (and (pair? p) (list? p) (string? (car p)) (param-name? (car p))
                                 (for-all string? (cdr p))))
                   params))
      (assertion-violationf who "~s is not a list of (name value ...) parameters" params))
    (map (lambda (p)
           (for-each (lambda (v)
                       (do ([i 0 (fx+ i 1)])
                           ((fx= i (string-length v)))
                         (let ([c (string-ref v i)])
                           (when (and (control? c) (not (char=? c #\newline)))
                             (assertion-violationf who "~s holds a control character" v)))))
             (cdr p))
           (cons (string-upcase (car p)) (map string->immutable-string (cdr p))))
      params))

  (define (set-param params name value)
    (if (assoc name params)
        (map (lambda (p) (if (string=? (car p) name) (list name value) p)) params)
        (append params (list (list name value)))))

  (define (remove-param params name)
    (remp (lambda (p) (string=? (car p) name)) params))

  ;; A reader can resolve only a name the database has, so a zone of another
  ;; name, such as a POSIX TZ string, is written as UTC.
  (define (utc-name? name)
    (or (not name) (member name '("UTC" "Etc/UTC"))
        (memv (string-ref name 0) '(#\+ #\-))
        (guard (c [(or (datetime-error? c) (i/o-error? c)) #t])
          (time-zone name)
          #f)))

  ;; A zoned date-time becomes UTC or a local time with its zone's TZID, the
  ;; two forms section 3.3.5 allows.
  (define (unzone params value)
    (let ([name (time-zone-name (zoned-date-time-time-zone value))])
      (if (utc-name? name)
          (values params (zoned-date-time-instant value))
          (values (set-param params "TZID" name) (zoned-date-time->plain-date-time value)))))

  (define (unzone-value who params value)
    (cond
      [(zoned-date-time? value) (unzone params value)]
      [(and (pair? value) (exists zoned-date-time? value))
       (unless (for-all (lambda (x)
                          (and (zoned-date-time? x)
                               (equal? (time-zone-name (zoned-date-time-time-zone x))
                                 (time-zone-name (zoned-date-time-time-zone (car value))))))
                 value)
         (assertion-violationf who "~s mixes time zones" value))
       (let loop ([items value] [params params] [out '()])
         (if (null? items)
             (values params (reverse out))
             (let-values ([(params item) (unzone params (car items))])
               (loop (cdr items) params (cons item out)))))]
      [else (values params value)]))

  ;; A TZID left from an earlier value would move a wall time to another
  ;; zone, or sit on a time that section 3.2.19 gives none.
  (define (without-stale-tzid who params value)
    (let* ([parts (lambda (x)
                    (if (ical-period? x) (list (ical-period-start x) (ical-period-end x)) (list x)))]
           [times (apply append (map parts (if (list? value) value (list value))))])
      (cond
        [(and (property-param params "TZID")
              (exists (lambda (x) (or (instant? x) (plain-date? x) (and (ical-time? x) (ical-time-utc? x))))
                times))
         (when (exists plain-date-time? times)
           (assertion-violationf who "~s mixes wall times and times that take no TZID" value))
         (remove-param params "TZID")]
        [else params])))

  (define (encode-value who name params value)
    (let*-values ([(params value) (unzone-value who params value)]
                  [(params) (without-stale-tzid who params value)])
      (let* ([declared-name (property-param params "VALUE")]
             [declared (and declared-name (value-type-name declared-name))]
             [default (default-type name)])
        ;; VALUE and ENCODING say how to read the text, so they follow the
        ;; value; on a string they are the caller's word for what it is.
        (define (finish params type text)
          (let* ([string? (string? (if (pair? value) (car value) value))]
                 [params (cond
                           [(and string? declared-name) params]
                           [(and type (or (names-its-type? name) (not (eq? type (or default 'text)))))
                            (set-param params "VALUE" (type-name type))]
                           [(and declared-name (not (eq? declared type))) (remove-param params "VALUE")]
                           [else params])]
                 [params (cond
                           [(eq? type 'binary) (set-param params "ENCODING" "BASE64")]
                           [(and (not string?) (equal? (property-param params "ENCODING") "BASE64"))
                            (remove-param params "ENCODING")]
                           [else params])])
            (values params text value)))
        (cond
          [(string=? name "GEO")
           (unless (and (list? value) (fx= (length value) 2) (for-all real? value))
             (assertion-violationf who "~s is not a latitude and longitude" value))
           (values params (join (map (lambda (x) (format-float who x)) value) #\;) value)]
          [(string=? name "REQUEST-STATUS")
           (unless (and (list? value) (pair? value) (for-all string? value))
             (assertion-violationf who "~s is not a list of strings" value))
           (values params (join (map (lambda (x) (escape-text who x)) value) #\;) value)]
          [(list-valued? name)
           (unless (and (list? value) (pair? value))
             (assertion-violationf who "~a takes a non-empty list, not ~s" name value))
           (let ([type (type-of who name declared (car value))])
             (finish params type (join (map (lambda (x) (encode-one who name type x)) value) #\,)))]
          [else
           (let ([type (type-of who name declared value)])
             (finish params type (encode-one who name type value)))]))))

  (define (check-name who name)
    (unless (and (string? name) (token? name))
      (assertion-violationf who "~s is not a name of letters, digits and hyphens" name)))

  (define make-ical-property
    (case-lambda
      [(name value) (make-ical-property name '() value)]
      [(name params value)
       (define who 'make-ical-property)
       (check-name who name)
       (let ([name (string-upcase name)])
         (let-values ([(params text value) (encode-value who name (check-params who params) value)])
           (let-values ([(read-back problem) (decode-value name params text)])
             (when problem (assertion-violationf who "~s is not a value of ~a: ~a" value name problem))
             (%make-ical-property name params read-back #f #f #f))))]))

  (define (make-ical-component name properties components)
    (define who 'make-ical-component)
    (check-name who name)
    (unless (and (list? properties) (for-all ical-property? properties))
      (assertion-violationf who "~s is not a list of properties" properties))
    (unless (and (list? components) (for-all ical-component? components))
      (assertion-violationf who "~s is not a list of components" components))
    (%make-ical-component (string-upcase name) (list-copy properties) (list-copy components) '()))

  (define (make-ical-period start end)
    (define who 'make-ical-period)
    (unless (or (plain-date-time? start) (instant? start))
      (assertion-violationf who "~s is not a date-time" start))
    (unless (or (plain-date-time? end) (instant? end) (span? end))
      (assertion-violationf who "~s is neither a date-time nor a span" end))
    (%make-ical-period start end))

  (define (make-ical-time time utc?)
    (unless (plain-time? time) (assertion-violationf 'make-ical-time "~s is not a plain time" time))
    (%make-ical-time time (and utc? #t)))

  (define (rule-part-value? name value)
    (define (within low high)
      (lambda (x) (and (fixnum? x) (fx<= low x high))))
    (define (ordinal high)
      (lambda (x) (or ((within 1 high) x) ((within (fx- 0 high) -1) x))))
    (define (list-of item?)
      (lambda (x) (and (list? x) (for-all item? x))))
    (define valid?
      (case name
        [(frequency) (lambda (x) (memq x '(secondly minutely hourly daily weekly monthly yearly)))]
        [(until) (lambda (x) (or (not x) (plain-date? x) (plain-date-time? x) (instant? x)))]
        [(count) (lambda (x) (or (not x) ((within 1 1000000000) x)))]
        [(interval) (within 1 1000000000)]
        [(by-second) (list-of (within 0 60))]
        [(by-minute) (list-of (within 0 59))]
        [(by-hour) (list-of (within 0 23))]
        [(by-day) (list-of (lambda (x) (and (pair? x) ((within -53 53) (car x)) ((within 1 7) (cdr x)))))]
        [(by-month-day) (list-of (ordinal 31))]
        [(by-year-day) (list-of (ordinal 366))]
        [(by-week-number) (list-of (ordinal 53))]
        [(by-month) (list-of (within 1 12))]
        [(by-set-position) (list-of (ordinal 366))]
        [(week-start) (within 1 7)]
        [else (list-of (lambda (x) (and (pair? x) (string? (car x)) (string? (cdr x)))))]))
    (valid? value))

  (define (make-ical-recur parts)
    (define who 'make-ical-recur)
    (define names
      '(frequency until count interval by-second by-minute by-hour by-day by-month-day by-year-day
        by-week-number by-month by-set-position week-start other))
    (unless (and (list? parts) (for-all (lambda (p) (and (pair? p) (memq (car p) names))) parts))
      (assertion-violationf who "~s is not a list of rule parts" parts))
    (for-each (lambda (p)
                (unless (rule-part-value? (car p) (cdr p))
                  (assertion-violationf who "~s is not a value of ~s" (cdr p) (car p))))
      parts)
    (let* ([field (lambda (key default) (cond [(assq key parts) => cdr] [else default]))]
           [rule (%make-ical-recur (field 'frequency #f) (field 'until #f) (field 'count #f)
                   (field 'interval 1) (field 'by-second '()) (field 'by-minute '()) (field 'by-hour '())
                   (field 'by-day '()) (field 'by-month-day '()) (field 'by-year-day '())
                   (field 'by-week-number '()) (field 'by-month '()) (field 'by-set-position '())
                   (field 'week-start 1) (field 'other '()))])
      (unless (ical-recur-frequency rule) (assertion-violationf who "~s has no frequency" parts))
      (let ([read-back (parse-recur (format-recur who rule))])
        (when (string? read-back) (assertion-violationf who "~a in ~s" read-back parts))
        (unless (equal? read-back rule)
          (assertion-violationf who "~s holds a part out of range" parts))
        read-back))))
