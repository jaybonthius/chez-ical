(import (chezscheme) (datetime) (ical) (test) (helpers))

(define (from y m d) (make-plain-date y m d))

(define (described cal)
  (map (lambda (o)
         (list (time-string (ical-occurrence-start o)) (time-string (ical-occurrence-end o))
           (ical-value (ical-occurrence-component o) "SUMMARY")))
    (if cal (ical-occurrences cal (from 2025 1 1) (from 2028 1 1) berlin) '())))

(define (sorted described-instances)
  (list-sort (lambda (a b) (string<? (format "~s" a) (format "~s" b))) described-instances))

(define (split cal rid)
  (ical-split-series cal "s" rid "t"))

(define (check-split-at cal n)
  (let* ([all (ical-occurrences cal (from 2025 1 1) (from 2028 1 1) berlin)]
         [o (list-ref all n)])
    (let-values ([(before after) (split cal (ical-occurrence-recurrence-id o))])
      (check-equal? (described cal) (append (described before) (described after)))
      (values before after))))

(define (check-split cal)
  (let ([n (length (ical-occurrences cal (from 2025 1 1) (from 2028 1 1) berlin))])
    (do ([i 0 (+ i 1)]) ((= i (min n 12)))
      (check-split-at cal i))))

(define (series rule . more)
  (apply calendar
    "BEGIN:VEVENT" "UID:s" "SUMMARY:s" "DTSTART;TZID=Europe/Berlin:20260105T100000"
    "DTEND;TZID=Europe/Berlin:20260105T113000" rule
    (append more (list "END:VEVENT"))))

(define (event-series . content)
  (apply calendar "BEGIN:VEVENT" "UID:s" "SUMMARY:s" (append content (list "END:VEVENT"))))

(define (override rid-line start-line summary)
  (list "BEGIN:VEVENT" "UID:s" (string-append "SUMMARY:" summary) rid-line start-line "END:VEVENT"))

(define (with-overrides cal . overrides)
  (fold-left
    (lambda (cal o)
      (ical-add-component cal (car (ical-find-components (apply calendar o) "VEVENT"))))
    cal overrides))

(define (event-of cal) (car (ical-find-components cal "VEVENT")))

(define (text cal name)
  (let ([p (ical-find-property (event-of cal) name)])
    (and p (let* ([s (ical->string (make-ical-component "X" (list p) '()))])
             (substring s 9 (- (string-length s) 9))))))

(define (at y m d h) (make-plain-date-time y m d h 0))

(test "a counted series keeps the count in two"
  (let-values ([(before after) (check-split-at (series "RRULE:FREQ=WEEKLY;COUNT=6") 2)])
    (check-equal? "RRULE:FREQ=WEEKLY;COUNT=2" (text before "RRULE"))
    (check-equal? "RRULE:FREQ=WEEKLY;COUNT=4" (text after "RRULE"))
    (check-equal? "DTSTART;TZID=Europe/Berlin:20260119T100000" (text after "DTSTART"))
    (check-equal? "DTEND;TZID=Europe/Berlin:20260119T113000" (text after "DTEND"))
    (check-equal? "UID:s" (text before "UID"))
    (check-equal? "UID:t" (text after "UID"))))

(test "an endless series gets UNTIL before the instance"
  (let-values ([(before after) (split (series "RRULE:FREQ=WEEKLY") (at 2026 1 19 10))])
    (check-equal? "RRULE:FREQ=WEEKLY;UNTIL=20260119T085959Z" (text before "RRULE"))
    (check-equal? "RRULE:FREQ=WEEKLY" (text after "RRULE"))
    (check-equal? 2 (length (described before)))))

(test "splitting at the first instance leaves the series whole"
  (let ([cal (series "RRULE:FREQ=WEEKLY;COUNT=3")])
    (let-values ([(before after) (split cal (at 2026 1 5 10))])
      (check-equal? #f before)
      (check-equal? cal after))))

(test "the halves have the instances of the whole"
  (for-each check-split
    (list (series "RRULE:FREQ=DAILY;COUNT=10")
          (series "RRULE:FREQ=DAILY;UNTIL=20260120T090000Z")
          (series "RRULE:FREQ=WEEKLY;INTERVAL=2;BYDAY=MO,WE,FR;WKST=SU;COUNT=12")
          (series "RRULE:FREQ=MONTHLY;BYDAY=MO,TU,WE,TH,FR;BYSETPOS=-1;COUNT=8")
          (series "RRULE:FREQ=YEARLY;BYMONTH=1,3;BYMONTHDAY=5;COUNT=5")
          (series "RRULE:FREQ=HOURLY;INTERVAL=7;COUNT=15")
          (series "RRULE:FREQ=WEEKLY;COUNT=8" "EXDATE;TZID=Europe/Berlin:20260112T100000,20260202T100000"
            "RDATE;TZID=Europe/Berlin:20260107T120000,20260304T120000")
          (series "RRULE:FREQ=WEEKLY;COUNT=8" "EXDATE;VALUE=DATE:20260126")
          (series "RDATE;TZID=Europe/Berlin:20260107T120000,20260114T120000,20260121T120000")
          (with-overrides (series "RRULE:FREQ=WEEKLY;COUNT=8")
            (override "RECURRENCE-ID;TZID=Europe/Berlin:20260112T100000" "DTSTART;TZID=Europe/Berlin:20260113T100000" "one")
            (override "RECURRENCE-ID;TZID=Europe/Berlin:20260209T100000" "DTSTART;TZID=Europe/Berlin:20260210T100000" "two"))
          (with-overrides (series "RRULE:FREQ=WEEKLY;COUNT=10")
            (override "RECURRENCE-ID;TZID=Europe/Berlin;RANGE=THISANDFUTURE:20260119T100000"
              "DTSTART;TZID=Europe/Berlin:20260120T150000" "later")
            (override "RECURRENCE-ID;TZID=Europe/Berlin:20260202T100000" "DTSTART;TZID=Europe/Berlin:20260201T090000" "single"))
          (event-series "DTSTART;VALUE=DATE:20260105" "RRULE:FREQ=WEEKLY;UNTIL=20260316")
          (event-series "DTSTART:20260105T100000Z" "RRULE:FREQ=DAILY;COUNT=5")
          (event-series "DTSTART:20260105T100000" "RRULE:FREQ=DAILY;UNTIL=20260111T100000"))))

(test "a THISANDFUTURE override before the split goes on after it"
  (let ([cal (with-overrides (series "RRULE:FREQ=WEEKLY;COUNT=6")
               (override "RECURRENCE-ID;TZID=Europe/Berlin;RANGE=THISANDFUTURE:20260112T100000"
                 "DTSTART;TZID=Europe/Berlin:20260112T140000" "later"))])
    (let-values ([(before after) (check-split-at cal 3)])
      (check-equal? 2 (length (ical-find-components after "VEVENT"))))))

(test "the halves keep what else the calendar holds"
  (let* ([cal (ical-set-property (series "RRULE:FREQ=WEEKLY;COUNT=3") (make-ical-property "NAME" "Club"))]
         [cal (ical-add-component cal (make-ical-component "VTIMEZONE" (list (make-ical-property "TZID" "Z")) '()))]
         [cal (ical-add-component cal
                 (event-of (calendar "BEGIN:VEVENT" "UID:other" "DTSTART:20260105T100000Z" "END:VEVENT")))])
    (let-values ([(before after) (split cal (at 2026 1 12 10))])
      (check-equal? "Club" (ical-value before "NAME"))
      (check-equal? "Club" (ical-value after "NAME"))
      (check-equal? '("VEVENT" "VTIMEZONE" "VEVENT") (map ical-component-name (ical-component-components before)))
      (check-equal? '("VTIMEZONE" "VEVENT") (map ical-component-name (ical-component-components after))))))

(test "a series with a time that cannot be read is split like any other"
  (check-split (series "RRULE:FREQ=WEEKLY;COUNT=4" "DUE:20261131T000000"))
  (check-split
    (calendar "BEGIN:VEVENT" "UID:s" "SUMMARY:s" "DTSTART:20260105T100000Z" "DTEND:20261131T000000Z"
      "RRULE:FREQ=WEEKLY;COUNT=4" "END:VEVENT"
      "BEGIN:VEVENT" "UID:s" "SUMMARY:later" "RECURRENCE-ID;RANGE=THISANDFUTURE:20260112T100000Z"
      "DTSTART:20260112T110000Z" "DTEND:20261131T000000Z" "END:VEVENT"))
  (check-split
    (with-overrides (series "RRULE:FREQ=WEEKLY;COUNT=4")
      (override "RECURRENCE-ID;TZID=Europe/Berlin;RANGE=THISANDFUTURE:20260112T100000" "DTSTART:20261131T000000" "bad"))))

(test "a rule below DAILY split where a clock's gap reorders its local times"
  ;; New York skips 02:00 to 03:00 on 8 March 2026, so the rule's 02:30 comes
  ;; after its 03:15.
  (for-each
    (lambda (rule)
      (let* ([cal (event-series "DTSTART;TZID=America/New_York:20260308T010000" rule)]
             [whole (ical-occurrences cal (from 2026 3 1) (from 2026 4 1) berlin)])
        (check-equal? 6 (length whole))
        (for-each
          (lambda (o)
            (let-values ([(before after) (split cal (ical-occurrence-recurrence-id o))])
              (check-equal? (list rule (described cal))
                (list rule (sorted (append (described before) (described after)))))))
          whole)))
    '("RRULE:FREQ=MINUTELY;INTERVAL=45;COUNT=6" "RRULE:FREQ=MINUTELY;INTERVAL=45;UNTIL=20260308T084500Z")))

(test "the carried change starts at the earliest instant, not the earliest local time"
  ;; Berlin skips 02:00 to 03:00 on 29 March 2026: the rule's 02:45 is read as
  ;; 03:45, after its 03:30.
  (let ([cal (with-overrides
               (event-series "DTSTART;TZID=Europe/Berlin:20260329T020000" "RRULE:FREQ=MINUTELY;INTERVAL=45;COUNT=12")
               (override "RECURRENCE-ID;TZID=Europe/Berlin;RANGE=THISANDFUTURE:20260328T020000"
                 "DTSTART;TZID=Europe/Berlin:20260327T020000" "earlier"))])
    (let-values ([(before after) (split cal (make-plain-date-time 2026 3 29 3 30))])
      (check-equal? (sorted (described cal)) (sorted (append (described before) (described after)))))))

(test "the carried change goes on the local time expansion lists, of two that name one instant"
  ;; 02:00 and 03:00 are one instant in Berlin on 29 March 2026.
  (let ([cal (with-overrides
               (event-series "DTSTART;TZID=Europe/Berlin:20260328T020000" "RRULE:FREQ=DAILY;BYHOUR=2,3;COUNT=8")
               (override "RECURRENCE-ID;TZID=Europe/Berlin;RANGE=THISANDFUTURE:20260328T020000"
                 "DTSTART;TZID=Europe/Berlin:20260330T020000" "moved"))])
    (let-values ([(before after) (split cal (make-plain-date-time 2026 3 29 2 0))])
      (check-equal? (sorted (described cal)) (sorted (append (described before) (described after)))))))

(test "a split rebuilds lists that mix wall times, UTC times and dates"
  (check-split (series "RRULE:FREQ=WEEKLY;COUNT=8"
                 "EXDATE;TZID=Europe/Berlin:20260112T100000,20260119T090000Z,20260126,20260216T100000"))
  (check-split (series "RRULE:FREQ=WEEKLY;COUNT=4"
                 "RDATE;TZID=Europe/Berlin;VALUE=PERIOD:20260107T120000/20260107T130000Z,20260121T100000Z/20260121T120000,20260204T120000/PT2H")))

(test "a split keeps rule parts and parameters whose names are not tokens"
  (check-split (series "RRULE:FREQ=WEEKLY;COUNT=4;X_A=1;MY PART=2"))
  (check-split
    (calendar "BEGIN:VEVENT" "UID;X_A=1:s" "SUMMARY:s" "DTSTART;X_A=1:20260105T100000Z" "DTEND;X_A=1:20260105T110000Z"
      "RRULE;X_A=1:FREQ=WEEKLY;COUNT=4" "EXDATE;X_A=1:20260112T100000Z,20260119T100000Z" "END:VEVENT")))

(test "what is no instance raises"
  (check-raises assertion-violation? (split (series "RRULE:FREQ=WEEKLY") (at 2026 1 6 10)))
  (check-raises assertion-violation? (split (series "RRULE:FREQ=WEEKLY") (make-plain-date 2026 1 12)))
  (check-raises assertion-violation? (ical-split-series (series "RRULE:FREQ=WEEKLY") "nobody" (at 2026 1 12 10) "t"))
  (check-raises assertion-violation? (split (event-series "DTSTART:20260105T100000Z") (at 2026 1 5 10))))

(define (utc-override rid start . more)
  (list "BEGIN:VEVENT" "UID:s" (string-append "SUMMARY:" (if (pair? more) (car more) "single"))
    (string-append "RECURRENCE-ID" rid) (string-append "DTSTART:" start) "END:VEVENT"))

(define (daily . lines)
  (apply event-series "DTSTART:20260301T090000Z" "RRULE:FREQ=DAILY;COUNT=8" lines))

(define (check-split-on cal day)
  (let-values ([(before after) (split cal (make-instant (instant-seconds (iso8601->instant (string-append day "T09:00:00Z"))) 0))])
    (check-equal? (described cal) (append (described before) (described after)))))

(test "the carried change does not bring back an excluded instance"
  (let ([cal (with-overrides (daily "EXDATE:20260305T090000Z")
               (utc-override ";RANGE=THISANDFUTURE:20260302T090000Z" "20260302T100000Z" "later")
               (utc-override ":20260304T090000Z" "20260304T120000Z"))])
    (check-split-on cal "2026-03-04")
    (check-split-on cal "2026-03-05")))

(test "a later THISANDFUTURE override still takes over after a split"
  (check-split-on
    (with-overrides (daily)
      (utc-override ";RANGE=THISANDFUTURE:20260302T090000Z" "20260302T100000Z" "first")
      (utc-override ":20260304T090000Z" "20260304T120000Z")
      (utc-override ";RANGE=THISANDFUTURE:20260305T090000Z" "20260305T160000Z" "second"))
    "2026-03-04"))

(test "RDATE instances after the split keep the change"
  (check-split-on
    (with-overrides
      (event-series "DTSTART:20260301T090000Z" "RDATE:20260302T090000Z,20260304T090000Z,20260306T090000Z")
      (utc-override ";RANGE=THISANDFUTURE:20260302T090000Z" "20260302T100000Z" "later")
      (utc-override ":20260304T090000Z" "20260304T120000Z"))
    "2026-03-04")
  (check-split-on
    (with-overrides
      (event-series "DTSTART:20260301T090000Z" "RRULE:FREQ=WEEKLY;COUNT=3"
        "RDATE:20260303T090000Z,20260305T090000Z")
      (utc-override ";RANGE=THISANDFUTURE:20260302T090000Z" "20260303T100000Z" "later")
      (utc-override ":20260303T090000Z" "20260303T120000Z"))
    "2026-03-03"))

(test "a split keeps the length of an instance that ends at a local time that occurs twice"
  ;; Berlin's clocks go back on 25 October 2026, so 02:00 occurs twice.
  (for-each
    (lambda (end)
      (let ([cal (calendar "BEGIN:VEVENT" "UID:s" "SUMMARY:s" "DTSTART;TZID=Europe/Berlin:20261018T030000" end
                   "RRULE:FREQ=DAILY;COUNT=8" "END:VEVENT")])
        (check-split cal)
        (let-values ([(before after) (split cal (make-plain-date-time 2026 10 24 3 0))])
          ;; From after the end of the instance before the split.
          (let ([at (make-plain-date-time 2026 10 24 3 30)])
            (check-equal? (occurrence-strings (ical-occurrences cal at (from 2026 10 25) berlin))
              (occurrence-strings (ical-occurrences after at (from 2026 10 25) berlin)))))))
    '("DTEND;TZID=Europe/Berlin:20261019T030000" "DTEND;TZID=Europe/London:20261019T020000")))

;; Random series with exceptions of every kind, split at each instance.
(define (random-element v) (vector-ref v (random (vector-length v))))

(define (random-series)
  (define zone (random-element '#("Z" "Europe/Berlin" "date" "floating" "America/New_York")))
  (define month (random-element '#(3 3 10 11 1)))
  (define first (+ 1 (random 20)))
  (define hour (random-element '#(1 2 3 9 23)))
  (define (value day h)
    (let ([d (format "2026~2,'0d~2,'0d" month day)])
      (cond
        [(string=? zone "date") (cons ";VALUE=DATE" d)]
        [(string=? zone "Z") (cons "" (format "~aT~2,'0d0000Z" d h))]
        [(string=? zone "floating") (cons "" (format "~aT~2,'0d0000" d h))]
        [else (cons (string-append ";TZID=" zone) (format "~aT~2,'0d0000" d h))])))
  (define (line name day h)
    (let ([v (value day h)]) (string-append name (car v) ":" (cdr v))))
  (define (nearby) (min 28 (+ first (random 9))))
  (define rule
    (random-element
      (vector "FREQ=DAILY;COUNT=8" "FREQ=DAILY;INTERVAL=2;COUNT=5" "FREQ=WEEKLY;BYDAY=MO,WE,FR;COUNT=7"
        "FREQ=DAILY" #f)))
  (define master
    (append (list "BEGIN:VEVENT" "UID:s" "SUMMARY:s" (line "DTSTART" first hour))
      (if rule
          (list (string-append "RRULE:" rule
                  (if (string=? rule "FREQ=DAILY")
                      (format ";UNTIL=2026~2,'0d28~a" month
                        (cond [(string=? zone "date") ""] [(string=? zone "floating") "T235959"] [else "T235959Z"]))
                      "")))
          '())
      (if (or (not rule) (= (random 3) 0))
          (list (let ([a (value (nearby) hour)] [b (value (nearby) (random-element (vector hour 12))) ])
                  (string-append "RDATE" (car a) ":" (cdr a) "," (cdr b))))
          '())
      (if (= (random 2) 0) (list (line "EXDATE" (nearby) hour)) '())
      (list "END:VEVENT")))
  (define (override n)
    (let ([day (nearby)])
      (list "BEGIN:VEVENT" "UID:s" (format "SUMMARY:o~a" n)
        (let ([v (value day hour)])
          (string-append "RECURRENCE-ID" (car v) (if (= (random 2) 0) ";RANGE=THISANDFUTURE" "") ":" (cdr v)))
        (line "DTSTART" (max 1 (+ day (- (random 3) 1))) (random-element (vector hour 0 15)))
        "END:VEVENT")))
  (append (list master)
    (let loop ([n (random 4)] [used '()] [out '()])
      (if (= n 0)
          out
          (let* ([o (override n)] [rid (list-ref o 3)] [day (substring rid (- (string-length rid) 7) (string-length rid))])
            (loop (- n 1) (cons day used) (if (member day used) out (cons o out))))))))

(test "random series split at every instance keep their instances"
  (random-seed 7)
  (let loop ([i 0] [failures 0])
    (when (and (< i 1500) (< failures 4))
      (let* ([parts (random-series)]
             [cal (apply calendar (apply append parts))]
             [whole (ical-occurrences cal (from 2025 1 1) (from 2028 1 1) berlin)]
             [ids (let unique ([ids (filter values (map ical-occurrence-recurrence-id whole))] [out '()])
                    (cond [(null? ids) (reverse out)]
                          [(member (car ids) out) (unique (cdr ids) out)]
                          [else (unique (cdr ids) (cons (car ids) out))]))])
        (let split-loop ([ids ids] [failures failures])
          (if (or (null? ids) (>= failures 4))
              (loop (+ i 1) failures)
              (let ([parts-of
                      ;; A recurrence id that no rule or RDATE gives belongs to a
                      ;; stray override, which is no place to split at.
                      (guard (c [(assertion-violation? c) #f])
                        (let-values ([(before after) (split cal (car ids))])
                          (sorted (append (described before) (described after)))))])
                (if (and parts-of (not (equal? parts-of (sorted (described cal)))))
                    (begin
                      (check-equal? (list (apply append parts) (time-string (car ids)) (sorted (described cal)))
                        (list (apply append parts) (time-string (car ids)) parts-of))
                      (split-loop (cdr ids) (+ failures 1)))
                    (split-loop (cdr ids) failures)))))))))
