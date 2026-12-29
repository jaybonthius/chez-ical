#!chezscheme
(library (ical data)
  (export define-checked-accessors
    component-property component-value
    ical-component? %make-ical-component ical-component-name ical-component-properties
    ical-component-components %ical-component-problems

    ical-property? %make-ical-property ical-property-name ical-property-params ical-property-value
    %ical-property-raw %ical-property-line %ical-property-problem

    ical-period? %make-ical-period ical-period-start ical-period-end
    ical-time? %make-ical-time ical-time-time ical-time-utc?

    ical-recur? %make-ical-recur ical-recur-frequency ical-recur-until ical-recur-count
    ical-recur-interval ical-recur-by-second ical-recur-by-minute ical-recur-by-hour
    ical-recur-by-day ical-recur-by-month-day ical-recur-by-year-day ical-recur-by-week-number
    ical-recur-by-month ical-recur-by-set-position ical-recur-week-start ical-recur-other

    ical-problem? %make-ical-problem ical-problem-line ical-problem-name ical-problem-message

    &ical ical-error? &ical-not-calendar ical-not-calendar-error? ical-not-calendar-error-line
    &ical-unsupported ical-unsupported-error? raise-not-calendar raise-unsupported)
  (import (chezscheme))

  ;; Problems are what reading found, so two components that differ only in
  ;; them are equal.
  (define-record-type (ical-component %make-ical-component ical-component?)
    (sealed #t)
    (fields (immutable name %component-name) (immutable properties %component-properties)
            (immutable components %component-components) (immutable problems %ical-component-problems)))

  ;; Raw is the line as read, a string or, when it is not UTF-8, a
  ;; bytevector; #f for a property that was built.
  (define-record-type (ical-property %make-ical-property ical-property?)
    (sealed #t)
    (fields (immutable name %property-name) (immutable params %property-params)
            (immutable value %property-value)
            (immutable raw %ical-property-raw)
            (immutable line %ical-property-line)
            (immutable problem %ical-property-problem)))

  (define-record-type (ical-period %make-ical-period ical-period?)
    (sealed #t)
    (fields (immutable start %period-start) (immutable end %period-end)))

  (define-record-type (ical-time %make-ical-time ical-time?)
    (sealed #t)
    (fields (immutable time %time-time) (immutable utc? %time-utc?)))

  (define-record-type (ical-recur %make-ical-recur ical-recur?)
    (sealed #t)
    (fields (immutable frequency %recur-frequency) (immutable until %recur-until)
            (immutable count %recur-count) (immutable interval %recur-interval)
            (immutable by-second %recur-by-second) (immutable by-minute %recur-by-minute)
            (immutable by-hour %recur-by-hour) (immutable by-day %recur-by-day)
            (immutable by-month-day %recur-by-month-day) (immutable by-year-day %recur-by-year-day)
            (immutable by-week-number %recur-by-week-number) (immutable by-month %recur-by-month)
            (immutable by-set-position %recur-by-set-position) (immutable week-start %recur-week-start)
            (immutable other %recur-other)))

  (define-record-type (ical-problem %make-ical-problem ical-problem?)
    (sealed #t)
    (fields (immutable line %problem-line) (immutable name %problem-name)
            (immutable message %problem-message)))

  ;; Record accessors check their argument only below optimize-level 3;
  ;; these check it at every level.
  (define-syntax define-checked-accessors
    (syntax-rules ()
      [(_ predicate (name raw) ...)
       (begin
         (define (name x)
           (unless (predicate x) (assertion-violationf 'name "~s is not of the type" x))
           (raw x))
         ...)]))

  (define-checked-accessors ical-component?
    (ical-component-name %component-name) (ical-component-properties %component-properties)
    (ical-component-components %component-components))

  (define-checked-accessors ical-property?
    (ical-property-name %property-name) (ical-property-params %property-params)
    (ical-property-value %property-value))

  (define-checked-accessors ical-period?
    (ical-period-start %period-start) (ical-period-end %period-end))

  (define-checked-accessors ical-time?
    (ical-time-time %time-time) (ical-time-utc? %time-utc?))

  (define-checked-accessors ical-recur?
    (ical-recur-frequency %recur-frequency) (ical-recur-until %recur-until)
    (ical-recur-count %recur-count) (ical-recur-interval %recur-interval)
    (ical-recur-by-second %recur-by-second) (ical-recur-by-minute %recur-by-minute)
    (ical-recur-by-hour %recur-by-hour) (ical-recur-by-day %recur-by-day)
    (ical-recur-by-month-day %recur-by-month-day) (ical-recur-by-year-day %recur-by-year-day)
    (ical-recur-by-week-number %recur-by-week-number) (ical-recur-by-month %recur-by-month)
    (ical-recur-by-set-position %recur-by-set-position) (ical-recur-week-start %recur-week-start)
    (ical-recur-other %recur-other))

  (define-checked-accessors ical-problem?
    (ical-problem-line %problem-line) (ical-problem-name %problem-name)
    (ical-problem-message %problem-message))

  (define (component-property component name)
    (find (lambda (p) (string=? (%property-name p) name)) (%component-properties component)))

  (define (component-value component name)
    (let ([p (component-property component name)])
      (and p (%property-value p))))

  (define-condition-type &ical &error make-ical-error ical-error?)

  (define-condition-type &ical-not-calendar &ical
    make-ical-not-calendar-error ical-not-calendar-error?
    (line ical-not-calendar-error-line))

  (define-condition-type &ical-unsupported &ical make-ical-unsupported-error ical-unsupported-error?)

  (define (raise-not-calendar line)
    (raise (condition (make-ical-not-calendar-error line) (make-who-condition 'ical-read)
             (make-message-condition "no iCalendar object in the input")
             (make-irritants-condition (list 'line line)))))

  (define (raise-unsupported who message . irritants)
    (raise (condition (make-ical-unsupported-error) (make-who-condition who)
             (make-message-condition message) (make-irritants-condition irritants))))

  (define-syntax define-equality
    (syntax-rules ()
      [(_ type accessor ...)
       (begin
         (record-type-equal-procedure (record-type-descriptor type)
           (lambda (a b equal?) (and (equal? (accessor a) (accessor b)) ...)))
         (record-type-hash-procedure (record-type-descriptor type)
           (lambda (x hash) (fold-left (lambda (h v) (fxlogxor (fx* (fxlogand h #xFFFFFF) 31) v)) 17
                              (list (hash (accessor x)) ...)))))]))

  (define-equality ical-component ical-component-name ical-component-properties ical-component-components)
  (define-equality ical-property ical-property-name ical-property-params ical-property-value)
  (define-equality ical-period ical-period-start ical-period-end)
  (define-equality ical-time ical-time-time ical-time-utc?)
  (define-equality ical-recur ical-recur-frequency ical-recur-until ical-recur-count ical-recur-interval
    ical-recur-by-second ical-recur-by-minute ical-recur-by-hour ical-recur-by-day
    ical-recur-by-month-day ical-recur-by-year-day ical-recur-by-week-number ical-recur-by-month
    ical-recur-by-set-position ical-recur-week-start ical-recur-other)
  (define-equality ical-problem ical-problem-line ical-problem-name ical-problem-message))
