#!chezscheme
(library (ical data)
  (export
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
    (fields name properties components (immutable problems %ical-component-problems)))

  ;; Raw is the line as read, a string or, when it is not UTF-8, a
  ;; bytevector; #f for a property that was built.
  (define-record-type (ical-property %make-ical-property ical-property?)
    (sealed #t)
    (fields name params value
            (immutable raw %ical-property-raw)
            (immutable line %ical-property-line)
            (immutable problem %ical-property-problem)))

  (define-record-type (ical-period %make-ical-period ical-period?)
    (sealed #t)
    (fields start end))

  (define-record-type (ical-time %make-ical-time ical-time?)
    (sealed #t)
    (fields time utc?))

  (define-record-type (ical-recur %make-ical-recur ical-recur?)
    (sealed #t)
    (fields frequency until count interval by-second by-minute by-hour by-day by-month-day
            by-year-day by-week-number by-month by-set-position week-start other))

  (define-record-type (ical-problem %make-ical-problem ical-problem?)
    (sealed #t)
    (fields line name message))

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
