#!chezscheme
(library (ical)
  (export ical-read ical-write ical->bytevector ical->string

          ical-component? make-ical-component ical-component-name ical-component-properties
          ical-component-components ical-find-property ical-find-properties ical-find-components
          ical-value ical-set-property ical-add-property ical-remove-properties ical-add-component
          ical-remove-component ical-replace-component

          ical-property? make-ical-property ical-property-name ical-property-params
          ical-property-value ical-property-param

          make-ical-period ical-period? ical-period-start ical-period-end
          make-ical-time ical-time? ical-time-time ical-time-utc?
          ical-recur make-ical-recur ical-recur? ical-recur-frequency ical-recur-until
          ical-recur-count ical-recur-interval ical-recur-by-second ical-recur-by-minute
          ical-recur-by-hour ical-recur-by-day ical-recur-by-month-day ical-recur-by-year-day
          ical-recur-by-week-number ical-recur-by-month ical-recur-by-set-position
          ical-recur-week-start ical-recur-other

          ical-property-time ical-vtimezone

          ical-occurrences ical-occurrence-generator ical-occurrence? ical-occurrence-component
          ical-occurrence-calendar ical-occurrence-start ical-occurrence-end
          ical-occurrence-recurrence-id ical-occurrence-tzid ical-split-series

          ical-problems ical-problem? ical-problem-line ical-problem-name ical-problem-message
          ical-error? ical-not-calendar-error? ical-not-calendar-error-line
          ical-unsupported-error?)
  (import (chezscheme) (only (datetime) plain-date?) (ical data) (ical values) (ical read) (ical write)
    (ical zone) (ical expand) (ical split))

  ;; (ical-recur [frequency 'weekly] [interval 2] [by-day '((0 . 1))])
  ;; names each part it sets, so a misspelt one fails where the form is
  ;; written.
  (define-syntax ical-recur
    (lambda (x)
      (define parts
        '(frequency until count interval by-second by-minute by-hour by-day by-month-day by-year-day
          by-week-number by-month by-set-position week-start other))
      (syntax-case x ()
        [(_ [part value] ...)
         (let loop ([names (map syntax->datum #'(part ...))] [forms #'(part ...)])
           (cond
             [(null? names) #'(make-ical-recur (list (cons 'part value) ...))]
             [(not (memq (car names) parts))
              (syntax-violation 'ical-recur (format "not one of ~s" parts) x (car forms))]
             [(memq (car names) (cdr names))
              (syntax-violation 'ical-recur "a part given twice" x (car forms))]
             [else (loop (cdr names) (cdr forms))]))]
        [_ (syntax-violation 'ical-recur "expected (ical-recur [part value] ...)" x)])))

  (define (ical->bytevector components)
    (let-values ([(port extract) (open-bytevector-output-port)])
      (ical-write components port)
      (extract)))

  ;; A line that was not UTF-8 is replaced here; ical->bytevector keeps it.
  (define (ical->string components)
    (utf8->string (ical->bytevector components)))

  (define (check-component who x)
    (unless (ical-component? x) (assertion-violationf who "~s is not a component" x)))

  (define (check-name who x)
    (unless (string? x) (assertion-violationf who "~s is not a name" x)))

  (define (check-property who x)
    (unless (ical-property? x) (assertion-violationf who "~s is not a property" x)))

  (define (ical-find-properties component name)
    (check-component 'ical-find-properties component)
    (check-name 'ical-find-properties name)
    (filter (lambda (p) (string-ci=? (ical-property-name p) name)) (ical-component-properties component)))

  (define (ical-find-property component name)
    (check-component 'ical-find-property component)
    (check-name 'ical-find-property name)
    (find (lambda (p) (string-ci=? (ical-property-name p) name)) (ical-component-properties component)))

  (define (ical-find-components component name)
    (check-component 'ical-find-components component)
    (check-name 'ical-find-components name)
    (filter (lambda (c) (string-ci=? (ical-component-name c) name)) (ical-component-components component)))

  (define ical-value
    (case-lambda
      [(component name) (ical-value component name #f)]
      [(component name default)
       (let ([p (ical-find-property component name)])
         (if p (ical-property-value p) default))]))

  (define (ical-property-param property name)
    (check-property 'ical-property-param property)
    (check-name 'ical-property-param name)
    (property-param (ical-property-params property) (string-upcase name)))

  (define (rebuild component properties components)
    (make-ical-component (ical-component-name component) properties components))

  (define (ical-set-property component property)
    (check-component 'ical-set-property component)
    (check-property 'ical-set-property property)
    (let loop ([rest (ical-component-properties component)] [out '()] [placed? #f])
      (cond
        [(null? rest)
         (rebuild component (reverse (if placed? out (cons property out)))
           (ical-component-components component))]
        [(string=? (ical-property-name (car rest)) (ical-property-name property))
         (loop (cdr rest) (if placed? out (cons property out)) #t)]
        [else (loop (cdr rest) (cons (car rest) out) placed?)])))

  (define (ical-add-property component property)
    (check-component 'ical-add-property component)
    (check-property 'ical-add-property property)
    (rebuild component (append (ical-component-properties component) (list property))
      (ical-component-components component)))

  (define (ical-remove-properties component name)
    (check-component 'ical-remove-properties component)
    (check-name 'ical-remove-properties name)
    (rebuild component
      (remp (lambda (p) (string-ci=? (ical-property-name p) name)) (ical-component-properties component))
      (ical-component-components component)))

  (define (ical-add-component component child)
    (check-component 'ical-add-component component)
    (check-component 'ical-add-component child)
    (rebuild component (ical-component-properties component)
      (append (ical-component-components component) (list child))))

  ;; Child is the very component, as ical-find-components gives it.
  (define (ical-remove-component component child)
    (check-component 'ical-remove-component component)
    (unless (memq child (ical-component-components component))
      (assertion-violationf 'ical-remove-component "~s is not a component of ~s" child component))
    (rebuild component (ical-component-properties component) (remq child (ical-component-components component))))

  (define (ical-replace-component component old new)
    (check-component 'ical-replace-component component)
    (check-component 'ical-replace-component new)
    (unless (memq old (ical-component-components component))
      (assertion-violationf 'ical-replace-component "~s is not a component of ~s" old component))
    (rebuild component (ical-component-properties component)
      (map (lambda (c) (if (eq? c old) new c)) (ical-component-components component))))

  ;; Expansion drops such a rule, which section 3.3.10 does not allow with a
  ;; date start.
  (define (dropped-rules component)
    (if (plain-date? (ical-value component "DTSTART"))
        (filter (lambda (p)
                  (let ([rule (ical-property-value p)])
                    (and (ical-recur? rule)
                         (memq (ical-recur-frequency rule) '(secondly minutely hourly)))))
          (ical-find-properties component "RRULE"))
        '()))

  (define (ical-problems component)
    (check-component 'ical-problems component)
    (let loop ([pending (list component)] [out '()])
      (if (null? pending)
          (reverse out)
          (let* ([c (car pending)]
                 [out (fold-left (lambda (out p) (cons p out)) out (%ical-component-problems c))]
                 [report (lambda (out property message)
                           (cons (%make-ical-problem (%ical-property-line property) (ical-property-name property)
                                   message)
                             out))]
                 [out (fold-left (lambda (out p)
                                   (if (%ical-property-problem p) (report out p (%ical-property-problem p)) out))
                        out (ical-component-properties c))]
                 [out (fold-left (lambda (out p) (report out p "a rule below DAILY with a date start"))
                        out (dropped-rules c))])
            (loop (append (ical-component-components c) (cdr pending)) out))))))
