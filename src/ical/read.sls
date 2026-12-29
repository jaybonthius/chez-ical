#!chezscheme
(library (ical read)
  (export ical-read)
  (import (chezscheme) (ical data) (ical values))

  (define (slice bv start end)
    (let ([out (make-bytevector (fx- end start))])
      (bytevector-copy! bv start out 0 (fx- end start))
      out))

  ;; Calls (proc line number) for each unfolded line that is not empty.
  ;; Unfolding is on octets, so a fold inside a character rejoins it.
  (define (for-each-line bv proc)
    (let ([n (bytevector-length bv)])
      (define (line-end i)
        (cond
          [(fx= i n) n]
          [(fx= (bytevector-u8-ref bv i) 10) i]
          [else (line-end (fx+ i 1))]))
      (define (trim start end)
        (if (and (fx> end start) (fx= (bytevector-u8-ref bv (fx- end 1)) 13)) (fx- end 1) end))
      (define (continues? i)
        (and (fx< i n) (let ([b (bytevector-u8-ref bv i)]) (or (fx= b 32) (fx= b 9)))))
      (let loop ([i (if (and (fx>= n 3) (fx= (bytevector-u8-ref bv 0) #xEF) (fx= (bytevector-u8-ref bv 1) #xBB)
                             (fx= (bytevector-u8-ref bv 2) #xBF))
                        3
                        0)]
                 [number 1])
        (when (fx< i n)
          (let* ([end (line-end i)]
                 [next (fx+ end 1)])
            (if (continues? next)
                (let-values ([(port extract) (open-bytevector-output-port)])
                  (put-bytevector port bv i (fx- (trim i end) i))
                  (let join ([start (fx+ next 1)] [physical (fx+ number 1)])
                    (let ([end (line-end start)])
                      (put-bytevector port bv start (fx- (trim start end) start))
                      (if (continues? (fx+ end 1))
                          (join (fx+ end 2) (fx+ physical 1))
                          (begin
                            (let ([line (extract)])
                              (unless (fx= (bytevector-length line) 0) (proc line number)))
                            (loop (fx+ end 1) (fx+ physical 1)))))))
                (let ([stop (trim i end)])
                  (unless (fx= stop i) (proc (slice bv i stop) number))
                  (loop next (fx+ number 1)))))))))

  ;; The string and whether the bytes were UTF-8.
  (define (decode bytes)
    (let ([s (utf8->string bytes)])
      (values s
        (or (not (let find ([i 0])
                   (and (fx< i (string-length s))
                        (or (char=? (string-ref s i) #\xFFFD) (find (fx+ i 1))))))
            (bytevector=? (string->utf8 s) bytes)))))

  (define (name-char? c)
    (or (char<=? #\a c #\z) (char<=? #\A c #\Z) (char<=? #\0 c #\9) (char=? c #\-) (char=? c #\_)))

  ;; RFC 6868.
  (define (unescape-param s)
    (if (not (let find ([i 0]) (and (fx< i (string-length s)) (or (char=? (string-ref s i) #\^) (find (fx+ i 1))))))
        s
        (let-values ([(port extract) (open-string-output-port)])
          (let ([n (string-length s)])
            (let loop ([i 0])
              (if (fx= i n)
                  (extract)
                  (let ([c (string-ref s i)])
                    (cond
                      [(and (char=? c #\^) (fx< (fx+ i 1) n) (memv (string-ref s (fx+ i 1)) '(#\n #\^ #\')))
                       (put-char port (case (string-ref s (fx+ i 1)) [(#\n) #\newline] [(#\^) #\^] [else #\"]))
                       (loop (fx+ i 2))]
                      [else (put-char port c) (loop (fx+ i 1))]))))))))

  ;; Returns the name, parameters and value text of a content line, or #f.
  (define (split-line s)
    (let ([n (string-length s)])
      (define (at? i c) (and (fx< i n) (char=? (string-ref s i) c)))
      (define (name-end i) (if (and (fx< i n) (name-char? (string-ref s i))) (name-end (fx+ i 1)) i))
      (define (until i stops)
        (if (and (fx< i n) (not (memv (string-ref s i) stops))) (until (fx+ i 1) stops) i))
      (define (value i)
        (if (at? i #\")
            (let ([end (until (fx+ i 1) '(#\"))])
              (if (fx= end n)
                  (values #f #f)
                  (values (unescape-param (substring s (fx+ i 1) end)) (fx+ end 1))))
            (let ([end (until i '(#\; #\: #\,))])
              (values (unescape-param (substring s i end)) end))))
      (let ([end (name-end 0)])
        (and (fx> end 0)
             (let params ([i end] [found '()])
               (cond
                 [(at? i #\:)
                  (values (string-upcase (substring s 0 end)) (reverse found) (substring s (fx+ i 1) n))]
                 [(at? i #\;)
                  (let* ([start (fx+ i 1)]
                         [stop (name-end start)]
                         [name (string-upcase (substring s start stop))])
                    (cond
                      [(fx= start stop) #f]
                      [(at? stop #\=)
                       (let items ([i (fx+ stop 1)] [values* '()])
                         (let-values ([(v next) (value i)])
                           (cond
                             [(not v) #f]
                             [(at? next #\,) (items (fx+ next 1) (cons v values*))]
                             [else (params next (cons (cons name (reverse (cons v values*))) found))])))]
                      [else (params stop (cons (list name) found))]))]
                 [else #f]))))))

  (define (parse-property text raw number)
    (define (kept why)
      (%make-ical-property "" '() text raw number why))
    (call-with-values
      (lambda () (split-line text))
      (case-lambda
        [(name params value)
         (let-values ([(typed problem) (decode-value name params value)])
           (%make-ical-property name params typed raw number problem))]
        [(no) (kept "not a content line")])))

  (define-record-type frame
    (sealed #t)
    (fields name (mutable properties) (mutable components) (mutable problems)))

  (define (problem! frame number name message)
    (frame-problems-set! frame (cons (%make-ical-problem number name message) (frame-problems frame))))

  (define (close frame)
    (%make-ical-component (frame-name frame) (reverse (frame-properties frame))
      (reverse (frame-components frame)) (reverse (frame-problems frame))))

  (define (source->bytevector source)
    (cond
      [(bytevector? source) source]
      [(string? source) (string->utf8 source)]
      [(and (input-port? source) (binary-port? source))
       (let ([bv (get-bytevector-all source)])
         (if (eof-object? bv) (make-bytevector 0) bv))]
      [else (assertion-violationf 'ical-read "~s is not a bytevector, string or binary input port" source)]))

  ;; The VCALENDAR objects of the source, in order.
  (define (ical-read source)
    (define stack '())
    ;; How many open components have each name, so that an END is matched
    ;; without searching the stack.
    (define open-names (make-hashtable string-hash string=?))
    (define calendars '())
    ;; Newest first, as a frame keeps its problems.
    (define outside '())
    (define first-line #f)

    (define (pop!)
      (hashtable-update! open-names (frame-name (car stack)) (lambda (n) (fx- n 1)) 0)
      (let ([done (close (car stack))])
        (set! stack (cdr stack))
        (if (null? stack)
            (set! calendars (cons done calendars))
            (frame-components-set! (car stack) (cons done (frame-components (car stack)))))))

    (define (open! name)
      (hashtable-update! open-names name (lambda (n) (fx+ n 1)) 0)
      (set! stack (cons (make-frame name '() '() (if (null? stack) outside '())) stack))
      (set! outside '()))

    (define (line! bytes number)
      (let-values ([(text utf8?) (decode bytes)])
        (unless first-line (set! first-line number))
        (let* ([property (parse-property text (if utf8? text bytes) number)]
               [name (ical-property-name property)]
               [word (and (member name '("BEGIN" "END")) (null? (ical-property-params property))
                          (%ical-property-raw property)
                          (string-upcase (let ([v (ical-property-value property)])
                                           (if (string? v) v ""))))])
          (cond
            [(and word (string=? name "BEGIN") (token? word) (or (pair? stack) (string=? word "VCALENDAR")))
             (open! word)]
            [(null? stack)
             (set! outside (cons (%make-ical-problem number #f "a line outside VCALENDAR") outside))]
            [(and word (string=? name "END"))
             (cond
               [(fx> (hashtable-ref open-names word 0) 0)
                (let unwind ()
                  (unless (string=? (frame-name (car stack)) word)
                    (problem! (car stack) number #f "a component without END")
                    (pop!)
                    (unwind)))
                (pop!)]
               [else (problem! (car stack) number #f "an END that closes no component")])]
            [else
             (unless utf8? (problem! (car stack) number name "a line that is not UTF-8"))
             (frame-properties-set! (car stack) (cons property (frame-properties (car stack))))]))))

    (for-each-line (source->bytevector source) line!)
    (let unwind ()
      (when (pair? stack)
        (problem! (car stack) #f #f "the input ends inside a component")
        (pop!)
        (unwind)))
    (when (null? calendars) (raise-not-calendar (or first-line 1)))
    (unless (null? outside)
      (let ([last (car calendars)])
        (set! calendars
          (cons (%make-ical-component (ical-component-name last) (ical-component-properties last)
                  (ical-component-components last) (append (%ical-component-problems last) (reverse outside)))
            (cdr calendars)))))
    (reverse calendars)))
