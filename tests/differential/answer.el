;;; -*- lexical-binding: t -*-
;; Emacs's side of the comparison: each request line is a tab-separated
;; rule request, answered with the starts Emacs computes.

;; Emacs 31's files use names that Emacs 30 keeps under cl-.
(require 'cl-lib)
(dolist (name '(incf decf))
  (unless (fboundp name)
    (defalias name (intern (format "cl-%s" name)))))

(require 'icalendar-ast)
(require 'icalendar-parser)
(require 'icalendar-recur)

(defconst answer-zones
  '(("America/New_York" . "BEGIN:VTIMEZONE
TZID:America/New_York
BEGIN:STANDARD
DTSTART:20071104T020000
RRULE:FREQ=YEARLY;BYMONTH=11;BYDAY=1SU
TZOFFSETFROM:-0400
TZOFFSETTO:-0500
TZNAME:EST
END:STANDARD
BEGIN:DAYLIGHT
DTSTART:20070311T020000
RRULE:FREQ=YEARLY;BYMONTH=3;BYDAY=2SU
TZOFFSETFROM:-0500
TZOFFSETTO:-0400
TZNAME:EDT
END:DAYLIGHT
END:VTIMEZONE
")
    ("Europe/Berlin" . "BEGIN:VTIMEZONE
TZID:Europe/Berlin
BEGIN:STANDARD
DTSTART:19961027T030000
RRULE:FREQ=YEARLY;BYMONTH=10;BYDAY=-1SU
TZOFFSETFROM:+0200
TZOFFSETTO:+0100
TZNAME:CET
END:STANDARD
BEGIN:DAYLIGHT
DTSTART:19810329T020000
RRULE:FREQ=YEARLY;BYMONTH=3;BYDAY=-1SU
TZOFFSETFROM:+0100
TZOFFSETTO:+0200
TZNAME:CEST
END:DAYLIGHT
END:VTIMEZONE
")))

(defun answer-zone (tzid)
  (icalendar-parse-from-string 'icalendar-vtimezone (cdr (assoc tzid answer-zones))))

(defun answer-stamp (x zoned)
  (if (= (length x) 3)
      (format "%04d%02d%02d" (nth 2 x) (nth 0 x) (nth 1 x))
    (if zoned
        (format-time-string "%Y%m%dT%H%M%SZ" (encode-time x) t)
      (format "%04d%02d%02dT%02d%02d%02d" (nth 5 x) (nth 4 x) (nth 3 x) (nth 2 x) (nth 1 x) (nth 0 x)))))

(defun answer-rule (start rule limit)
  (let* ((vtimezone (and (string-match "TZID=\\([^:;]+\\)" start)
                         (answer-zone (match-string 1 start))))
         (dtstart-node (icalendar-parse-from-string 'icalendar-dtstart (concat start "\n")))
         (rrule-node (icalendar-parse-from-string 'icalendar-rrule (concat "RRULE:" rule "\n")))
         (dtstart (icalendar-ast-node-value (icalendar-ast-node-value dtstart-node)))
         (dtstart (if (and vtimezone (not (= (length dtstart) 3)))
                      (icalendar-recur-tz-set-zone dtstart vtimezone)
                    dtstart))
         (recur (icalendar-ast-node-value (icalendar-ast-node-value rrule-node)))
         (vevent (icalendar-make-vevent
                  (icalendar-uid "u")
                  (icalendar-dtstart dtstart)
                  (icalendar-rrule recur)))
         (interval (icalendar-recur-find-interval dtstart dtstart recur vtimezone))
         (found nil)
         (steps 0))
    (while (and (< (length found) limit) (< steps 3000))
      (setq steps (1+ steps))
      (let ((recs (icalendar-recur-recurrences-in-interval interval vevent vtimezone)))
        (setq found (append found (sort (copy-sequence recs) #'icalendar-date/time<))))
      (setq interval (icalendar-recur-next-interval interval recur vtimezone)))
    (concat (mapconcat (lambda (x) (answer-stamp x vtimezone)) (seq-take found limit) " ")
            ;; The walk stopped before the rule gave limit instances.
            (if (and (< (length found) limit) (= steps 3000)) " partial" ""))))

(defun answer-requests ()
  (let (line)
    (while (setq line (ignore-errors (read-from-minibuffer "")))
      (let ((request (split-string line "\t")))
        (princ (condition-case err
                   (answer-rule (nth 0 request) (nth 1 request) (string-to-number (nth 2 request)))
                 (error (format "error: %S" err))))
        (terpri)))))

(answer-requests)
