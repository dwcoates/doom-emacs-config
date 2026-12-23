;;; heap-census.el --- what holds the editor's heap, measured -*- lexical-binding: t; -*-

;;; Commentary:

;; WHY IT EXISTS (todo 2026-10-25).  The live editor's heap stood at about
;; 145MB after 16 hours, and every garbage collection marks all of it: 581s
;; of collection over 8,559 collections, about 68ms each.  What holds the
;; heap was unmeasured, so no trim could be aimed.  This census measures it,
;; and the trim waits on its readings.
;;
;; THE CENSUS is one INFO record, `elisp.heap-census', stating:
;;
;;   the heap's live bytes   by kind (conses, strings, vectors, ...), from
;;                           the counts a full collection returns
;;                           (`garbage-collect'); the census's own collection
;;                           time is stated beside them
;;   the collector           collections done, seconds spent in them, and
;;                           the thresholds that pace them
;;   the process             its resident size (`process-attributes')
;;   buffers                 how many, their bytes in all, and the largest
;;                           `zettel-workspace-heap-census-top' by name and size
;;   Zettel's variables  every bound `zettel' variable holding a hash
;;                           table, list, vector or string, the largest
;;                           `zettel-workspace-heap-census-top' by element count
;;
;; A variable's elements are COUNTED, never turned into bytes: Emacs offers
;; no measure of one object's size, and an estimate would read as a
;; measurement.  The counts name the holder; the live bytes by kind say
;; what it holds.
;;
;; IT RUNS WHEN THE EDITOR IS IDLE, at most once per
;; `zettel-workspace-heap-census-interval-seconds'.  The census forces a full
;; collection, which costs what any collection costs (about 68ms at 145MB);
;; on an idle timer no command waits on it, and once per half hour it adds
;; one collection to the editor's roughly nine a minute.  An editor never
;; idle long enough takes no census.

;;; Code:

;; Every log call is a log-site macro (log-site.el), needed where this
;; file is expanded; config.el loads it first.
(require 'log-site)

(require 'cl-lib)
(require 'seq)


(defconst zettel-workspace-heap-census--central
  '(:zettel-workspace-central "the editor's heap spans every workspace")
  "The log scope of every census record.")

(defconst zettel-workspace-heap-census-interval-seconds 1800
  "The fewest seconds between two censuses.")

(defconst zettel-workspace-heap-census-idle-seconds 30
  "Seconds the editor must be idle before a census runs.")

(defconst zettel-workspace-heap-census-top 10
  "How many buffers and how many variables a census names.")

(defconst zettel-workspace-heap-census-variable-prefix "zettel"
  "The prefix of the variables a census counts the elements of.")

(defvar zettel-workspace-heap-census--timer nil
  "The repeating idle timer that runs the census, or nil.")

(defvar zettel-workspace-heap-census--last nil
  "The `float-time' the last census ran at, or nil before the first.")

(defun zettel-workspace-heap-census--live-bytes (counts)
  "Answer the live bytes by kind in COUNTS, as `garbage-collect' returns them.
Each entry is (NAME SIZE USED [FREE]); the live bytes of a kind are SIZE
times USED.  The `heap' entry states the allocator's own totals in
kilobytes, not objects, and is left out.  The answer is an alist of
\(NAME . BYTES), largest first."
  (sort (cl-loop for (name size used) in counts
                 unless (eq name 'heap)
                 collect (cons name (* size used)))
        (lambda (a b) (> (cdr a) (cdr b)))))

(defun zettel-workspace-heap-census--elements (value)
  "Answer how many elements VALUE holds, or nil when it is no container.
A hash table counts its entries, a list its conses (a dotted or circular
list as far as `safe-length' walks it), a vector or a string its length."
  (cond
   ((hash-table-p value) (hash-table-count value))
   ((consp value) (safe-length value))
   ((or (vectorp value) (stringp value)) (length value))))

(defun zettel-workspace-heap-census--largest-variables (prefix n)
  "Answer the N bound variables named with PREFIX holding the most elements.
The answer is a list of (SYMBOL . ELEMENTS), most first; a variable whose
value is no container, or holds nothing, is left out."
  (let (found)
    (mapatoms
     (lambda (symbol)
       (when (and (boundp symbol)
                  (string-prefix-p prefix (symbol-name symbol)))
         (let ((elements (zettel-workspace-heap-census--elements (symbol-value symbol))))
           (when (and elements (> elements 0))
             (push (cons symbol elements) found))))))
    (seq-take (sort found (lambda (a b) (> (cdr a) (cdr b)))) n)))

(defun zettel-workspace-heap-census--largest-buffers (n)
  "Answer the buffer count, their bytes in all, and the N largest.
The answer is (COUNT BYTES LARGEST), LARGEST a list of (NAME . BYTES), most
first.  A buffer's bytes are its text's (`position-bytes' at its end)."
  (let ((sizes (mapcar (lambda (buffer)
                         (cons (buffer-name buffer)
                               (with-current-buffer buffer
                                 (save-restriction
                                   (widen)
                                   (1- (position-bytes (point-max)))))))
                       (buffer-list))))
    (list (length sizes)
          (apply #'+ (mapcar #'cdr sizes))
          (seq-take (sort sizes (lambda (a b) (> (cdr a) (cdr b)))) n))))

(defun zettel-workspace-heap-census-take ()
  "Measure what holds the heap and record it as one `elisp.heap-census' record.
A collection that does not run (`garbage-collect' answers nil while
collection is inhibited) is recorded at WARN and no census is recorded:
the heap's live bytes are the census's subject.  Answers non-nil when a
census was recorded."
  (let* ((started (float-time))
         (counts (garbage-collect))
         (gc-ms (round (* 1000 (- (float-time) started)))))
    (if (null counts)
        (progn
          (zettel-workspace--warn zettel-workspace-heap-census--central
                            "elisp.heap-census.gc-inhibited: the census's collection did not run; no census was recorded")
          nil)
      (let* ((by-kind (zettel-workspace-heap-census--live-bytes counts))
             (buffers (zettel-workspace-heap-census--largest-buffers zettel-workspace-heap-census-top))
             (variables (zettel-workspace-heap-census--largest-variables
                         zettel-workspace-heap-census-variable-prefix zettel-workspace-heap-census-top)))
        (zettel-workspace--info
         zettel-workspace-heap-census--central
         "elisp.heap-census: live_bytes={live_bytes} by_kind={by_kind} census_gc_ms={census_gc_ms} gcs_done={gcs_done} gc_elapsed_s={gc_elapsed_s} gc_cons_threshold={gc_cons_threshold} gc_cons_percentage={gc_cons_percentage} rss_kb={rss_kb} buffers={buffers} buffer_bytes={buffer_bytes} largest_buffers={largest_buffers} largest_variables={largest_variables}"
         :live_bytes (apply #'+ (mapcar #'cdr by-kind)) :by_kind (prin1-to-string by-kind)
         :census_gc_ms gc-ms :gcs_done gcs-done :gc_elapsed_s (format "%.1f" gc-elapsed)
         :gc_cons_threshold gc-cons-threshold :gc_cons_percentage gc-cons-percentage
         :rss_kb (prin1-to-string (alist-get 'rss (process-attributes (emacs-pid))))
         :buffers (nth 0 buffers) :buffer_bytes (nth 1 buffers)
         :largest_buffers (prin1-to-string (nth 2 buffers)) :largest_variables (prin1-to-string variables))
        t))))

(defun zettel-workspace-heap-census--on-idle ()
  "Take a census when none was taken in
`zettel-workspace-heap-census-interval-seconds'."
  (let ((now (float-time)))
    (when (or (null zettel-workspace-heap-census--last)
              (>= (- now zettel-workspace-heap-census--last) zettel-workspace-heap-census-interval-seconds))
      (setq zettel-workspace-heap-census--last now)
      (zettel-workspace-heap-census-take))))

(defun zettel-workspace-heap-census-schedule ()
  "Arm the census on every idle stretch of
`zettel-workspace-heap-census-idle-seconds'.
Re-arming cancels the timer an earlier call armed, so a reload never leaves
two running.  Answers the timer."
  (when (timerp zettel-workspace-heap-census--timer)
    (cancel-timer zettel-workspace-heap-census--timer))
  (setq zettel-workspace-heap-census--timer
        (run-with-idle-timer zettel-workspace-heap-census-idle-seconds t
                             #'zettel-workspace-heap-census--on-idle))
  (zettel-workspace--info zettel-workspace-heap-census--central
                    "elisp.heap-census.scheduled: idle_s={idle_s} interval_s={interval_s} top={top}"
                    :idle_s zettel-workspace-heap-census-idle-seconds
                    :interval_s zettel-workspace-heap-census-interval-seconds
                    :top zettel-workspace-heap-census-top)
  zettel-workspace-heap-census--timer)

(provide 'heap-census)
;;; heap-census.el ends here
