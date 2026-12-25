;;; log-rotation-test.el --- daemon log rotation -*- lexical-binding: t; -*-

;; On daemon start the previous log is moved to a timestamped name and
;; only `elneo-server-log-keep' rotated logs survive; nil keeps them
;; all, 0 drops the previous log outright.  Rotation must never touch
;; a live daemon's log, and startup must rotate before spawning.
;;
;; Run: emacs -Q --batch -L lisp -l test/log-rotation-test.el

(require 'elneo-server)

(let ((pass 0) (fail 0)
      (dir (make-temp-file "elneo-log-rotate-" t)))
  (defun mx-check (label got expected)
    (if (equal got expected)
        (progn (cl-incf pass) (message "ok: %s" label))
      (cl-incf fail)
      (message "FAIL: %s — got %S, expected %S" label got expected)))

  (defun mx-reset (dir)
    (dolist (f (directory-files dir))
      (unless (member f '("." ".."))
        (let ((p (expand-file-name f dir)))
          (when (file-regular-p p)
            (delete-file p))))))

  (defun mx-touch (file data)
    (with-temp-file file (insert data)))

  (defun mx-rotated (logfile)
    (sort (directory-files
           (file-name-directory logfile) t
           (concat "\\`" (regexp-quote (file-name-nondirectory logfile))
                   "\\.[0-9]\\{8\\}-[0-9]\\{6\\}\\(?:-[0-9]+\\)?\\'"))
          #'string<))

  (defun mx-rotate (logfile keep live stamp &optional no-rotate)
    (let ((elneo-server-logfile logfile)
          (elneo-server-log-keep keep)
          (elneo-server-log-rotate (not no-rotate)))
      (cl-letf (((symbol-function 'elneo-server-live-p)
                 (lambda (_p) live))
                ((symbol-function 'format-time-string)
                 (lambda (&rest _) stamp)))
        (elneo-server--rotate-log "mxlog"))))

  (unwind-protect
      (progn
        (mx-check "rotation is enabled by default"
                  (default-value 'elneo-server-log-rotate)
                  t)
        (mx-check "default keeps three rotated logs"
                  (default-value 'elneo-server-log-keep)
                  3)

        ;; --- bound retention: newest N survive, unrelated files stay ---

        (mx-reset dir)
        (let* ((logfile (expand-file-name "a.log" dir))
               (old1 (concat logfile ".20000101-000001"))
               (old2 (concat logfile ".20000101-000002"))
               (old3 (concat logfile ".20000101-000003"))
               (old4 (concat logfile ".20000101-000004"))
               (old5 (concat logfile ".20000101-000005"))
               (target (concat logfile ".20261225-120000"))
               (unrelated (concat logfile ".notes")))
          (mx-touch logfile "current\n")
          (dolist (f (list old1 old2 old3 old4 old5))
            (mx-touch f (concat (file-name-nondirectory f) "\n")))
          (mx-touch unrelated "leave me\n")
          (mx-rotate logfile 3 nil "20261225-120000")
          (mx-check "current log moved aside"
                    (file-exists-p logfile) nil)
          (mx-check "three newest rotated logs kept"
                    (mx-rotated logfile)
                    (list old4 old5 target))
          (mx-check "oldest rotated logs removed"
                    (mapcar #'file-exists-p (list old1 old2 old3))
                    '(nil nil nil))
          (mx-check "rotated log keeps the current contents"
                    (with-temp-buffer
                      (insert-file-contents target)
                      (buffer-string))
                    "current\n")
          (mx-check "unrelated files survive pruning"
                    (file-exists-p unrelated) t))

        ;; --- a same-second rotation gets a free suffix ---

        (mx-reset dir)
        (let* ((logfile (expand-file-name "b.log" dir))
               (existing (concat logfile ".20261225-120000"))
               (suffixed (concat logfile ".20261225-120000-01")))
          (mx-touch logfile "current\n")
          (mx-touch existing "earlier\n")
          (mx-rotate logfile 3 nil "20261225-120000")
          (mx-check "same-second rotation gets a suffix"
                    (file-exists-p suffixed) t)
          (mx-check "existing rotated log is not overwritten"
                    (with-temp-buffer
                      (insert-file-contents existing)
                      (buffer-string))
                    "earlier\n")
          (mx-check "current log lands under the suffixed name"
                    (with-temp-buffer
                      (insert-file-contents suffixed)
                      (buffer-string))
                    "current\n"))

        ;; --- numeric suffixes sort past 99 ---

        (mx-reset dir)
        (let* ((logfile (expand-file-name "num.log" dir))
               (base (concat logfile ".20261225-120000")))
          (mx-touch (concat base "-100") "100\n")
          (mx-touch base "base\n")
          (mx-touch (concat base "-99") "99\n")
          (mx-check "rotated logs sort suffixes numerically"
                    (mapcar (lambda (f) (file-name-nondirectory f))
                            (elneo-server--rotated-logs logfile))
                    (mapcar (lambda (f) (file-name-nondirectory f))
                            (list base (concat base "-99")
                                  (concat base "-100")))))

        ;; --- collision at 99 rolls to 100 and prunes by number ---

        (mx-reset dir)
        (let* ((logfile (expand-file-name "roll.log" dir))
               (base (concat logfile ".20261225-120000"))
               (old99 (concat base "-99"))
               (new100 (concat base "-100")))
          (mx-touch logfile "current\n")
          (mx-touch old99 "99\n")
          (mx-rotate logfile 1 nil "20261225-120000")
          (mx-check "existing -99 rotates to -100"
                    (file-exists-p new100) t)
          (mx-check "rotating to -100 keeps its current contents"
                    (with-temp-buffer
                      (insert-file-contents new100)
                      (buffer-string))
                    "current\n")
          (mx-check "-99 is pruned before -100 under keep 1"
                    (mx-rotated logfile) (list new100)))

        ;; --- pruning after same-second reuse keeps the newest ---

        (mx-reset dir)
        (let* ((logfile (expand-file-name "reuse.log" dir))
               (base (concat logfile ".20261225-120000")))
          (mx-touch logfile "current\n")
          (mx-touch (concat base "-99") "99\n")
          (mx-touch (concat base "-100") "100\n")
          (mx-rotate logfile 2 nil "20261225-120000")
          (mx-check "same-second rotation continues past the highest suffix"
                    (and (not (file-exists-p (concat base "-01")))
                         (file-exists-p (concat base "-101")))
                    t)
          (mx-check "reused same-second suffixes prune from the old end"
                    (mx-rotated logfile)
                    (list (concat base "-100") (concat base "-101"))))

        ;; --- nil keeps every rotated log ---

        (mx-reset dir)
        (let* ((logfile (expand-file-name "c.log" dir))
               (old1 (concat logfile ".20000101-000001"))
               (old5 (concat logfile ".20000101-000005"))
               (target (concat logfile ".20261225-120000")))
          (mx-touch logfile "current\n")
          (dotimes (i 5)
            (mx-touch (concat logfile (format ".20000101-00000%d" (1+ i)))
                      "old\n"))
          (mx-rotate logfile nil nil "20261225-120000")
          (mx-check "nil keeps all rotated logs"
                    (length (mx-rotated logfile)) 6)
          (mx-check "nil keeps the oldest rotated log"
                    (file-exists-p old1) t)
          (mx-check "nil still moves the current log"
                    (and (not (file-exists-p logfile))
                         (file-exists-p target))
                    t))

        ;; --- 0 keeps no old logs ---

        (mx-reset dir)
        (let* ((logfile (expand-file-name "d.log" dir))
               (old1 (concat logfile ".20000101-000001"))
               (unrelated (concat logfile ".notes")))
          (mx-touch logfile "current\n")
          (mx-touch old1 "old\n")
          (mx-touch unrelated "leave me\n")
          (mx-rotate logfile 0 nil "20261225-120000")
          (mx-check "zero drops the current log"
                    (file-exists-p logfile) nil)
          (mx-check "zero drops rotated logs"
                    (mx-rotated logfile) nil)
          (mx-check "zero leaves unrelated files"
                    (file-exists-p unrelated) t))

        ;; --- rotation can be turned off entirely ---

        (mx-reset dir)
        (let* ((logfile (expand-file-name "off.log" dir))
               (old1 (concat logfile ".20000101-000001"))
               (old2 (concat logfile ".20000101-000002")))
          (mx-touch logfile "append here\n")
          (mx-touch old1 "old\n")
          (mx-touch old2 "old\n")
          (mx-rotate logfile 1 nil "20261225-120000" t)
          (mx-check "disabled rotation leaves the current log in place"
                    (with-temp-buffer
                      (insert-file-contents logfile)
                      (buffer-string))
                    "append here\n")
          (mx-check "disabled rotation creates no rotated log"
                    (mx-rotated logfile) (list old1 old2)))

        ;; --- a live daemon blocks rotation ---

        (mx-reset dir)
        (let ((logfile (expand-file-name "e.log" dir)))
          (mx-touch logfile "live\n")
          (mx-rotate logfile 3 t "20261225-120000")
          (mx-check "live daemon keeps the current log"
                    (file-exists-p logfile) t)
          (mx-check "live daemon gets no rotated log"
                    (mx-rotated logfile) nil))

        ;; --- no current log: nothing moves ---

        (mx-reset dir)
        (let* ((logfile (expand-file-name "f.log" dir))
               (old1 (concat logfile ".20000101-000001"))
               (old2 (concat logfile ".20000101-000002")))
          (mx-touch old1 "old\n")
          (mx-touch old2 "old\n")
          (mx-rotate logfile 3 nil "20261225-120000")
          (mx-check "no current log leaves rotated logs alone"
                    (mx-rotated logfile) (list old1 old2)))

        ;; --- startup rotates before spawning the daemon ---

        (mx-reset dir)
        (let* ((logfile (expand-file-name "start.log" dir))
               (profile "mxrotate")
               (prev-buffers elneo-server--buffers)
               (prev-stops elneo-server--manual-stops)
               (prev-offered elneo-server--download-offered)
               started
               log-at-spawn
               rotated-at-spawn)
          (mx-touch logfile "previous run\n")
          (unwind-protect
              (cl-letf (((symbol-function 'elneo-server-live-p)
                         (lambda (_p) nil))
                        ((symbol-function 'elneo-server--ensure-callbacks)
                         #'ignore)
                        ((symbol-function 'elneo-server--command-to-run)
                         (lambda (_p) "elneo-server-test"))
                        ((symbol-function 'start-process)
                         (lambda (name buffer program &rest args)
                           (setq started (list name buffer program args)
                                 log-at-spawn (file-exists-p logfile)
                                 rotated-at-spawn
                                 (file-exists-p
                                  (concat logfile ".20261225-130000")))
                           'mx-fake-process))
                        ((symbol-function 'set-process-query-on-exit-flag)
                         #'ignore)
                        ((symbol-function 'set-process-sentinel) #'ignore)
                        ((symbol-function 'set-process-filter) #'ignore)
                        ((symbol-function 'set-process-coding-system) #'ignore)
                        ((symbol-function 'format-time-string)
                         (lambda (&rest _) "20261225-130000")))
                (let ((elneo-server-logfile logfile)
                      (elneo-server-log-keep 3))
                  (let ((proc (elneo-server-start profile)))
                    (mx-check "start returns the process"
                              proc 'mx-fake-process)
                    (mx-check "start invokes the daemon"
                              (and started t) t)
                    (mx-check "old log is gone before the daemon spawns"
                              log-at-spawn nil)
                    (mx-check "rotated log exists before the daemon spawns"
                              rotated-at-spawn t)
                    (mx-check "start moved the old log aside"
                              (file-exists-p logfile) nil)
                    (mx-check "start keeps the old log under its timestamp"
                              (file-exists-p
                               (concat logfile ".20261225-130000"))
                              t)
                    (mx-check "start passes the log path to the daemon"
                              (cadr (member "-l" (nth 3 started)))
                              logfile))))
            (when-let* ((entry (assoc profile elneo-server--buffers))
                        (buf (cdr entry)))
              (when (buffer-live-p buf) (kill-buffer buf)))
            (setq elneo-server--buffers prev-buffers
                  elneo-server--manual-stops prev-stops
                  elneo-server--download-offered prev-offered))))

    (delete-directory dir t))

  (mx-check "the live default is untouched"
            (default-value 'elneo-server-log-keep) 3)

  (message "results: %d passed, %d failed" pass fail)
  (kill-emacs (if (zerop fail) 0 1)))
