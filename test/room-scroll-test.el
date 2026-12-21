;;; room-scroll-test.el --- draft typing and scroll reveal -*- lexical-binding: t; -*-

;; A pixelwise frame can leave the draft's last line partly visible;
;; the buffer-local `make-cursor-line-fully-visible' must not force it
;; back into view after each scroll step.  While a command edits the
;; draft, `elneo-room-scroll-draft-into-view' instead lets redisplay
;; reveal the cursor line so long wrapped messages stay in view.  Batch
;; Emacs never redisplays, so the predicate is checked directly.
;;
;; Run: emacs -Q --batch -L lisp -l test/room-scroll-test.el

(require 'cl-lib)
(require 'elneo-room)

(let ((pass 0) (fail 0)
      buf)
  (defun mx-check (label got expected)
    (if (equal got expected)
        (progn (cl-incf pass) (message "ok: %s" label))
      (cl-incf fail)
      (message "FAIL: %s — got %S, expected %S" label got expected)))

  (defun mx-room ()
    (when (buffer-live-p buf) (kill-buffer buf))
    (delete-other-windows)
    (setq buf (get-buffer-create "*mx-scroll-room*"))
    (with-current-buffer buf
      (elneo-room-mode)
      (setq elneo-room--profile "mxtest"
            elneo-room--room-id "!r:mxtest.org"
            elneo-room--seen (make-hash-table :test 'equal)
            elneo-room--last-event-id "$m3")
      (puthash (cons "mxtest" "!r:mxtest.org") buf elneo-room--buffers)
      (elneo-room--header (list :display-name "Scroll Room"
                                :room-id "!r:mxtest.org"))
      (elneo-room--append-messages
       (cl-loop for i from 1 to 3
                collect (list :event-id (format "$m%d" i) :ts (+ 100000 i)
                              :sender "@alice:mx.org" :is-own nil
                              :msgtype "m.text" :body (format "message %d" i))))
      (elneo-room--reset-input-area "")
      (setq elneo-room--backfilled t
            elneo-room--end-token "t0")
      (elneo-room--update-draft-placeholder))
    (switch-to-buffer buf)
    (elneo-room--show-end (selected-window)))

  (unwind-protect
      (progn
        (mx-room)
        (let ((w (selected-window))
              (pred (lambda (win)
                      (funcall (buffer-local-value
                                'make-cursor-line-fully-visible buf)
                               win))))
          (mx-check "room mode sets a buffer-local predicate"
                    (local-variable-p 'make-cursor-line-fully-visible buf)
                    t)
          (mx-check "the buffer-local value is a function"
                    (functionp (buffer-local-value
                                'make-cursor-line-fully-visible buf))
                    t)
          (mx-check "room mode installs the pre-command hook"
                    (and (memq #'elneo-room--clear-draft-edit
                               (buffer-local-value 'pre-command-hook buf))
                         t)
                    t)
          (mx-check "room mode installs the after-change hook"
                    (and (memq #'elneo-room--note-draft-change
                               (buffer-local-value 'after-change-functions buf))
                         t)
                    t)
          (with-current-buffer buf
            (mx-check "the placeholder sits at point-max"
                      (and elneo-room--draft-placeholder
                           (eq (overlay-buffer elneo-room--draft-placeholder)
                               buf))
                      t)
            (goto-char (point-max))
            (mx-check "a fresh view does not reveal the draft's last line"
                      (funcall pred w)
                      nil)
            (goto-char (elneo-room--find-msg-block "$m1"))
            (set-window-point w (point))
            (let ((elneo-room-scroll-draft-into-view nil))
              (mx-check "history lines keep the default reveal"
                        (funcall pred w)
                        t))
            (goto-char (point-max))
            (set-window-point w (point)))
          ;; Typing a message that wraps past the window requests reveal.
          (with-current-buffer buf
            (run-hooks 'pre-command-hook)
            (goto-char (point-max))
            (insert "a long draft message that wraps below the window")
            (mx-check "typing in the draft requests reveal"
                      (funcall pred w)
                      t))
          (dolist (cmd '(mwheel-scroll touch-screen-scroll
                         elneo-room--touch-scroll))
            (let ((this-command cmd))
              (mx-check (format "scrolling (%s) does not reveal" cmd)
                        (with-current-buffer buf (funcall pred w))
                        nil)))
          (put 'mx-scroll-command 'scroll-command t)
          (unwind-protect
              (let ((this-command 'mx-scroll-command))
                (mx-check "a scroll-command symbol property does not reveal"
                          (with-current-buffer buf (funcall pred w))
                          nil))
            (put 'mx-scroll-command 'scroll-command nil))
          (with-current-buffer buf
            (run-hooks 'pre-command-hook)
            (mx-check "the next command starts without a reveal"
                      (funcall pred w)
                      nil))
          ;; The option turns typing at the last line back into static text.
          (let ((elneo-room-scroll-draft-into-view nil))
            (with-current-buffer buf
              (run-hooks 'pre-command-hook)
              (goto-char (point-max))
              (insert " more")
              (mx-check "with the option off typing leaves the last line alone"
                        (funcall pred w)
                        nil)))
          ;; A multi-line draft: the gate covers the whole draft, not just
          ;; its last line.
          (mx-room)
          (setq w (selected-window))
          (with-current-buffer buf
            (goto-char (point-max))
            (insert "first line\nsecond line"))
          (let ((elneo-room-scroll-draft-into-view nil))
            (with-current-buffer buf
              (run-hooks 'pre-command-hook)
              (goto-char (+ (elneo-room--input-beg-pos) 2))
              (insert "X")
              (mx-check "with the option off editing inside the draft is static"
                        (funcall pred w)
                        nil)))
          (mx-room)
          (setq w (selected-window))
          (with-current-buffer buf
            (goto-char (point-max))
            (insert "first line\nsecond line"))
          (with-current-buffer buf
            (run-hooks 'pre-command-hook)
            (goto-char (+ (elneo-room--input-beg-pos) 2))
            (insert "X")
            (mx-check "editing inside the draft requests reveal"
                      (funcall pred w)
                      t)
            (let ((this-command 'mwheel-scroll))
              (mx-check "a scroll command does not reveal the draft interior"
                        (funcall pred w)
                        nil)))
          ;; Undo binds inhibit-read-only internally but is still a draft
          ;; edit.  Run primitive-undo on a real insertion to cover that.
          (mx-room)
          (setq w (selected-window))
          (with-current-buffer buf
            (setq buffer-undo-list nil)
            (goto-char (point-max))
            (insert "restored draft")
            (run-hooks 'pre-command-hook)
            (primitive-undo 1 buffer-undo-list)
            (set-window-point w (point))
            (mx-check "an actual undo in the draft requests reveal"
                      (funcall pred w)
                      t)
            (mx-check "the undo removed the inserted draft text"
                      (string-match-p "restored draft" (buffer-string))
                      nil))
          ;; A render restoring the draft must not count as typing.
          (with-current-buffer buf
            (run-hooks 'pre-command-hook)
            (let ((inhibit-read-only t)
                  (elneo-room--structural-change t))
              (goto-char (point-max))
              (insert " restored"))
            (mx-check "programmatic draft insertion does not request reveal"
                      (funcall pred w)
                      nil)))
        (mx-check "the global default is untouched"
                  (default-value 'make-cursor-line-fully-visible)
                  t))
    (when (buffer-live-p buf) (kill-buffer buf)))

  (message "results: %d passed, %d failed" pass fail)
  (kill-emacs (if (zerop fail) 0 1)))
