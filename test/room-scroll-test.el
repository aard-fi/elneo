;;; room-scroll-test.el --- touch scrolling must not snap back to the draft -*- lexical-binding: t; -*-

;; A pixelwise frame can leave the draft's last line partly visible;
;; the buffer-local `make-cursor-line-fully-visible' must not force it
;; back into view after each scroll step.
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
        (let ((w (selected-window)))
          (mx-check "room mode sets a buffer-local predicate"
                    (local-variable-p 'make-cursor-line-fully-visible)
                    t)
          (mx-check "the buffer-local value is a function"
                    (functionp (buffer-local-value
                                'make-cursor-line-fully-visible buf))
                    t)
          (with-current-buffer buf
            (mx-check "the placeholder sits at point-max"
                      (and elneo-room--draft-placeholder
                           (eq (overlay-buffer elneo-room--draft-placeholder)
                               buf))
                      t)
            (goto-char (point-max))
            (mx-check "no forced reveal for the draft's last line"
                      (funcall (buffer-local-value
                                'make-cursor-line-fully-visible buf)
                               w)
                      nil)
            (goto-char (elneo-room--find-msg-block "$m1"))
            (set-window-point w (point))
            (mx-check "history lines keep the default reveal"
                      (funcall (buffer-local-value
                                'make-cursor-line-fully-visible buf)
                               w)
                      t)))
        (mx-check "the global default is untouched"
                  (default-value 'make-cursor-line-fully-visible)
                  t))
    (when (buffer-live-p buf) (kill-buffer buf)))

  (message "results: %d passed, %d failed" pass fail)
  (kill-emacs (if (zerop fail) 0 1)))
