;;; jump-search-test.el --- how a reply jump's search ends -*- lexical-binding: t; -*-

;; RET on a quote whose parent is not loaded searches older pages.
;; The search fetches at most `elneo-room-jump-page-limit' pages, and
;; a page that fails to load ends it, in a room and in a thread view.
;; Pages and failures arrive through the handlers the daemon's
;; responses take — no daemon.
;;
;; Run: emacs -Q --batch -L lisp -l test/jump-search-test.el

(require 'cl-lib)
(require 'elneo-room)
(require 'elneo-thread)

(let ((pass 0) (fail 0)
      (requests nil)
      (callbacks nil)
      (said nil)
      buf)
  (defun mx-check (label got expected)
    (if (equal got expected)
        (progn (cl-incf pass) (message "ok: %s" label))
      (cl-incf fail)
      (message "FAIL: %s — got %S, expected %S" label got expected)))

  (defun mx-entry (id ts body)
    (list (cons 'event_id id) (cons 'sender "@a:mx.org") (cons 'body body)
          (cons 'ts ts) (cons 'msgtype "m.text")))

  ;; An `updateRoomMessages' page of one message older than TS, or the
  ;; parent itself with PARENT-P.
  (defun mx-page (ts end &optional parent-p)
    (list (cons '@ok t) (cons 'room_id "!r:mxtest.org")
          (cons 'messages
                (vector (if parent-p
                            (mx-entry "$parent" ts "the parent")
                          (mx-entry (format "$f%d" ts) ts "filler"))))
          (cons 'end end)))

  (defun mx-room ()
    (when (buffer-live-p buf) (kill-buffer buf))
    (setq buf (get-buffer-create "*mx-search-room*")
          requests nil
          callbacks nil)
    (with-current-buffer buf
      (elneo-room-mode)
      (setq elneo-room--profile "mxtest"
            elneo-room--room-id "!r:mxtest.org"
            elneo-room--seen (make-hash-table :test 'equal))
      (setq-local elneo-room-read-style 'manual)
      (puthash (cons "mxtest" "!r:mxtest.org") buf elneo-room--buffers)
      (elneo-room--header (list :display-name "Search Room"
                                :room-id "!r:mxtest.org"))
      (elneo-room--append-messages
       (list (list :event-id "$reply" :ts 100000 :sender "@a:mx.org"
                   :is-own nil :msgtype "m.text" :body "the reply"
                   :reply-to "$parent")))
      (elneo-room--reset-input-area "")
      (setq elneo-room--backfilled t
            elneo-room--end-token "t0")))

  (defmacro mx-quietly (&rest body)
    "Run BODY with the daemon stubbed and echo-area messages collected."
    `(cl-letf (((symbol-function 'elneo-room-messages)
                (lambda (_p _room _limit from cb)
                  (push from requests)
                  (push (cons from cb) callbacks)))
               ((symbol-function 'elneo-room-get)
                (lambda (_p _r)
                  (list :display-name "Search Room" :room-id "!r:mxtest.org")))
               ((symbol-function 'elneo-room-receipts) #'ignore)
               ((symbol-function 'elneo-server-live-p) (lambda (_p) t))
               ((symbol-function 'message)
                (lambda (fmt &rest args)
                  (push (apply #'format fmt args) said))))
       ,@body))

  (defun mx-callback (from)
    (cdr (assoc from callbacks)))

  (defun mx-thread-page (entries end)
    (list (cons '@ok t) (cons 'room_id "!r:mxtest.org")
          (cons 'thread_root "$root")
          (cons 'root (mx-entry "$root" 1 "the root"))
          (cons 'messages (vconcat entries))
          (cons 'end end)))

  (defun mx-deliver (page)
    (mx-quietly (elneo-room--on-history "mxtest" page)))

  (unwind-protect
      (progn
        ;; --- the page limit counts every page fetched ---
        (mx-room)
        (let ((elneo-room-jump-page-limit 3))
          (with-current-buffer buf
            (mx-quietly (elneo-room--jump-to-reply "$parent")))
          (dotimes (i 3)
            (mx-deliver (mx-page (- 90000 i) (format "t%d" (1+ i)))))
          (mx-check "a limit of 3 fetches 3 pages"
                    (length requests) 3)
          (mx-check "and then the search has ended"
                    (with-current-buffer buf elneo-room--jump-target) nil)
          (mx-check "saying so"
                    (car said)
                    "Matrix: could not find the referenced message in nearby history"))

        ;; --- a failed page ends the search ---
        (mx-room)
        (setq said nil)
        (with-current-buffer buf
          (mx-quietly (elneo-room--jump-to-reply "$parent"))
          (mx-quietly
           (elneo-room--history-failed
            (list (cons '@ok nil) (cons '@error "boom"))))
          (mx-check "a failed page ends the search" elneo-room--jump-target nil)
          (goto-char (point-max)))
        ;; A page loaded later, by PageUp say, holds the parent: the
        ;; ended search must not land on it.
        (mx-deliver (mx-page 80000 "t9" t))
        (mx-check "a later page does not resume the search"
                  (with-current-buffer buf
                    (elneo-room--event-id-enclosing (point)))
                  nil)

        ;; --- a failure ends a pending jump in an unfilled buffer too ---
        (mx-room)
        (setq said nil)
        (with-current-buffer buf
          (setq elneo-room--backfilled nil
                elneo-room--jump-target "$parent")
          (cl-letf (((symbol-function 'elneo-room--set-notice)
                     (lambda (text) (setq elneo-room--notice text))))
            (mx-quietly
             (elneo-room--history-failed
              (list (cons '@ok nil) (cons '@error "boom"))))
            (mx-check "an unfilled buffer's failed page ends the jump too"
                      elneo-room--jump-target nil)))

        ;; --- exhausted retries cancel a pending alert jump ---
        (mx-room)
        (setq said nil)
        (with-current-buffer buf
          (setq elneo-room--backfilled nil
                elneo-room--history-retries elneo-room-history-retries-max
                elneo-room--pending-jump-event-id "$parent")
          (let ((timers nil))
            (cl-letf (((symbol-function 'elneo-room--set-notice)
                       (lambda (text) (setq elneo-room--notice text)))
                      ((symbol-function 'run-with-timer)
                       (lambda (&rest _) (push 'armed timers))))
              (mx-quietly
               (elneo-room--history-failed
                (list (cons '@ok nil) (cons '@error "boom")))))
            (mx-check "exhausted retries drop the pending jump"
                      elneo-room--pending-jump-event-id nil)
            (mx-check "exhausted retries say so"
                      (car said)
                      "Matrix: the room's history did not arrive — the message jump is cancelled; C-c C-r refetches")
            (mx-check "exhausted retries arm no timer" timers nil)))

        ;; --- the retries still live: the failure arms the next one ---
        (mx-room)
        (setq said nil)
        (with-current-buffer buf
          (setq elneo-room--backfilled nil
                elneo-room--history-retries 0)
          (let ((timers nil))
            (cl-letf (((symbol-function 'elneo-room--set-notice)
                       (lambda (text) (setq elneo-room--notice text)))
                      ((symbol-function 'run-with-timer)
                       (lambda (&rest _) (push 'armed timers))))
              (mx-quietly
               (elneo-room--history-failed
                (list (cons '@ok nil) (cons '@error "boom")))))
            (mx-check "a live retry cycle arms the next timer" timers '(armed))))

        ;; --- a refill during a reply jump ends the jump and drops the
        ;; stale jump page, whichever page lands first ---
        (dolist (order '(refill-first jump-first))
          (mx-room)
          (setq said nil)
          (with-current-buffer buf
            (mx-quietly (elneo-room--jump-to-reply "$parent"))
            (let ((jump-cb (mx-callback "t0")))
              (setq said nil)
              (mx-quietly (elneo-room-refetch))
              (let ((refill-cb (mx-callback nil)))
                (mx-check "the refill ends the jump"
                          elneo-room--jump-target nil)
                (mx-check "the refill says the search ended"
                          (car said)
                          "Matrix: search for the referenced message ended")
                (if (eq order 'refill-first)
                    (progn
                      (mx-quietly (funcall refill-cb "mxtest"
                                           (mx-page 95000 "tF")))
                      (let ((pos (point)))
                        (mx-quietly (funcall jump-cb "mxtest"
                                             (mx-page 80000 "tJ" t)))
                        (mx-check "refill first: the stale jump page is ignored"
                                  (list elneo-room--backfilled
                                        elneo-room--end-token
                                        (and (string-search "filler"
                                                            (buffer-string)) t)
                                        (and (string-search "the parent"
                                                            (buffer-string)) t))
                                  (list t "tF" t nil))
                        (mx-check "refill first: point stays where it landed"
                                  (point) pos)))
                  (mx-quietly (funcall jump-cb "mxtest"
                                       (mx-page 80000 "tJ" t)))
                  (mx-check "jump first: the stale jump page is dropped"
                            (list elneo-room--backfilled
                                  elneo-room--end-token
                                  (and (string-search "the parent"
                                                      (buffer-string)) t))
                            (list t "t0" nil))
                  (mx-quietly (funcall refill-cb "mxtest"
                                       (mx-page 95000 "tF")))
                  (mx-check "jump first: the refill still renders first"
                            (list elneo-room--backfilled
                                  elneo-room--end-token
                                  (and (string-search "filler"
                                                      (buffer-string)) t)
                                  (and (string-search "the parent"
                                                      (buffer-string)) t))
                            (list t "tF" t nil)))))))

        ;; --- a jump started during a refill is cancelled at once ---
        (mx-room)
        (setq said nil)
        (with-current-buffer buf
          (mx-quietly (elneo-room-refetch))
          (let ((before-requests (length requests)))
            (mx-quietly (elneo-room--jump-to-reply "$parent"))
            (mx-check "a jump during a refill ends immediately"
                      (list elneo-room--jump-target
                            elneo-room--jump-origin
                            (and (string-search
                                  "search for the referenced message ended"
                                  (or (car said) ""))
                                 t)
                            (- (length requests) before-requests))
                      (list nil nil t 0))))

        ;; --- a stale failed ack after a refill is dropped too ---
        (mx-room)
        (setq said nil)
        (with-current-buffer buf
          (mx-quietly (elneo-room--jump-to-reply "$parent"))
          (let ((jump-cb (mx-callback "t0")))
            (mx-quietly (elneo-room-refetch))
            (let ((timers nil))
              (cl-letf (((symbol-function 'run-with-timer)
                         (lambda (&rest _) (push 'armed timers))))
                (mx-quietly
                 (funcall jump-cb "mxtest"
                          (list (cons '@ok nil) (cons '@error "boom")))))
              (mx-check "stale failure: no notice, retry, or timer"
                        (list elneo-room--backfilled
                              elneo-room--end-token
                              elneo-room--notice
                              elneo-room--history-retries
                              timers
                              (and (string-search "the reply"
                                                  (buffer-string)) t))
                        (list t "t0" nil 0 nil t)))))

        ;; --- daemon re-activation during a jump drops the stale answer ---
        (mx-room)
        (setq said nil)
        (with-current-buffer buf
          (mx-quietly (elneo-room--jump-to-reply "$parent"))
          (let ((jump-cb (mx-callback "t0")))
            (setq said nil)
            (mx-quietly (elneo-room--invalidate-on-activate "mxtest"))
            (mx-check "activation ends the jump"
                      elneo-room--jump-target nil)
            (mx-check "activation says the search ended"
                      (car said)
                      "Matrix: search for the referenced message ended")
            (mx-quietly (funcall jump-cb "mxtest"
                                 (mx-page 80000 "tJ" t)))
            (mx-check "activation: the stale jump page is ignored"
                      (list elneo-room--backfilled
                            elneo-room--end-token
                            (and (string-search "the parent"
                                                (buffer-string)) t))
                      (list t nil nil))))

        ;; --- a thread refill during a reply jump drops the stale jump
        ;; page, whichever page lands first ---
        (when (buffer-live-p buf) (kill-buffer buf))
        (dolist (order '(refill-first jump-first))
          (let (thread)
            (cl-letf (((symbol-function 'elneo-room-thread-messages) #'ignore)
                      ((symbol-function 'pop-to-buffer) #'ignore))
              (setq thread (elneo-thread-open "mxtest" "!r:mxtest.org" "$root")))
            (unwind-protect
                (with-current-buffer thread
                  (mx-quietly
                   (elneo-thread--on-history
                    "mxtest"
                    (mx-thread-page
                     (list (append (mx-entry "$reply" 100000 "the reply")
                                   (list (cons 'reply_to "$parent")
                                         (cons 'thread_root "$root"))))
                     "tokJ1")))
                  (goto-char (point-max))
                  (search-backward "older message")
                  (let ((fetches nil) (t-callbacks nil) fire)
                    (cl-letf (((symbol-function 'elneo-room-thread-messages)
                               (lambda (_p _room _root _limit from cb)
                                 (push from fetches)
                                 (push (cons from cb) t-callbacks)))
                              ((symbol-function 'run-with-idle-timer)
                               (lambda (_secs _fn cb &rest args)
                                 (setq fire (lambda () (apply cb args))))))
                      (mx-quietly (elneo-room--ret))
                      (let ((jump-cb (cdr (assoc "tokJ1" t-callbacks))))
                        (mx-check "the thread jump asks for an older page"
                                  fetches '("tokJ1"))
                        (setq said nil)
                        (mx-quietly
                         (elneo-room--on-keys-updated "mxtest" "!r:mxtest.org")
                         (funcall fire))
                        (let ((refill-cb (cdr (assoc nil t-callbacks))))
                          (mx-check "the thread refill ends the jump"
                                    elneo-room--jump-target nil)
                          (mx-check "the thread refill says the search ended"
                                    (car said)
                                    "Matrix: search for the referenced message ended")
                          (let ((fresh (mx-thread-page
                                        (list (append
                                               (mx-entry "$fresh" 95000 "fresh reply")
                                               (list (cons 'thread_root "$root"))))
                                        "tokF"))
                                (stale (mx-thread-page
                                        (list (append
                                               (mx-entry "$parent" 80000 "the parent")
                                               (list (cons 'thread_root "$root"))))
                                        "tokJ")))
                            (if (eq order 'refill-first)
                                (progn
                                  (mx-quietly (funcall refill-cb "mxtest" fresh))
                                  (let ((pos (point)))
                                    (mx-quietly (funcall jump-cb "mxtest" stale))
                                    (mx-check "thread refill first: stale jump page ignored"
                                              (list elneo-room--backfilled
                                                    elneo-room--end-token
                                                    (and (string-search "fresh reply"
                                                                        (buffer-string)) t)
                                                    (and (string-search "the parent"
                                                                        (buffer-string)) t))
                                              (list t "tokF" t nil))
                                    (mx-check "thread refill first: point stays put"
                                              (point) pos)))
                              (mx-quietly (funcall jump-cb "mxtest" stale))
                              (mx-check "thread jump first: stale jump page dropped"
                                        (list elneo-room--jump-target
                                              (and (string-search "the parent"
                                                                  (buffer-string)) t))
                                        (list nil nil))
                              (mx-quietly (funcall refill-cb "mxtest" fresh))
                              (mx-check "thread jump first: refill renders first"
                                        (list elneo-room--backfilled
                                              elneo-room--end-token
                                              (and (string-search "fresh reply"
                                                                  (buffer-string)) t)
                                              (and (string-search "the parent"
                                                                  (buffer-string)) t))
                                        (list t "tokF" t nil)))))))))
              (when (buffer-live-p thread) (kill-buffer thread)))))

        ;; --- a thread jump started during a refill is cancelled at once ---
        (when (buffer-live-p buf) (kill-buffer buf))
        (let ((thread
               (cl-letf (((symbol-function 'elneo-room-thread-messages) #'ignore)
                         ((symbol-function 'pop-to-buffer) #'ignore))
                 (elneo-thread-open "mxtest" "!r:mxtest.org" "$root"))))
          (unwind-protect
              (with-current-buffer thread
                (mx-quietly
                 (elneo-thread--on-history
                  "mxtest"
                  (mx-thread-page
                   (list (append (mx-entry "$reply" 100000 "the reply")
                                 (list (cons 'thread_root "$root"))))
                   "tokT")))
                (elneo-room--begin-refill)
                (setq said nil)
                (mx-quietly (elneo-room--jump-to-reply "$parent"))
                (mx-check "a thread jump during a refill ends immediately"
                          (list elneo-room--jump-target
                                elneo-room--jump-origin
                                (and (string-search
                                      "search for the referenced message ended"
                                      (or (car said) ""))
                                     t))
                          (list nil nil t)))
            (kill-buffer thread)))

        ;; --- a thread view's failed page ends its search too ---
        (let ((thread
               (cl-letf (((symbol-function 'elneo-room-thread-messages) #'ignore)
                         ((symbol-function 'pop-to-buffer) #'ignore))
                 (elneo-thread-open "mxtest" "!r:mxtest.org" "$root"))))
          (unwind-protect
              (with-current-buffer thread
                (setq elneo-room--backfilled t
                      elneo-room--jump-target "$parent"
                      said nil)
                (mx-quietly
                 (elneo-thread--page-failed
                  (list (cons '@ok nil) (cons '@error "boom"))))
                (mx-check "a failed thread page ends the search"
                          elneo-room--jump-target nil))
            (kill-buffer thread))))
    (when (buffer-live-p buf) (kill-buffer buf)))

  (message "results: %d passed, %d failed" pass fail)
  (kill-emacs (if (zerop fail) 0 1)))
