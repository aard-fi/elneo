;;; alert-replay-test.el --- suppressed messages stay eligible for replay -*- lexical-binding: t; -*-

;; An event suppressed by visibility must not be marked as seen: when a
;; sync-gap replay delivers it again while the room is hidden, it still
;; alerts, and only that delivery is marked seen.  Delivered events
;; stay deduplicated across replays.
;;
;; Run: emacs -Q --batch -L lisp -l test/alert-replay-test.el

(require 'elneo-client)

;; Batch -Q has no alert.el; stub what elneo-alert needs at load time.
(unless (featurep 'alert) (provide 'alert))
(require 'elneo-alert)

(let ((pass 0) (fail 0))
  (defun mx-check (label got expected)
    (if (equal got expected)
        (progn (cl-incf pass) (message "ok: %s" label))
      (cl-incf fail)
      (message "FAIL: %s — got %S, expected %S" label got expected)))

  (let ((elneo-alert-enable t)
        (elneo-alert-skip-when 'buffer)
        (visible t)
        (alerts 0)
        (msg (list :profile "p" :room-id "!r:hs" :event-id "$e1"
                   :sender "@s:hs" :sender-name "S" :body "hello"
                   :msgtype "m.text" :ts 100 :is-own nil)))
    (cl-letf (((symbol-function 'alert) (lambda (&rest _) (cl-incf alerts)))
              ((symbol-function 'elneo-alert--room-buffer)
               (lambda (_p _r) (get-buffer-create " *mx-replay*")))
              ((symbol-function 'elneo-buffer-visible-p)
               (lambda (_b) visible)))
      (elneo-alert--on-new-message msg)
      (mx-check "visible room: first delivery is suppressed" alerts 0)
      (mx-check "visible room: the suppressed event is not marked seen"
                (gethash "$e1" elneo-alert--seen) nil)

      (setq visible nil)
      (elneo-alert--on-new-message msg)
      (mx-check "hidden room: the replayed event alerts" alerts 1)

      (elneo-alert--on-new-message msg)
      (mx-check "hidden room: a second replay stays deduplicated" alerts 1)

      (setq visible nil)
      (elneo-alert--on-new-message
       (plist-put (copy-sequence msg) :event-id "$e2"))
      (elneo-alert--on-new-message
       (plist-put (copy-sequence msg) :event-id "$e2"))
      (mx-check "delivered event: a later replay does not alert again"
                alerts 2)))

  (message "alert-replay-test: %d passed, %d failed" pass fail)
  (kill-emacs (if (= fail 0) 0 1)))
