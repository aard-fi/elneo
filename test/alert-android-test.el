;;; alert-android-test.el --- Android alert style and background skip -*- lexical-binding: t; -*-

;; Tests for the Android notification style: keywords, actions,
;; per-profile appearance, dismissal on read, backgrounded visibility.
;; Run: emacs -Q --batch -L lisp -l test/alert-android-test.el

(require 'elneo-client)

;; Batch -Q has no alert.el; stub what elneo-alert needs at load time.
(defvar mx-styles nil)
(defalias 'android-notifications-notify (lambda (&rest _) 0))
(defalias 'alert-define-style
  (lambda (name &rest args) (push (cons name args) mx-styles)))
(unless (featurep 'alert) (provide 'alert))

(require 'elneo-alert)
(require 'elneo-room)

(let ((pass 0) (fail 0))
  (defun mx-check (label got expected)
    (if (equal got expected)
        (progn (cl-incf pass) (message "ok: %s" label))
      (cl-incf fail)
      (message "FAIL: %s — got %S, expected %S" label got expected)))

  ;; --- style registration ---

  (mx-check "style: registered when the notification API exists"
            (and (assq 'elneo-android mx-styles) t) t)
  (mx-check "style: the Android notifier is attached"
            (plist-get (cdr (assq 'elneo-android mx-styles)) :notifier)
            'elneo-alert--android-notify)

  ;; --- the notifier's keyword contract ---

  (let ((notified nil))
    (mx-check "notify: returns the system's notification id"
              (cl-letf (((symbol-function 'android-notifications-notify)
                         (lambda (&rest args) (setq notified args) 42)))
                (elneo-alert--android-notify
                 (list :title "Matrix: Team"
                       :message "Alice: hello"
                       :data (list :profile "main" :room-id "!r:hs"
                                   :event-id "$e1"))))
              42)
    (mx-check "notify: title and body ride along"
              (list (plist-get notified :title) (plist-get notified :body))
              '("Matrix: Team" "Alice: hello"))
    (mx-check "notify: persistent, grouped, normal urgency"
              (list (plist-get notified :timeout)
                    (plist-get notified :group)
                    (plist-get notified :urgency))
              '(0 "Matrix" normal))
    (mx-check "notify: a replace id is a positive integer"
              (let ((id (plist-get notified :replaces-id)))
                (and (integerp id) (> id 0)))
              t)
    (mx-check "notify: one action button"
              (plist-get notified :actions)
              '("mark-read" "Mark read")))

  ;; --- one notification per room ---

  (let ((a (elneo-alert--android-id "main" "!a"))
        (b (elneo-alert--android-id "main" "!b")))
    (mx-check "ids: a room keeps its notification id"
              (= a (elneo-alert--android-id "main" "!a")) t)
    (mx-check "ids: different rooms get different ids"
              (/= a b) t)
    (mx-check "ids: accounts do not share an id"
              (/= a (elneo-alert--android-id "work" "!a")) t))

  ;; --- actions ---

  (let ((notified nil)
        (jumped nil)
        (read nil))
    (cl-letf (((symbol-function 'android-notifications-notify)
               (lambda (&rest args) (setq notified args)))
              ((symbol-function 'elneo-room-jump-to-event)
               (lambda (&rest args) (setq jumped args)))
                ((symbol-function 'elneo-room-mark-read)
                 (lambda (&rest args) (setq read args))))
      (elneo-alert--android-notify
       (list :title "Matrix: Team" :message "Alice: hello"
             :data (list :profile "main" :room-id "!r:hs" :event-id "$e1")))
      (let ((callback (plist-get notified :on-action)))
        (funcall callback 1 "default")
        (mx-check "action: tapping jumps to the event"
                  jumped '("main" "!r:hs" "$e1"))
        (funcall callback 1 "mark-read")
        (mx-check "action: the button marks the room read"
                  read '("main" "!r:hs" "$e1"))
        (setq jumped nil read nil)
        (funcall callback 1 "something-else")
        (mx-check "action: an unknown key does nothing"
                  (list jumped read) '(nil nil)))))

  ;; A failed jump reports instead of signalling out of the callback.
  (let ((notified nil)
        (message-text nil))
    (cl-letf (((symbol-function 'android-notifications-notify)
               (lambda (&rest args) (setq notified args)))
              ((symbol-function 'elneo-room-jump-to-event)
               (lambda (&rest _) (error "no room record")))
              ((symbol-function 'message)
               (lambda (fmt &rest args)
                 (setq message-text (apply #'format fmt args)))))
      (elneo-alert--android-notify
       (list :title "Matrix: Team" :message "Alice: hello"
             :data (list :profile "main" :room-id "!gone" :event-id "$e2")))
      (funcall (plist-get notified :on-action) 1 "default")
      (mx-check "action: a failed jump reports instead of signalling"
                (and message-text
                     (string-match-p "cannot open \\$e2" message-text)
                     t)
                t)))

  ;; --- per-profile appearance ---

  (let ((elneo-alert-android-profiles
         '(("work" :label "Work" :icon "stat_notify_email")
           ("private" :label "Private" :icon "stat_notify_chat"
                     :group "Matrix private")))
        (elneo-alert-android-group "Matrix")
        notified)
    (cl-letf (((symbol-function 'android-notifications-notify)
               (lambda (&rest args) (setq notified args) 1)))
      (elneo-alert--android-notify
       (list :title "Matrix: Team" :message "Alice: hi"
             :data (list :profile "work" :room-id "!r:work"
                         :event-id "$w1" :ts 100)))
      (mx-check "profile: label marks the title"
                (plist-get notified :title) "Matrix (Work): Team")
      (mx-check "profile: icon rides along"
                (plist-get notified :icon) "stat_notify_email")
      (mx-check "profile: group falls back to the default"
                (plist-get notified :group) "Matrix")
      (elneo-alert--android-notify
       (list :title "Matrix: Team" :message "Alice: hi"
             :data (list :profile "private" :room-id "!r:private"
                         :event-id "$p1" :ts 100)))
      (mx-check "profile: group override is used"
                (plist-get notified :group) "Matrix private")
      (mx-check "profile: profiles keep separate icons"
                (plist-get notified :icon) "stat_notify_chat")
      (elneo-alert--android-notify
       (list :title "Matrix: Team" :message "Alice: hi"
             :data (list :profile "plain" :room-id "!r:plain"
                         :event-id "$n1" :ts 100)))
      (mx-check "profile: unconfigured profile keeps the old title"
                (plist-get notified :title) "Matrix: Team")
      (mx-check "profile: unconfigured profile keeps the default icon"
                (member :icon notified) nil))
    (mx-check "profile: label attaches to arbitrary titles"
              (elneo-alert--android-title '(:title "Other") "Work")
              "Other (Work)"))

  ;; --- notifications retire when read elsewhere ---

  (mx-check "hook: own-read consumer is installed"
            (and (memq 'elneo-alert--android-on-own-read
                       elneo-own-read-receipt-update-hook)
                 t)
            t)

  (let ((elneo-alert-android-profiles
         '(("work" :label "Work" :icon "stat_notify_email"
                   :group "Work group")))
        (calls nil)
        (jumped nil))
    (cl-letf (((symbol-function 'android-notifications-notify)
               (lambda (&rest args)
                 (push args calls)
                 (or (plist-get args :replaces-id) 1)))
              ((symbol-function 'elneo-room-jump-to-event)
               (lambda (&rest args) (setq jumped args))))
      (elneo-alert--android-notify
       (list :title "Matrix: Team" :message "Alice: hi"
             :data (list :profile "work" :room-id "!r:read"
                         :event-id "$e2" :ts 200)))
      (let ((first (plist-get (car calls) :replaces-id)))
        (setq calls nil)
        (run-hook-with-args 'elneo-own-read-receipt-update-hook
                            (list :profile "work" :room-id "!r:read"
                                  :event-id "$e1" :ts 100))
        (mx-check "read: an older receipt keeps the notification"
                  calls nil)
        (run-hook-with-args 'elneo-own-read-receipt-update-hook
                            (list :profile "work" :room-id "!r:read"
                                  :event-id "$e3" :ts 300))
        (mx-check "read: a newer receipt re-posts the same id"
                  (and calls (plist-get (car calls) :replaces-id))
                  first)
        (mx-check "read: the replacement is blank and expires at once"
                  (list (plist-get (car calls) :title)
                        (plist-get (car calls) :body)
                        (plist-get (car calls) :timeout)
                        (plist-get (car calls) :group))
                  '("" "" 1 "Work group"))
        (mx-check "read: the replacement has no action buttons"
                  (plist-get (car calls) :actions) nil)
        (setq calls nil)
        (run-hook-with-args 'elneo-own-read-receipt-update-hook
                            (list :profile "work" :room-id "!r:read"
                                  :event-id "$e3" :ts 300))
        (mx-check "read: a notification is dismissed only once"
                  calls nil))

      ;; A swiped notification must not be re-posted by a later read.
      (setq calls nil)
      (elneo-alert--android-notify
       (list :title "Matrix: Team" :message "Alice: hi"
             :data (list :profile "work" :room-id "!r:read"
                         :event-id "$e4" :ts 400)))
      (let* ((notified (car calls))
             (close (plist-get notified :on-close)))
        (mx-check "close: the notifier registers a close callback"
                  (functionp close) t)
        (funcall close (plist-get notified :replaces-id) 'undefined))
      (setq calls nil)
      (run-hook-with-args 'elneo-own-read-receipt-update-hook
                          (list :profile "work" :room-id "!r:read"
                                :event-id "$e5" :ts 500))
      (mx-check "close: a swiped notification is not re-posted"
                calls nil)

      ;; An action closes the notification natively.
      (setq calls nil)
      (elneo-alert--android-notify
       (list :title "Matrix: Team" :message "Alice: hi"
             :data (list :profile "work" :room-id "!r:act"
                         :event-id "$a1" :ts 500)))
      (let ((notified (car calls)))
        (setq calls nil)
        (funcall (plist-get notified :on-action)
                 (plist-get notified :replaces-id) "default")
        (mx-check "action: tap still jumps"
                  jumped '("work" "!r:act" "$a1"))
        (run-hook-with-args 'elneo-own-read-receipt-update-hook
                            (list :profile "work" :room-id "!r:act"
                                  :event-id "$a2" :ts 600))
        (mx-check "action: an acted-on notification is not re-posted"
                  calls nil))

      ;; Local marks have no timestamp: only the matching event or the
      ;; room's newest event clears.
      (setq calls nil)
      (elneo-alert--android-notify
       (list :title "Matrix: Team" :message "Alice: hi"
             :data (list :profile "plain" :room-id "!r:local"
                         :event-id "$l2" :ts 700)))
      (setq calls nil)
      (run-hook-with-args 'elneo-own-read-receipt-update-hook
                          (list :profile "plain" :room-id "!r:local"
                                :event-id "$l2" :ts nil))
      (mx-check "local: a mark at the notified event dismisses it"
                (and calls (plist-get (car calls) :timeout)) 1)

      (setq calls nil)
      (elneo-alert--android-notify
       (list :title "Matrix: Team" :message "Alice: hi"
             :data (list :profile "plain" :room-id "!r:marker"
                         :event-id "$m2" :ts 800)))
      (setq calls nil)
      (run-hook-with-args 'elneo-own-read-receipt-update-hook
                          (list :profile "plain" :room-id "!r:marker"
                                :event-id "$m0" :ts nil))
      (mx-check "local: an old timestamp-less marker keeps it"
                calls nil)
      (puthash (cons "plain" "!r:marker")
               '(:last-event-id "$m3") elneo--rooms)
      (run-hook-with-args 'elneo-own-read-receipt-update-hook
                          (list :profile "plain" :room-id "!r:marker"
                                :event-id "$m3" :ts nil))
      (mx-check "local: a mark at the room's newest event dismisses it"
                (and calls (plist-get (car calls) :timeout)) 1)
      (remhash (cons "plain" "!r:marker") elneo--rooms)

      (setq calls nil)
      (elneo-alert--android-notify
       (list :title "Matrix: Team" :message "Alice: hi"
             :data (list :profile "plain" :room-id "!r:any"
                         :event-id "$x1" :ts 900)))
      (setq calls nil)
      (run-hook-with-args 'elneo-own-read-receipt-update-hook
                          (list :profile "plain" :room-id "!r:any"
                                :event-id nil :ts nil))
      (mx-check "local: a mark without a target dismisses it"
                (and calls (plist-get (car calls) :timeout)) 1)))

  ;; --- skip-when on a backgrounded app ---

  (let ((msg '(:profile "main" :room-id "!r:hs" :is-own nil))
        (room '(:notification-mode "all_messages"))
        (elneo-alert-skip-when 'buffer-or-bar))
    (cl-letf (((symbol-function 'elneo-alert--room-buffer)
               (lambda (_profile _room-id)
                 (get-buffer-create " *mx-android-room*")))
              ((symbol-function 'elneo-buffer-visible-p) (lambda (_b) t))
              ((symbol-function 'elneo-alert--bar-visible-p) (lambda () nil)))
      (cl-letf (((symbol-function 'featurep)
                 (lambda (feature) (eq feature 'android)))
                ((symbol-function 'frame-focus-state)
                 (lambda (&optional _frame) t)))
        (mx-check "foreground: a visible room stays quiet"
                  (elneo-alert--should-alert-p msg room) nil))
      (cl-letf (((symbol-function 'featurep)
                 (lambda (feature) (eq feature 'android)))
                ((symbol-function 'frame-focus-state)
                 (lambda (&optional _frame) nil)))
        (mx-check "background: a visible room still alerts"
                  (elneo-alert--should-alert-p msg room) t))
      (cl-letf (((symbol-function 'featurep)
                 (lambda (feature) (eq feature 'android)))
                ((symbol-function 'frame-focus-state)
                 (lambda (&optional _frame) 'unknown)))
        (mx-check "unknown focus: visibility still silences"
                  (elneo-alert--should-alert-p msg room) nil))
      (cl-letf (((symbol-function 'featurep) (lambda (_feature) nil))
                ((symbol-function 'frame-focus-state)
                 (lambda (&optional _frame) nil)))
        (mx-check "desktop: focus state does not override visibility"
                  (elneo-alert--should-alert-p msg room) nil))))

  (message "alert-android-test: %d passed, %d failed" pass fail)
  (kill-emacs (if (= fail 0) 0 1)))
