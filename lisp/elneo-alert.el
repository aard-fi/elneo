;;; elneo-alert.el --- Route incoming Matrix messages into alert.el -*- lexical-binding: t -*-

;; This file is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation; either version 3, or (at your option)
;; any later version.

;;; Commentary:

;; Opt-in bridge between live Matrix messages and the alert.el
;; ecosystem: each incoming message from another user produces one
;; `alert' call, carrying :category 'matrix, the live room buffer (for
;; status-based escalation) and a :data plist with the jump context
;; (:profile, :room-id, :event-id).  alert.el passes :data through to
;; style notifiers untouched, so an inbox consumer can implement
;; RET-jump-to-message via `elneo-room-jump-to-event' without any
;; advice — unlike telega, which calls alert deep inside its own code,
;; the Matrix side controls the call site.
;;
;; Enable with (require 'elneo-alert); the `alert' dependency stays
;; out of the core files.

;;; Code:

(require 'alert)
(require 'cl-lib)
(require 'elneo-client)

(declare-function elneo-room--buffer-for "elneo-room" (profile room-id))
(declare-function elneo-room--find-body-anchor "elneo-room" (id))
(declare-function elneo-room-bar-visible-p "elneo-room-bar" ())
(declare-function elneo-room-jump-to-event "elneo-room"
                  (profile room-id event-id))
(declare-function elneo-server--user-id "elneo-server" (profile))
(declare-function android-notifications-notify "androidselect.c" (&rest args))

(defgroup elneo-alert nil
  "Alerting for incoming Matrix messages."
  :group 'elneo
  :prefix "elneo-alert-")

(defcustom elneo-alert-enable t
  "Master switch for Matrix alerting.
Nil suppresses every alert (the hook consumer stays installed)."
  :type 'boolean
  :group 'elneo-alert)

;; Kept as an alias so existing configs keep working: the canonical
;; variable lives in elneo-client.el next to `elneo-room-muted-p',
;; the one predicate every UI uses.
(defvaralias 'elneo-alert-muted-modes 'elneo-muted-notification-modes)

(defcustom elneo-alert-skip-when 'buffer-or-bar
  "When a message you can already see should not alert.
nil always alerts (subject to the other filters).  `buffer' skips
the alert when the room's buffer is displayed in any window on
screen.  `buffer-or-bar', the default, also skips it when the room
bar is on screen: its unread badges and activity reordering
already surface every message, so the alert (and any flash the
alert style adds on top) would be pure noise.  Visibility follows
live windows only — under eyebrowse, a bar or room parked in
another perspective counts as not visible.  On Android a backgrounded
app keeps its windows but shows nothing, so visibility is ignored
unless some frame has focus."
  :type '(choice (const :tag "Always alert (except own/muted)" nil)
                 (const :tag "Skip when the room buffer is displayed" buffer)
                 (const :tag "Skip when the room buffer or the room bar is displayed"
                        buffer-or-bar))
  :group 'elneo-alert)

(defvar elneo-alert--seen (make-hash-table :test 'equal)
  "Event ids that already went through the alert pipeline.
The daemon re-sends live messages when a sync gap closes (e.g.
after reconnecting), which would otherwise double-alert.  Cleared
wholesale when large: replays trail the original by seconds.")

(defun elneo-alert--event-fresh-p (event-id)
  "Non-nil when EVENT-ID has not alerted yet, recording it now."
  (when (> (hash-table-count elneo-alert--seen) 500)
    (clrhash elneo-alert--seen))
  (if (gethash event-id elneo-alert--seen)
      nil
    (puthash event-id t elneo-alert--seen)
    t))

(defun elneo-alert--bar-visible-p ()
  "Non-nil when the room bar is on screen.
Nil when elneo-room-bar is not loaded — an unloaded bar cannot
be visible."
  (and (fboundp 'elneo-room-bar-visible-p)
       (elneo-room-bar-visible-p)))

(defun elneo-alert--mentions-me-p (msg)
  "Non-nil when MSG carries an m.mentions block that targets me.
Either it lists this profile's own Matrix user id (MSC3952), or it
sets the @room everyone-flag.  A nil `m.mentions' block — the
overwhelmingly common case — targets no one."
  (let ((mentions (plist-get msg :mentions)))
    (and mentions
         (or (eq (plist-get mentions :room) t)
             (and (plist-get mentions :user-ids)
                  (member (elneo-server--user-id (plist-get msg :profile))
                          (plist-get mentions :user-ids)))))))

(defun elneo-alert--room-buffer (profile room-id)
  "The live room buffer for PROFILE's ROOM-ID, or nil.
Nil also when elneo-room is not yet loaded: this hook consumer can
fire before any room buffer (or the room module) exists, and there
is no visibility to pass on — the same reason the bar lookup below
is fboundp-guarded."
  (and (fboundp 'elneo-room--buffer-for)
       (elneo-room--buffer-for profile room-id)))

(defun elneo-alert--app-backgrounded-p ()
  "Non-nil when the Android app is definitely in the background.
Nil elsewhere and while the focus state is unknown."
  (and (featurep 'android)
       (eq (frame-focus-state) nil)))

(defun elneo-alert--should-alert-p (msg room)
  "Non-nil when MSG in ROOM should produce an alert.
Own messages never alert; neither — per `elneo-alert-skip-when' —
does anything you can already see on screen.  Muted rooms stay
quiet unless the sender explicitly mentioned me: an @-mention or
@room is the signal to override the mute (this is exactly what the
\"mentions and keywords\" and \"mute\" modes mean, and the daemon
ships `m.mentions' so the client honors it).
A room with no record yet (a brand-new room whose first message
races its summary) or a nil notification mode (the daemon's
\"unset\", i.e. the server default of all messages) alerts: both
mean \"ordinary messages ping\", which is what `elneo-room-muted-p'
already tests for."
  (let* ((buffer (and room
                      (elneo-alert--room-buffer
                       (plist-get msg :profile) (plist-get msg :room-id)))))
    (and (not (plist-get msg :is-own))
         (or (elneo-alert--mentions-me-p msg)
             (not (elneo-room-muted-p room)))
         (not (and elneo-alert-skip-when
                   (not (elneo-alert--app-backgrounded-p))
                   (or (and (memq elneo-alert-skip-when '(buffer buffer-or-bar))
                            (elneo-buffer-visible-p buffer))
                       (and (eq elneo-alert-skip-when 'buffer-or-bar)
                            (elneo-alert--bar-visible-p))))))))

(defun elneo-alert--message-text (msg)
  "The alert text for MSG: sender and body, or a media-type label."
  (let ((body (plist-get msg :body))
        (msgtype (or (plist-get msg :msgtype) "m.text"))
        (who (or (plist-get msg :sender-name) (plist-get msg :sender) "?")))
    (cond ((and body (> (length body) 0))
           (format "%s: %s" who body))
          ((string-prefix-p "m.image" msgtype) (format "%s sent an image" who))
          ((string-prefix-p "m.sticker" msgtype) (format "%s sent a sticker" who))
          ((string-prefix-p "m.audio" msgtype) (format "%s sent an audio message" who))
          ((string-prefix-p "m.video" msgtype) (format "%s sent a video" who))
          ((string-prefix-p "m.file" msgtype) (format "%s sent a file" who))
          (t (format "%s sent a message" who)))))

(defun elneo-alert-notify (msg room)
  "Send one new-message MSG for ROOM through `alert'.
The alert carries :category \\='matrix, the live room buffer as
:buffer (only for status-based escalation — notifiers that want
jump context use :data) and a :data plist with the profile, room id
and event id.  This is the single choke point for Matrix alerting,
the direct analogue of `telega-notifications--chat-msg0'."
  (let* ((profile (plist-get msg :profile))
         (room-id (plist-get msg :room-id))
         (buffer (elneo-alert--room-buffer profile room-id)))
    (alert (elneo-alert--message-text msg)
           :title (format "Matrix: %s"
                          (or (plist-get room :display-name) room-id))
           :severity 'normal
           :category 'matrix
           :buffer buffer
           :data (list :profile profile
                       :room-id room-id
                       :event-id (plist-get msg :event-id)
                       :ts (plist-get msg :ts)))))

;;; Android notifications

(defcustom elneo-alert-android-group "Matrix"
  "Notification channel for Android alerts.
Android keeps a channel's urgency from first use.  A profile can
override this through `elneo-alert-android-profiles'."
  :type 'string
  :group 'elneo-alert)

(defcustom elneo-alert-android-profiles nil
  "Per-profile overrides for Android notifications.
An alist mapping a profile name to a plist with any of these keys:

  :label  Inserted into the title, e.g. \"Matrix (Work): Team\".
  :icon   An `android.R.drawable' name, e.g. \"stat_notify_chat\".
          Small icons are tinted monochrome.  Unknown names fall back
          to the default alert icon.
  :group  Notification channel; overrides `elneo-alert-android-group'."
  :type '(alist :key-type string
                :value-type
                (plist :key-type symbol
                       :value-type (choice string (const nil))
                       :options (:label :icon :group)))
  :group 'elneo-alert)

(defun elneo-alert--android-profile-plist (profile)
  "The `elneo-alert-android-profiles' options for PROFILE, or nil."
  (cdr (assoc profile elneo-alert-android-profiles)))

(defun elneo-alert--android-group-for (profile)
  "The Android notification channel for PROFILE."
  (or (plist-get (elneo-alert--android-profile-plist profile) :group)
      elneo-alert-android-group))

(defun elneo-alert--android-title (info label)
  "INFO's title, tagged with LABEL when non-nil."
  (let ((title (or (plist-get info :title) "Matrix")))
    (cond ((not label) title)
          ((string-prefix-p "Matrix: " title)
           (concat "Matrix (" label "): "
                   (substring title (length "Matrix: "))))
          (t (format "%s (%s)" title label)))))

(defvar elneo-alert--android-ids (make-hash-table :test 'equal)
  "Notification id per profile and room, so a room replaces its own.")

(defvar elneo-alert--android-shown (make-hash-table :test 'equal)
  "Notifications believed to be in the shade, keyed like
`elneo-alert--android-ids'.  Value is (:id ID :event-id EVENT :ts TS).")

(defvar elneo-alert--android-last-id 0
  "Highest notification id handed out; ids are never reused in this process.")

(defun elneo-alert--android-key (profile room-id)
  "The hash key for PROFILE's ROOM-ID."
  (concat profile "\0" room-id))

(defun elneo-alert--android-id (profile room-id)
  "The Android notification id for PROFILE's ROOM-ID, assigning one."
  (let ((key (elneo-alert--android-key profile room-id)))
    (or (gethash key elneo-alert--android-ids)
        (puthash key (cl-incf elneo-alert--android-last-id)
                 elneo-alert--android-ids))))

(defun elneo-alert--android-forget (profile room-id event-id)
  "Drop the live record for PROFILE's ROOM-ID if it shows EVENT-ID."
  (let* ((key (elneo-alert--android-key profile room-id))
         (entry (gethash key elneo-alert--android-shown)))
    (when (and entry (equal (plist-get entry :event-id) event-id))
      (remhash key elneo-alert--android-shown))))

(defun elneo-alert--android-event-ts (profile room-id event-id)
  "Timestamp of EVENT-ID in PROFILE's ROOM-ID buffer, when loaded."
  (let ((buffer (elneo-alert--room-buffer profile room-id)))
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        (when-let* ((pos (and (fboundp 'elneo-room--find-body-anchor)
                              (elneo-room--find-body-anchor event-id))))
          (get-text-property pos 'elneo-room-ts))))))

(defun elneo-alert--android-jump (profile room-id event-id)
  "Open PROFILE's ROOM-ID at EVENT-ID from a notification tap.
Loads elneo-room first; errors are reported as messages."
  (condition-case err
      (progn
        (require 'elneo-room)
        (elneo-room-jump-to-event profile room-id event-id))
    (error
     (message "Matrix: cannot open %s: %s" event-id
              (error-message-string err)))))

(defun elneo-alert--android-mark-read (profile room-id event-id)
  "Mark PROFILE's ROOM-ID read up to EVENT-ID; errors are reported."
  (condition-case err
      (progn
        (require 'elneo-room)
        (elneo-room-mark-read profile room-id event-id))
    (error
     (message "Matrix: cannot mark %s read: %s" event-id
              (error-message-string err)))))

(defun elneo-alert--android-notify (info)
  "Display INFO as an Android notification.
Tap jumps to the message; \"Mark read\" marks it read in place.  One
notification per room.  Android 13+ needs POST_NOTIFICATIONS (App
info > Emacs > Notifications); without it notifications are dropped."
  (let* ((data (plist-get info :data))
         (profile (plist-get data :profile))
         (room-id (plist-get data :room-id))
         (event-id (plist-get data :event-id))
         (settings (elneo-alert--android-profile-plist profile))
         (label (plist-get settings :label))
         (icon (plist-get settings :icon))
         (id (elneo-alert--android-id profile room-id))
         (ts (or (plist-get data :ts)
                 (elneo-alert--android-event-ts
                  profile room-id event-id))))
    (prog1
        (apply #'android-notifications-notify
               (append
                (list
                 :title (elneo-alert--android-title info label)
                 :body (or (plist-get info :message) "")
                 :group (elneo-alert--android-group-for profile)
                 :urgency 'normal
                 :timeout 0
                 :replaces-id id
                 :actions '("mark-read" "Mark read")
                 :on-action
                 (lambda (_id action)
                   (elneo-alert--android-forget profile room-id event-id)
                   (pcase action
                     ("default"
                      (elneo-alert--android-jump
                       profile room-id event-id))
                     ("mark-read"
                      (elneo-alert--android-mark-read
                       profile room-id event-id))))
                 :on-close
                 (lambda (_id _reason)
                   (elneo-alert--android-forget
                    profile room-id event-id)))
                (when icon (list :icon icon))))
      (puthash (elneo-alert--android-key profile room-id)
               (list :id id :event-id event-id :ts ts)
               elneo-alert--android-shown))))

(defun elneo-alert--android-dismiss (profile room-id)
  "Dismiss PROFILE's ROOM-ID notification if still in the shade.
Emacs cannot cancel notifications, so re-post the same id with empty
text and a 1 ms timeout; Android drops the replacement."
  (let* ((key (elneo-alert--android-key profile room-id))
         (entry (gethash key elneo-alert--android-shown)))
    (when entry
      (remhash key elneo-alert--android-shown)
      (condition-case err
          (android-notifications-notify
           :title ""
           :body ""
           :group (elneo-alert--android-group-for profile)
           :urgency 'normal
           :timeout 1
           :replaces-id (plist-get entry :id)
           :on-close #'ignore)
        (error
         (message "Matrix: cannot dismiss notification: %s"
                  (error-message-string err)))))))

(defun elneo-alert--android-read-covers-p (profile room-id event-id ts entry)
  "Non-nil when reading up to EVENT-ID/TS covers ENTRY's notification.
EVENT-ID nil means a mark without a target.  TS nil means unknown;
then only the room's newest event or an event in an open buffer counts."
  (let ((shown-id (plist-get entry :event-id))
        (shown-ts (plist-get entry :ts)))
    (or (null event-id)
        (equal event-id shown-id)
        (and (numberp ts) (numberp shown-ts) (>= ts shown-ts))
        (and (null ts)
             (or (equal event-id
                        (plist-get (elneo-room-get profile room-id)
                                   :last-event-id))
                 (let ((read-ts (elneo-alert--android-event-ts
                                 profile room-id event-id)))
                   (and (numberp read-ts)
                        (numberp shown-ts)
                        (>= read-ts shown-ts))))))))

(defun elneo-alert--android-on-own-read (update)
  "On `elneo-own-read-receipt-update-hook': dismiss UPDATE's notification
when the read covers it."
  (let* ((profile (plist-get update :profile))
         (room-id (plist-get update :room-id))
         (event-id (plist-get update :event-id))
         (ts (plist-get update :ts))
         (entry (gethash (elneo-alert--android-key profile room-id)
                         elneo-alert--android-shown)))
    (when (and entry
               (elneo-alert--android-read-covers-p
                profile room-id event-id ts entry))
      (elneo-alert--android-dismiss profile room-id))))

(when (and (fboundp 'android-notifications-notify)
           (fboundp 'alert-define-style))
  (alert-define-style 'elneo-android
                      :title "Android notifications"
                      :notifier #'elneo-alert--android-notify))

(defun elneo-alert--on-new-message (msg)
  "elneo-new-message-hook consumer: filter MSG, notify via `alert'.
An event is recorded as seen only once it passes the filters, so a
message suppressed while you were watching the room can still alert
when a sync-gap replay brings it back.  Member system lines (\"X
joined the room\", protocol 4) are not messages and never alert."
  (when (and elneo-alert-enable
             (not (equal (plist-get msg :msgtype) "m.member")))
    (let ((room (elneo-room-get (plist-get msg :profile)
                                (plist-get msg :room-id))))
      (when (and (elneo-alert--should-alert-p msg room)
                 (elneo-alert--event-fresh-p (plist-get msg :event-id)))
        (elneo-alert-notify msg room)))))

(add-hook 'elneo-new-message-hook #'elneo-alert--on-new-message)

(when (fboundp 'android-notifications-notify)
  (add-hook 'elneo-own-read-receipt-update-hook
            #'elneo-alert--android-on-own-read))

(provide 'elneo-alert)
;;; elneo-alert.el ends here
