;;; update-room-merge-test.el --- stale summaries keep newer live activity -*- lexical-binding: t; -*-

;; A room summary snapshotted before a live message can arrive after
;; it.  The client keeps the newer activity/preview/event-id from the
;; live update while still taking the rest of the summary.
;;
;; Run: emacs -Q --batch -L lisp -l test/update-room-merge-test.el

(require 'elneo-client)

(let ((pass 0) (fail 0))
  (defun mx-check (label got expected)
    (if (equal got expected)
        (progn (cl-incf pass) (message "ok: %s" label))
      (cl-incf fail)
      (message "FAIL: %s — got %S, expected %S" label got expected)))

  (let ((elneo--rooms (make-hash-table :test 'equal))
        (old (list :profile "p" :room-id "!r:hs" :display-name "Old"
                   :last-activity 200 :preview "new" :last-event-id "$new")))
    (puthash (cons "p" "!r:hs") old elneo--rooms)
    (let ((elneo-room-update-hook nil))
      (elneo-client--on-update-room
       "p"
       '((room . ((room_id . "!r:hs") (display_name . "Renamed")
                  (last_activity . 100) (last_event_preview . "old")
                  (last_event_id . "$old"))))))
    (let ((rec (gethash (cons "p" "!r:hs") elneo--rooms)))
      (mx-check "older summary: activity stays on the live event"
                (plist-get rec :last-activity) 200)
      (mx-check "older summary: preview stays on the live event"
                (plist-get rec :preview) "new")
      (mx-check "older summary: event id stays on the live event"
                (plist-get rec :last-event-id) "$new")
      (mx-check "older summary: other fields still update"
                (plist-get rec :display-name) "Renamed")))

  (let ((elneo--rooms (make-hash-table :test 'equal))
        (elneo-room-update-hook nil)
        (key (cons "p" "!r:hs")))
    (puthash key (list :profile "p" :room-id "!r:hs"
                       :last-activity 200 :preview "old" :last-event-id "$old")
             elneo--rooms)
    (elneo-client--on-update-room
     "p"
     '((room . ((room_id . "!r:hs") (last_activity . 300)
                (last_event_preview . "newer") (last_event_id . "$newer")))))
    (let ((rec (gethash key elneo--rooms)))
      (mx-check "newer summary: activity advances"
                (plist-get rec :last-activity) 300)
      (mx-check "newer summary: preview advances"
                (plist-get rec :preview) "newer")
      (mx-check "newer summary: event id advances"
                (plist-get rec :last-event-id) "$newer")))

  (let ((elneo--rooms (make-hash-table :test 'equal))
        (elneo-room-update-hook nil)
        (key (cons "p" "!r:hs")))
    (puthash key (list :profile "p" :room-id "!r:hs"
                       :last-activity 200 :preview "kept" :last-event-id "$kept")
             elneo--rooms)
    (elneo-client--on-update-room
     "p"
     '((room . ((room_id . "!r:hs") (last_activity . nil)
                (last_event_preview . nil) (last_event_id . nil)))))
    (let ((rec (gethash key elneo--rooms)))
      (mx-check "timestampless summary: known activity is not wiped"
                (list (plist-get rec :last-activity)
                      (plist-get rec :preview)
                      (plist-get rec :last-event-id))
                '(200 "kept" "$kept"))))

  (let ((elneo--rooms (make-hash-table :test 'equal))
        (elneo-room-update-hook nil)
        (key (cons "p" "!r:hs")))
    (puthash key (list :profile "p" :room-id "!r:hs" :last-activity nil)
             elneo--rooms)
    (elneo-client--on-update-room
     "p"
     '((room . ((room_id . "!r:hs") (last_activity . 100)
                (last_event_preview . "first") (last_event_id . "$first")))))
    (mx-check "no prior activity: the summary's activity lands"
              (plist-get (gethash key elneo--rooms) :last-activity) 100))

  (let ((elneo--rooms (make-hash-table :test 'equal))
        (elneo-new-message-hook nil)
        (key (cons "p" "!r:hs"))
        (seen nil))
    (puthash key (list :profile "p" :room-id "!r:hs"
                       :last-activity 200 :preview "hello"
                       :last-event-id "$hello")
             elneo--rooms)
    (let ((elneo-new-message-hook
           (list (lambda (msg) (push msg seen)))))
      (elneo-client--on-update-new-message
       "p"
       '((room_id . "!r:hs") (event_id . "$join")
         (msgtype . "m.member") (body . "Bob joined the room") (ts . 300))))
    (let ((rec (gethash key elneo--rooms)))
      (mx-check "member event: activity stays on the real message"
                (plist-get rec :last-activity) 200)
      (mx-check "member event: preview stays on the real message"
                (plist-get rec :preview) "hello")
      (mx-check "member event: event id stays on the real message"
                (plist-get rec :last-event-id) "$hello")
      (mx-check "member event: still forwarded to the timeline hook"
                (length seen) 1)
      (mx-check "member event: hook keeps the m.member msgtype"
                (plist-get (car seen) :msgtype) "m.member"))

    (let ((elneo-new-message-hook
           (list (lambda (msg) (push msg seen)))))
      (elneo-client--on-update-new-message
       "p"
       '((room_id . "!r:hs") (event_id . "$text")
         (msgtype . "m.text") (body . "hi") (ts . 400))))
    (let ((rec (gethash key elneo--rooms)))
      (mx-check "message event: activity advances"
                (plist-get rec :last-activity) 400)
      (mx-check "message event: preview advances"
                (plist-get rec :preview) "hi")
      (mx-check "message event: event id advances"
                (plist-get rec :last-event-id) "$text")
      (mx-check "message event: hook also fires"
                (length seen) 2)))

  (message "update-room-merge-test: %d passed, %d failed" pass fail)
  (kill-emacs (if (= fail 0) 0 1)))
