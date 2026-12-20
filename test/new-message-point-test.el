;;; new-message-point-test.el --- point when a message arrives in view -*- lexical-binding: t; -*-

;; A message arriving while the room's window shows its end moves point
;; on a message into the draft under `elneo-room-point-on-new-message'
;; `draft', and leaves it, and the window, alone under `keep'.  Point in
;; the draft stays put and the window scrolls under either value.  Under
;; `keep' the same choice covers own sends, own echoes, full room and
;; thread re-renders, non-selected windows, and the read mark.  Batch
;; Emacs never redisplays, so whether a window shows the buffer's end is
;; stated rather than computed.
;;
;; Run: emacs -Q --batch -L lisp -l test/new-message-point-test.el

(require 'cl-lib)
(require 'elneo-room)
(require 'elneo-thread)

(let ((pass 0) (fail 0)
      (n 0)
      (scrolls 0)
      (calls 0)
      (at-end t)
      buf)
  (defun mx-check (label got expected)
    (if (equal got expected)
        (progn (cl-incf pass) (message "ok: %s" label))
      (cl-incf fail)
      (message "FAIL: %s — got %S, expected %S" label got expected)))

  (defun mx-entry (id ts body)
    (list (cons 'event_id id) (cons 'sender "@a:mx.org")
          (cons 'body body) (cons 'ts ts) (cons 'msgtype "m.text")))

  (defmacro mx-with-stubs (&rest body)
    `(cl-letf (((symbol-function 'elneo-room-messages) #'ignore)
               ((symbol-function 'elneo-room-receipts) #'ignore)
               ((symbol-function 'elneo-room-mark-read) #'ignore)
               ((symbol-function 'elneo-server-live-p) (lambda (_p) t))
               ((symbol-function 'elneo-room--ensure-avatar) #'ignore)
               ((symbol-function 'elneo-room--window-at-end-p)
                (lambda (_w) at-end)))
       ,@body))

  ;; A room of four messages shown in the selected window, its end in
  ;; view, with "hello" in the draft.
  (defun mx-room ()
    (when (buffer-live-p buf) (kill-buffer buf))
    (delete-other-windows)
    (setq buf (get-buffer-create "*mx-new-message-room*")
          at-end t)
    (with-current-buffer buf
      (elneo-room-mode)
      (setq elneo-room--profile "mxtest"
            elneo-room--room-id "!r:mxtest.org")
      (puthash (cons "mxtest" "!r:mxtest.org") buf elneo-room--buffers))
    (switch-to-buffer buf)
    (mx-with-stubs
     (elneo-room--on-history
      "mxtest"
      (list (cons '@ok t) (cons 'room_id "!r:mxtest.org")
            (cons 'messages
                  (vconcat (cl-loop for i from 1 to 4
                                    collect (mx-entry (format "$n%d" i)
                                                      (+ 100000 i)
                                                      (format "message %d" i)))))
            (cons 'end "t0"))))
    (with-current-buffer buf
      (goto-char (point-max))
      (insert "hello")))

  (defun mx-arrive ()
    (cl-incf n)
    (let ((show-end (symbol-function 'elneo-room--show-end)))
      (mx-with-stubs
       (cl-letf (((symbol-function 'elneo-room--show-end)
                  (lambda (&rest args)
                    (cl-incf calls)
                    (let ((moved (apply show-end args)))
                      (when moved (cl-incf scrolls))
                      moved))))
         (elneo-room--on-new-message
          (list :profile "mxtest" :room-id "!r:mxtest.org"
                :event-id (format "$new%d" n) :sender "@b:mx.org"
                :sender-name "B" :ts (+ 200000 n) :msgtype "m.text"
                :body (format "arrived %d" n)))))))

  (defun mx-place ()
    (with-current-buffer buf
      (if (>= (point) (elneo-room--input-beg-pos))
          (list 'draft (- (point) (elneo-room--input-beg-pos)))
        (let ((id (elneo-room--event-id-enclosing (point))))
          (list id (- (point) (car (elneo-room--block-bounds id))))))))

  (defun mx-goto-in (id offset)
    (with-current-buffer buf
      (goto-char (+ (car (elneo-room--block-bounds id)) offset))))

  (unwind-protect
      (progn
        ;; --- `draft', the default: point on a message goes to the draft ---
        (mx-room)
        (mx-goto-in "$n3" 2)
        (setq scrolls 0)
        (let ((marks 0))
          (cl-letf (((symbol-function 'elneo-room--maybe-mark-read)
                     (lambda (&rest _) (cl-incf marks))))
            (mx-arrive))
          (mx-check "draft: point on a message moves to the draft's end"
                    (mx-place) '(draft 5))
          (mx-check "draft: the window scrolls" scrolls 1)
          (mx-check "draft: an arrival that scrolls marks it read"
                    marks 1))

        (let ((elneo-room-point-on-new-message 'keep))
          ;; --- `keep': point on a message stays, the window too ---
          (mx-room)
          (mx-goto-in "$n3" 2)
          (let ((first (with-current-buffer buf
                         (car (elneo-room--block-bounds "$n1"))))
                (marks 0))
            (set-window-start (selected-window) first)
            (setq scrolls 0 calls 0)
            (cl-letf (((symbol-function 'elneo-room--maybe-mark-read)
                       (lambda (&rest _) (cl-incf marks))))
              (mx-arrive))
            (mx-check "keep: point stays in its message, at its offset"
                      (mx-place) '("$n3" 2))
            (mx-check "keep: the window does not scroll" scrolls 0)
            (mx-check "keep: the window still starts at the first message"
                      (window-start) first)
            (mx-check "keep: a kept arrival leaves the read mark alone"
                      marks 0))
          (with-current-buffer buf
            (mx-check "keep: the new message is appended"
                      (and (elneo-room--find-msg-block "$new2") t) t)
            (let ((last-command-event ?r))
              (call-interactively (key-binding "r")))
            (mx-check "keep: r after the arrival replies to the message"
                      (list elneo-room--reply-to (elneo-room--draft-text))
                      '("$n3" "hello")))

          ;; --- `keep': point in the draft stays and the window scrolls ---
          (mx-room)
          (with-current-buffer buf
            (goto-char (+ (elneo-room--input-beg-pos) 2)))
          (setq scrolls 0)
          (mx-arrive)
          (mx-check "keep: point in the draft stays at its offset"
                    (mx-place) '(draft 2))
          (mx-check "keep: with point in the draft the window scrolls"
                    scrolls 1)

          ;; --- `keep': a second arrival after an unscrolled append ---
          (mx-room)
          (mx-goto-in "$n3" 2)
          (setq scrolls 0 calls 0)
          (mx-arrive)
          (setq at-end nil scrolls 0 calls 0)
          (mx-arrive)
          (mx-check "keep: a second arrival off the end leaves point alone"
                    (mx-place) '("$n3" 2))
          (mx-check "keep: and does not call show-end"
                    (list calls scrolls) '(0 0))

          ;; --- `keep': two windows; the other window's point decides ---
          (mx-room)
          (mx-goto-in "$n3" 2)
          (let* ((first-window (selected-window))
                 (second-window (split-window)))
            (unwind-protect
                (progn
                  (set-window-buffer second-window buf)
                  (select-window first-window)
                  (with-current-buffer buf
                    (set-window-point second-window (point-max)))
                  (let ((orig (symbol-function 'get-buffer-window)))
                    (setq scrolls 0)
                    (cl-letf (((symbol-function 'get-buffer-window)
                               (lambda (buffer &optional all)
                                 (if (eq buffer buf)
                                     second-window
                                   (funcall orig buffer all)))))
                      (mx-arrive)))
                  (mx-check "keep: a second window's scroll does not move point"
                            (mx-place) '("$n3" 2))
                  (mx-check "keep: the draft window keeps its draft offset"
                            (with-current-buffer buf
                              (- (window-point second-window)
                                 (elneo-room--input-beg-pos)))
                            5))
              (delete-window second-window)))

          ;; --- `keep': an own echo re-render keeps the cursor in its block ---
          (mx-room)
          (mx-goto-in "$n3" 2)
          (mx-with-stubs
           (elneo-room--apply-new-message
            buf (list :event-id "$n3" :sender-avatar "mxc://mxtest/avatar")))
          (mx-check "keep: an own-echo re-render keeps point in its block"
                    (mx-place) '("$n3" 2))

          ;; --- `keep': a full re-render with the end in view ---
          (mx-room)
          (mx-goto-in "$n3" 2)
          (let ((first (with-current-buffer buf
                         (car (elneo-room--block-bounds "$n1")))))
            (set-window-start (selected-window) first)
            (setq scrolls 0)
            (let ((show-end (symbol-function 'elneo-room--show-end)))
              (cl-letf (((symbol-function 'elneo-room--show-end)
                         (lambda (&rest args)
                           (let ((moved (apply show-end args)))
                             (when moved (cl-incf scrolls))
                             moved))))
                (with-current-buffer buf
                  (mx-with-stubs (elneo-room-toggle-trust-marks)))))
            (mx-check "keep: a full re-render keeps point in its message"
                      (mx-place) '("$n3" 2))
            (mx-check "keep: a full re-render does not scroll the window"
                      scrolls 0)
            (mx-check "keep: a full re-render keeps the window start"
                      (window-start) first))

          ;; --- `keep': an own send still follows to the end ---
          (mx-room)
          (mx-goto-in "$n3" 2)
          (let ((first (with-current-buffer buf
                         (car (elneo-room--block-bounds "$n1"))))
                (scrolls 0))
            (set-window-start (selected-window) first)
            (let ((show-end (symbol-function 'elneo-room--show-end)))
              (mx-with-stubs
               (cl-letf (((symbol-function 'elneo-room--show-end)
                          (lambda (&rest args)
                            (let ((moved (apply show-end args)))
                              (when moved (cl-incf scrolls))
                              moved)))
                         ((symbol-function 'elneo-send-message)
                          (lambda (&rest _) 1))
                         ((symbol-function 'read-string)
                          (lambda (&rest _) "follow me")))
                 (with-current-buffer buf
                   (elneo-room-send)))))
            (mx-check "keep: an own send moves point to the draft's end"
                      (mx-place) '(draft 5))
            (mx-check "keep: an own send scrolls the window to the new message"
                      (list scrolls (equal (window-start) first))
                      '(1 nil)))

          ;; --- `keep': a non-selected window at the end in the draft ---
          (mx-room)
          (let* ((room-window (selected-window))
                 (other-window (split-window)))
            (unwind-protect
                (progn
                  (set-window-buffer other-window
                                     (get-buffer-create "*mx-other*"))
                  (select-window other-window)
                  (with-current-buffer buf
                    (goto-char (+ (elneo-room--input-beg-pos) 2))
                    (set-window-point room-window (point))
                    (set-window-start room-window (point-min)))
                  (setq at-end t scrolls 0)
                  (let ((show-end (symbol-function 'elneo-room--show-end)))
                    (with-current-buffer buf
                      (mx-with-stubs
                       (cl-letf (((symbol-function 'elneo-room--show-end)
                                  (lambda (&rest args)
                                    (let ((moved (apply show-end args)))
                                      (when moved (cl-incf scrolls))
                                      moved))))
                         (elneo-room-toggle-trust-marks)))))
                  (mx-check "keep: a non-selected draft window keeps its draft point"
                            (with-current-buffer buf
                              (elneo-room--place-at (window-point room-window)))
                            '(draft . 2))
                  (mx-check "keep: a non-selected draft window does not skip the scroll"
                            scrolls 1)
                  (mx-check "keep: a non-selected draft window leaves the top"
                            (with-current-buffer buf
                              (> (window-start room-window) (point-min)))
                            t))
              (delete-window other-window))))

        ;; --- `keep': a full thread re-render anchors too ---
        (let* ((root (list :event-id "$root" :ts 1 :sender "@a:mx.org"
                           :is-own nil :msgtype "m.text" :body "the root"))
               (entries (list (list :event-id "$r1" :ts 2 :sender "@b:mx.org"
                                    :is-own nil :msgtype "m.text"
                                    :body "reply one" :thread-root "$root")
                              (list :event-id "$r2" :ts 3 :sender "@b:mx.org"
                                    :is-own nil :msgtype "m.text"
                                    :body "reply two" :thread-root "$root")))
               (tbuf nil))
          (unwind-protect
              (progn
                (delete-other-windows)
                (cl-letf (((symbol-function 'elneo-room-thread-messages)
                           #'ignore)
                          ((symbol-function 'pop-to-buffer) #'ignore))
                  (setq tbuf (elneo-thread-open
                              "mxtest" "!r:mxtest.org" "$root" root)))
                (switch-to-buffer tbuf)
                (let ((elneo-room-point-on-new-message 'keep))
                  (elneo-thread--render-first-page root entries "tok1")
                  (let ((first (car (elneo-room--block-bounds "$r1")))
                        (scrolls 0))
                    (set-window-start (selected-window) first)
                    (goto-char (+ 2 (car (elneo-room--block-bounds "$r2"))))
                    (let ((show-end (symbol-function 'elneo-room--show-end)))
                      (cl-letf (((symbol-function 'elneo-room--show-end)
                                 (lambda (&rest args)
                                   (let ((moved (apply show-end args)))
                                     (when moved (cl-incf scrolls))
                                     moved))))
                        (elneo-thread--render-first-page root entries "tok2")))
                    (let ((id (elneo-room--event-id-enclosing (point))))
                      (mx-check "keep: a full thread re-render keeps its message point"
                                (list id (- (point)
                                            (car (elneo-room--block-bounds id))))
                                '("$r2" 2)))
                    (mx-check "keep: a full thread re-render does not scroll"
                              scrolls 0)
                    (mx-check "keep: a full thread re-render keeps the window start"
                              (window-start) first))))
            (when (buffer-live-p tbuf)
              (kill-buffer tbuf))))

        ;; --- `keep': a thread draft point in a non-selected window ---
        (let* ((root (list :event-id "$root" :ts 1 :sender "@a:mx.org"
                           :is-own nil :msgtype "m.text" :body "the root"))
               (entries (cl-loop for i from 1 to 8
                                 collect (list
                                          :event-id (format "$t%d" i)
                                          :ts (+ i 1)
                                          :sender "@b:mx.org"
                                          :is-own nil
                                          :msgtype "m.text"
                                          :body (format "reply %d" i)
                                          :thread-root "$root")))
               (tbuf nil))
          (unwind-protect
              (progn
                (delete-other-windows)
                (cl-letf (((symbol-function 'elneo-room-thread-messages)
                           #'ignore)
                          ((symbol-function 'pop-to-buffer) #'ignore))
                  (setq tbuf (elneo-thread-open
                              "mxtest" "!r:mxtest.org" "$root" root)))
                (switch-to-buffer tbuf)
                (let ((elneo-room-point-on-new-message 'keep))
                  (elneo-thread--render-first-page root entries "tok1")
                  (goto-char (point-max))
                  (insert "hello")
                  (let* ((thread-window (selected-window))
                         (other-window (split-window)))
                    (unwind-protect
                        (progn
                          (set-window-buffer other-window
                                             (get-buffer-create "*mx-thread-other*"))
                          (select-window other-window)
                          (with-current-buffer tbuf
                            (goto-char (+ (elneo-room--input-beg-pos) 2))
                            (set-window-point thread-window (point))
                            (set-window-start thread-window (point-min))
                            (let ((scrolls 0)
                                  (show-end (symbol-function 'elneo-room--show-end)))
                              (cl-letf (((symbol-function 'elneo-room--show-end)
                                         (lambda (&rest args)
                                           (let ((moved (apply show-end args)))
                                             (when moved (cl-incf scrolls))
                                             moved))))
                                (elneo-thread--render-first-page
                                 root entries "tok2"))
                              (mx-check "keep: a thread draft re-render keeps its draft point"
                                        (elneo-room--place-at
                                         (window-point thread-window))
                                        '(draft . 2))
                              (mx-check "keep: a thread draft re-render does not skip the scroll"
                                        scrolls 1)
                              (mx-check "keep: a thread draft re-render leaves the top"
                                        (> (window-start thread-window)
                                           (point-min))
                                        t))))
                      (delete-window other-window)))))
            (when (buffer-live-p tbuf)
              (kill-buffer tbuf)))))
    (when (buffer-live-p buf)
      (kill-buffer buf)))

  (message "results: %d passed, %d failed" pass fail)
  (kill-emacs (if (zerop fail) 0 1)))
