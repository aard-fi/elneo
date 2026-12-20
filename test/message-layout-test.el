;;; message-layout-test.el --- message layout and point commands -*- lexical-binding: t; -*-

;; Characterisation tests for the room message renderer before message
;; layout becomes style-driven.  They go through the same entry points
;; production uses — append/hooks/key commands — so the format engine
;; and block-property refactors can change internals without touching
;; the expectations here.
;;
;; Run: emacs -Q --batch -L lisp -l test/message-layout-test.el

(require 'cl-lib)
(require 'elneo-room)
(require 'elneo-thread)

(set-time-zone-rule "UTC")

(let ((pass 0) (fail 0)
      (mx-ts 1737043200000))
  (defun mx-check (label got expected)
    (if (equal got expected)
        (progn (cl-incf pass) (message "ok: %s" label))
      (cl-incf fail)
      (message "FAIL: %s — got %S, expected %S" label got expected)))

  (defun mx-msg (id body &rest props)
    "A message plist with defaults for layout tests."
    (let ((msg (list :event-id id :ts mx-ts :sender "@ann:hs"
                     :sender-name "Ann" :is-own nil :msgtype "m.text"
                     :body body)))
      (while props
        (setq msg (plist-put msg (pop props) (pop props))))
      msg))

  (defun mx-poll (&rest options)
    "A disclosed single-choice poll; OPTIONS are (ID TEXT COUNT OWN VOTERS)."
    (list :question "Lunch?" :kind "m.disclosed" :max-selections 1
          :ended nil
          :options (mapcar (lambda (o)
                             (list :id (nth 0 o) :text (nth 1 o)
                                   :count (nth 2 o) :own (nth 3 o)
                                   :voters (nth 4 o)))
                           options)))

  (defun mx-room ()
    "A room buffer set up for direct rendering, with no network."
    (let ((buf (generate-new-buffer " *mx-layout-room*")))
      (with-current-buffer buf
        (elneo-room-mode)
        (setq-local elneo-room--profile "mxtest")
        (setq-local elneo-room--room-id "!r:mxtest.org")
        (setq-local elneo-room--seen (make-hash-table :test 'equal))
        (setq-local elneo-room--reactions (make-hash-table :test 'equal))
        (setq-local elneo-room--receipts (make-hash-table :test 'equal))
        (setq-local elneo-room--media-pending (make-hash-table :test 'equal))
        (setq-local elneo-room--backfilled t)
        (setq-local elneo-room-avatars t)
        (puthash (cons "mxtest" "!r:mxtest.org") buf elneo-room--buffers))
      buf))

  (defun mx-render (msgs &optional avatars)
    "Render MSGS in a scratch room and return the visible text."
    (let ((buf (mx-room)))
      (unwind-protect
          (with-current-buffer buf
            (setq-local elneo-room-avatars (and avatars t))
            (elneo-room--append-messages msgs)
            (buffer-substring-no-properties (point-min) (point-max)))
        (kill-buffer buf))))

  (defun mx-room-with (msgs &optional style)
    "A room buffer containing MSGS and the draft area.
Render under STYLE when non-nil."
    (let ((buf (mx-room)))
      (with-current-buffer buf
        (when style
          (setq-local elneo-room-message-style style))
        (elneo-room--append-messages msgs)
        (elneo-room--reset-input-area ""))
      buf))

  (defun mx-format-block (msg format layout &optional reactions)
    "Insert MSG with FORMAT and LAYOUT at point and stamp one block.
REACTIONS, when non-nil, replaces MSG's reactions for this render.
Returns the body anchor."
    (when reactions
      (setq msg (plist-put (copy-sequence msg) :reactions reactions)))
    (puthash (plist-get msg :event-id) msg elneo-room--seen)
    (let* ((start (point))
           (anchor (elneo-room--render-format
                    (elneo-room--compile-format format) msg
                    (list :layout layout)))
           (inhibit-read-only t))
      (elneo-room--stamp-message-block
       (plist-get msg :event-id) (plist-get msg :ts) msg start anchor)
      anchor))

  (defun mx-layout-block (msg layout &optional reactions)
    "Insert MSG at LAYOUT's body column and stamp it as one block.
REACTIONS, when non-nil, replaces MSG's reactions for this render.
Returns the body anchor."
    (mx-format-block
     msg
     (concat (make-string (elneo-room--layout-column layout) ?\s)
             "%b%s%c\n%p%r")
     layout reactions))

  (defun mx-block-covered-p (beg end id)
    "Non-nil when every character in BEG..END belongs to ID's block."
    (let ((pos beg))
      (while (and (< pos end)
                  (equal (get-text-property pos 'elneo-room-msg-block) id))
        (setq pos (1+ pos)))
      (= pos end)))

  (defun mx-check-block-contract (label msgs ids)
    "Check B1 block membership and bounds for IDS rendered from MSGS."
    (let ((buf (mx-room-with msgs)))
      (unwind-protect
          (with-current-buffer buf
            (dolist (id ids)
              (let ((old (elneo-room--block-bounds id))
                    (new (elneo-room--msg-block-bounds id)))
                (mx-check (format "block: %s %s bounds match the walker"
                                  label id)
                          new old)
                (mx-check (format "block: %s %s covers the block and its newline"
                                  label id)
                          (and new
                               (eq (char-after (1- (cdr new))) ?\n)
                               (mx-block-covered-p (car new) (cdr new) id))
                          t))))
        (kill-buffer buf))))

  (defun mx-prop-count (prop value)
    "Number of characters carrying PROP equal to VALUE."
    (let ((n 0) (pos (point-min)))
      (while (< pos (point-max))
        (when (equal (get-text-property pos prop) value)
          (setq n (1+ n)))
        (setq pos (1+ pos)))
      n))

  (defun mx-text-count (text)
    "Number of occurrences of TEXT in the buffer."
    (save-excursion
      (goto-char (point-min))
      (let ((n 0))
        (while (search-forward text nil t)
          (setq n (1+ n)))
        n)))

  (defun mx-readonly-gap ()
    "First history position without `read-only', or nil."
    (save-excursion
      (let ((pos (point-min))
            (end (elneo-room--input-beg-pos)))
        (while (and (< pos end)
                    (get-text-property pos 'read-only))
          (setq pos (1+ pos)))
        (and (< pos end) pos))))

  (defun mx-check-exact-stamp (label id &rest stale)
    "Check ID's block is one exact stamp; each (PROP . VALUE) in STALE is gone."
    (let* ((bounds (elneo-room--msg-block-bounds id))
           (beg (and bounds (car bounds)))
           (end (and bounds (cdr bounds)))
           (anchor (elneo-room--find-body-anchor id)))
      (mx-check (format "%s: %s is one exact block stamp" label id)
                (list (and bounds t)
                      (and bounds (equal bounds (elneo-room--block-bounds id)))
                      (and bounds (eq (char-after (1- end)) ?\n))
                      (and bounds (mx-block-covered-p beg end id))
                      (and bounds (= (mx-prop-count 'elneo-room-msg-block id)
                                     (- end beg)))
                      (= (mx-prop-count 'elneo-room-body-anchor id) 1)
                      (and anchor (>= anchor beg) (< anchor end)))
                (list t t t t t t t))
      (dolist (s stale)
        (mx-check (format "%s: no stale %s %S" label (car s) (cdr s))
                  (mx-prop-count (car s) (cdr s)) 0))))

  (defun mx-goto (needle &optional line-start)
    "Point at NEEDLE, or at the start of its line with LINE-START."
    (goto-char (point-min))
    (unless (search-forward needle nil t)
      (error "Test text not found: %s" needle))
    (if line-start
        (goto-char (line-beginning-position))
      (goto-char (match-beginning 0))))

  (defun mx-message-id-at (needle &optional line-start)
    "The message id resolved at NEEDLE."
    (mx-goto needle line-start)
    (elneo-room--event-id-at-point))

  (defun mx-copy-at (needle &optional line-start)
    "Copy the message at NEEDLE; return (:ok BODY) or (:error MSG)."
    (mx-goto needle line-start)
    (let (killed)
      (cl-letf (((symbol-function 'kill-new)
                 (lambda (s &optional _) (setq killed s))))
        (condition-case err
            (progn (call-interactively #'elneo-room--c)
                   (list :ok killed))
          (user-error (list :error (error-message-string err)))))))

  (defun mx-reply-at (needle &optional line-start)
    "Reply at NEEDLE; return (:ok REPLY-ID) or (:error MSG)."
    (mx-goto needle line-start)
    (setq elneo-room--reply-to nil)
    (condition-case err
        (progn (call-interactively #'elneo-room--r)
               (list :ok elneo-room--reply-to))
      (user-error (list :error (error-message-string err)))))

  (defun mx-reactor-at (needle &optional line-start)
    "React at NEEDLE; return the captured (ID KEY), or an error list."
    (mx-goto needle line-start)
    (let (sent)
      (cl-letf (((symbol-function 'read-string)
                 (lambda (&rest _) "👍"))
                ((symbol-function 'elneo-send-reaction)
                 (lambda (_profile _room id key &rest _)
                   (setq sent (list id key)))))
        (condition-case err
            (progn (call-interactively #'elneo-room--X)
                   (list :ok sent))
          (user-error (list :error (error-message-string err)))))))

  (defun mx-pin-at (needle &optional line-start)
    "Pin at NEEDLE; return the captured event id or an error list."
    (mx-goto needle line-start)
    (let (sent)
      (cl-letf (((symbol-function 'elneo-send-pin)
                 (lambda (_profile _room id &rest _)
                   (setq sent id))))
        (condition-case err
            (progn (call-interactively #'elneo-room--pin)
                   (list :ok sent))
          (user-error (list :error (error-message-string err)))))))

  (defun mx-pending-read-at (needle &optional line-start)
    "The pending read mark after moving point to NEEDLE."
    (mx-goto needle line-start)
    (setq-local elneo-room--read-pending-id nil
                elneo-room--read-sent-id nil)
    (cl-letf (((symbol-function 'run-with-idle-timer)
               (lambda (&rest _) nil)))
      (elneo-room--maybe-mark-read))
    elneo-room--read-pending-id)

  ;; ---- L1: layout context ----

  ;; The classic constructor computes today's geometry from avatars,
  ;; sender width and window width; pure helpers read the layout.
  (let ((on (elneo-room--layout-classic
             :avatars t :sender-width 10 :window-width 60))
        (off (elneo-room--layout-classic
              :avatars nil :sender-width 10 :window-width 60))
        (custom (elneo-room--make-layout 0 80)))
    (mx-check "l1 classic: explicit avatars on"
              (list (elneo-room--layout-column on)
                    (elneo-room--layout-width on)
                    (elneo-room--layout-indent on)
                    (elneo-room--layout-available on))
              (list 20 40 (make-string 20 ?\s) 60))
    (mx-check "l1 classic: explicit avatars off"
              (list (elneo-room--layout-column off)
                    (elneo-room--layout-width off)
                    (elneo-room--layout-indent off)
                    (elneo-room--layout-available off))
              (list 17 43 (make-string 17 ?\s) 60))
    (mx-check "l1 layout: column-0 full-width context"
              (list (elneo-room--layout-column custom)
                    (elneo-room--layout-width custom)
                    (elneo-room--layout-indent custom)
                    (elneo-room--layout-available custom))
              (list 0 80 "" 80))
    (mx-check "l1 layout: hard newlines indent to its column"
              (elneo-room--layout-indent-newlines "one\ntwo" custom)
              "one\ntwo")
    (mx-check "l1 layout: quote width floors at 20"
              (list (elneo-room--layout-quote-width custom)
                    (elneo-room--layout-quote-width
                     (elneo-room--make-layout 0 23)))
              (list 77 20)))

  (let ((buf (mx-room)))
    (unwind-protect
        (with-current-buffer buf
          (setq-local elneo-room-sender-width 14)
          (cl-letf (((symbol-function 'get-buffer-window)
                     (lambda (&rest _) 'win))
                    ((symbol-function 'window-body-width)
                     (lambda (_) 100)))
            (dolist (avatars '(t nil))
              (setq-local elneo-room-avatars avatars)
              (let ((layout (elneo-room--layout-classic)))
                (mx-check (format "l1 classic: default, avatars %S" avatars)
                          (list (elneo-room--layout-column layout)
                                (elneo-room--layout-width layout)
                                (elneo-room--layout-indent layout)
                                (elneo-room--layout-available layout))
                          (list (if avatars 24 21)
                                (if avatars 76 79)
                                (make-string (if avatars 24 21) ?\s)
                                100))
                (mx-check (format "l1 classic: matches old helpers, avatars %S"
                                  avatars)
                          (list (= (elneo-room--layout-column layout)
                                   (elneo-room--body-column))
                                (= (elneo-room--layout-width layout)
                                   (elneo-room--body-width))
                                (equal (elneo-room--layout-indent layout)
                                       (elneo-room--wrap-prefix))
                                (= (elneo-room--layout-quote-width layout)
                                   (elneo-room--quote-width))
                                (equal (elneo-room--layout-indent-newlines
                                        "one\ntwo" layout)
                                       (elneo-room--indent-newlines "one\ntwo")))
                          (list t t t t t))))))
      (kill-buffer buf)))

  ;; ---- L2: body and quote rendering take the layout ----

  ;; A synthetic column-0 / full-width context: no hard-newline
  ;; indent, and its own content width.  The prefix still renders as
  ;; classic until the format engine, but every body/quote geometry
  ;; must come from the passed layout, not the global column.
  (let* ((layout (elneo-room--make-layout 0 80))
         (buf (mx-room)))
    (unwind-protect
        (with-current-buffer buf
          (setq-local elneo-room-avatars nil)
          (mx-format-block (mx-msg "$ml" "one\ntwo") "%b" layout)
          (let ((lines (split-string
                        (buffer-substring-no-properties (point-min) (point-max))
                        "\n")))
            (mx-check "l2 plain body: hard newline uses the layout indent"
                      (cadr lines)
                      "two")))
      (kill-buffer buf)))

  (let* ((layout (elneo-room--make-layout 0 80))
         (buf (mx-room)))
    (unwind-protect
        (with-current-buffer buf
          (setq-local elneo-room-avatars nil)
          (let* ((msg (mx-msg "$pic" "pic.png" :msgtype "m.image"
                              :media '((source (url . "mxc://h/p"))
                                       (mimetype . "image/png"))))
                 (start (point)))
            (mx-format-block msg "header\n%b" layout)
            (mx-check "l2 block: wrap-prefix uses the layout indent"
                      (get-text-property start 'wrap-prefix)
                      "")
            (let ((lines (split-string
                          (buffer-substring-no-properties (point-min) (point-max))
                          "\n")))
              (mx-check "l2 picture: second line uses the layout indent"
                        (cadr lines)
                        "[image: pic.png]"))))
      (kill-buffer buf)))

  (let* ((layout (elneo-room--make-layout 0 80))
         (buf (mx-room)))
    (unwind-protect
        (with-current-buffer buf
          (setq-local elneo-room-avatars nil)
          (let* ((msg (mx-msg "$vid" "clip.mp4" :msgtype "m.video"
                              :media '((mimetype . "video/mp4")
                                       (thumb_source . "mxc://h/t")
                                       (filename . "clip.mp4")))))
            (mx-format-block msg "header\n%b" layout)
            (let ((lines (split-string
                          (buffer-substring-no-properties (point-min) (point-max))
                          "\n")))
              (mx-check "l2 video preview: preview and tag use the layout indent"
                        (list (nth 1 lines) (nth 2 lines))
                        '("[video: clip.mp4]" "[video: clip.mp4]")))))
      (kill-buffer buf)))

  ;; Quote padding and truncation both follow the passed context.
  (let* ((layout (elneo-room--make-layout 4 23))
         (buf (mx-room)))
    (unwind-protect
        (with-current-buffer buf
          (let ((parent (mx-msg "$parent" (make-string 40 ?x)
                                :sender "@bob:hs" :sender-name "Bob")))
            (puthash "$parent" parent elneo-room--seen)
            (elneo-room--insert-quote "$parent" layout)
            (mx-check "l2 quote: padding and width use the layout"
                      (buffer-substring-no-properties (point-min) (point-max))
                      (concat "    ↳ Bob: " (make-string 19 ?x) "…"))))
      (kill-buffer buf)))

  ;; Rich bodies wrap to the layout width and indent hard newlines to
  ;; its column.  A width of 20 forces a wrap where the global width
  ;; would not, and column 0 leaves wrapped lines flush left.
  (let* ((layout (elneo-room--make-layout 0 20))
         (buf (mx-room)))
    (unwind-protect
        (with-current-buffer buf
          (setq-local elneo-room-avatars nil)
          (elneo-room--insert-rich-body
           (mx-msg "$rich" "aaaa bbbb cccc dddd eeee"
                   :formatted-body "<p>aaaa bbbb cccc dddd eeee</p>")
           layout)
          (let* ((text (buffer-substring-no-properties
                        (point-min) (point-max)))
                 (lines (split-string text "\n")))
            (mx-check "l2 rich: content wraps to the layout width"
                      (> (length lines) 1)
                      t)
            (mx-check "l2 rich: wrapped lines use the layout indent"
                      (cl-every (lambda (line)
                                  (not (string-prefix-p " " line)))
                                lines)
                      t)))
      (kill-buffer buf)))

  ;; ---- L3: extras and async rows take the block's layout ----

  (defun mx-line-with (text)
    "Buffer line containing TEXT, without properties."
    (save-excursion
      (goto-char (point-min))
      (search-forward text)
      (buffer-substring-no-properties
       (line-beginning-position) (line-end-position))))

  (let* ((layout (elneo-room--make-layout 4 70))
         (msg (mx-msg "$p" "react me"
                      :reactions '((:key "👍" :count 1))))
         (buf (mx-room)))
    (unwind-protect
        (with-current-buffer buf
          (setq-local elneo-room-avatars nil)
          (mx-layout-block msg layout '((:key "👍" :count 1)))
          (mx-check "l3 reaction: initial row uses the block layout"
                    (mx-line-with "‹") "    ‹ 👍")
          (elneo-room--on-reactions-update
           (list :profile "mxtest" :room-id "!r:mxtest.org"
                 :event-id "$p" :reactions '((:key "❤" :count 2))))
          (mx-check "l3 reaction update: row keeps the block layout"
                    (mx-line-with "‹") "    ‹ ❤ ×2")
          (let ((row (save-excursion
                       (goto-char (point-min))
                       (search-forward "‹")
                       (line-beginning-position))))
            (mx-check "l3 reaction update: row keeps layout and wrap-prefix"
                      (list (equal (get-text-property row 'elneo-room-layout)
                                   layout)
                            (get-text-property row 'wrap-prefix))
                      (list t "    "))))
      (kill-buffer buf)))

  (let* ((base (elneo-room--make-layout 0 70))
         (old-poll (mx-poll (list "o1" "Pizza" 1 t '("@me:hs"))
                            '("o2" "Sushi" 0 nil nil)))
         (new-poll (mx-poll (list "o1" "Pasta" 3 t '("@a:hs" "@b:hs" "@me:hs"))
                            '("o2" "Sushi" 0 nil nil)))
         (msg (mx-msg "$p" "Lunch?" :msgtype "m.poll.start" :poll old-poll))
         (buf (mx-room)))
    (unwind-protect
        (with-current-buffer buf
          (setq-local elneo-room-avatars nil)
          (let ((layout (elneo-room--make-layout
                         (elneo-room--body-column) 70))
                (indent (make-string (elneo-room--body-column) ?\s)))
            ;; Classic template with a narrow available width: the
            ;; derived column is the classic one, but the width comes
            ;; from the passed layout and must survive the re-render.
            (mx-format-block msg elneo-room--format-classic base)
            (mx-check "l3 poll: option rows use the block layout"
                      (mx-line-with "Pizza")
                      (concat indent "☑ Pizza (1)"))
            (elneo-room--on-poll-update
             (list :profile "mxtest" :room-id "!r:mxtest.org"
                   :event-id "$p" :poll new-poll))
            (mx-check "l3 poll update: option rows keep the block layout"
                      (mx-line-with "Pasta")
                      (concat indent "☑ Pasta (3)"))
            (let ((bounds (elneo-room--msg-block-bounds "$p")))
              (mx-check "l3 poll update: block keeps layout and wrap-prefix"
                        (list (and bounds
                                   (equal (get-text-property
                                           (car bounds) 'elneo-room-layout)
                                          layout))
                              (and bounds
                                   (get-text-property
                                    (car bounds) 'wrap-prefix)))
                        (list t indent)))))
      (kill-buffer buf)))

  ;; Status riders and the read check stay on the layout-indented body
  ;; line of a block-form message.
  (let* ((layout (elneo-room--make-layout 4 70))
         (msg (mx-msg "$pic" "pic.png" :msgtype "m.image"
                      :media '((source (url . "mxc://h/p"))
                               (mimetype . "image/png"))
                      :edited t :read-check t))
         (buf (mx-room)))
    (unwind-protect
        (with-current-buffer buf
          (setq-local elneo-room-avatars nil)
          (mx-layout-block msg layout)
          (mx-check "l3 status/check: riders follow the layout-indented body"
                    (mx-line-with "[image") 
                    "    [image: pic.png] (edited) ✓✓"))
      (kill-buffer buf)))

  (let* ((layout (elneo-room--make-layout 4 70))
         (media '((source (url . "mxc://h/p"))
                  (mimetype . "image/png")
                  (filename . "pic.png")))
         (msg (mx-msg "$pic" "caption here" :msgtype "m.image" :media media))
         (buf (mx-room)))
    (unwind-protect
        (with-current-buffer buf
          (setq-local elneo-room-avatars nil)
          (mx-layout-block msg layout)
          (cl-letf (((symbol-function 'elneo--image-for-display)
                     (lambda (path) path))
                    ((symbol-function 'create-image)
                     (lambda (&rest _) '(fake-image)))
                    ((symbol-function 'insert-image)
                     (lambda (_img string &rest _) (insert string)))
                    ((symbol-function 'default-font-height)
                     (lambda () 24)))
            (elneo-room--on-media
             buf "$pic" '((@ok . t) (path . "/cache/png"))))
          (mx-check "l3 media callback: caption uses the block layout"
                    (mx-line-with "caption here") "    caption here")
          (let ((pos (save-excursion
                       (goto-char (point-min))
                       (search-forward "caption here")
                       (match-beginning 0))))
            (mx-check "l3 media callback: caption keeps layout and wrap-prefix"
                      (list (equal (get-text-property pos 'elneo-room-layout)
                                   layout)
                            (get-text-property pos 'wrap-prefix))
                      (list t "    "))))
      (kill-buffer buf)))

  (let* ((layout (elneo-room--make-layout 4 70))
         (buf (mx-room)))
    (unwind-protect
        (with-current-buffer buf
          (setq-local elneo-room-avatars nil)
          (let ((elneo-room-load-embedded-images t))
            (elneo-room--insert-rich-body
             (mx-msg "$rich" "text"
                     :formatted-body
                     "<p>head <img src=\"mxc://hs/e\"> tail</p>")
             layout))
          (goto-char (point-min))
          (search-forward "[image]")
          (let ((beg (match-beginning 0))
                (end (match-end 0)))
            (cl-letf (((symbol-function 'elneo--image-for-display)
                       (lambda (path) path))
                      ((symbol-function 'create-image)
                       (lambda (&rest _) '(fake-image)))
                      ((symbol-function 'insert-image)
                       (lambda (_img string &rest _) (insert string)))
                      ((symbol-function 'default-font-height)
                       (lambda () 24)))
              (elneo-room--put-rich-image beg end "/cache/emote.png")))
          (mx-check "l3 rich-image callback: image line uses the block layout"
                    (mx-line-with "[image]") "    [image]")
          (let ((pos (save-excursion
                       (goto-char (point-min))
                       (search-forward "[image]")
                       (match-beginning 0))))
            (mx-check "l3 rich-image callback: line keeps layout and wrap-prefix"
                      (list (equal (get-text-property pos 'elneo-room-layout)
                                   layout)
                            (get-text-property pos 'wrap-prefix))
                      (list t "    "))))
      (kill-buffer buf)))

  ;; ---- classic rendering ----
  ;;
  ;; These pin what the default style draws today.  They deliberately use
  ;; append-messages, not the renderer helpers, so moving the renderer to
  ;; a format engine keeps them as the classic-output guard.

  (let* ((plain "16:00 Ann            hello world\n")
         (reply (concat "16:00 Bob            the parent\n"
                        "16:00 Ann            ↳ Bob: the parent\n"
                        "                     the reply\n"))
         (pic (mx-msg "$p" "pic.png" :msgtype "m.image"
                      :media '((source (url . "mxc://h/p"))
                               (mimetype . "image/png")
                               (filename . "pic.png"))))
         (sticker (mx-msg "$p" "wave" :msgtype "m.sticker"
                          :media '((source (url . "mxc://h/s"))
                                   (mimetype . "image/png"))))
         (vid (mx-msg "$p" "clip.mp4" :msgtype "m.video"
                      :media '((source (url . "mxc://h/v"))
                               (thumb_source (url . "mxc://h/t"))
                               (mimetype . "video/mp4")
                               (filename . "clip.mp4"))))
         (rich (mx-msg "$p" "fallback" :formatted-body "<b>bold</b> and plain"))
         (poll (mx-msg "$p" "Lunch?" :msgtype "m.poll.start"
                       :poll (mx-poll (list "o1" "Pizza" 1 t '("@me:hs"))
                                      '("o2" "Sushi" 0 nil nil)))))
    (mx-check "classic: plain line without avatars"
              (mx-render (list (mx-msg "$p" "hello world"))) plain)
    (mx-check "classic: plain line with the avatar cell"
              (mx-render (list (mx-msg "$p" "hello world")) t)
              (concat "A  " plain))
    (mx-check "classic: hard newline indents to the body column"
              (mx-render (list (mx-msg "$p" "one\ntwo")))
              (concat "16:00 Ann            one\n"
                      "                     two\n"))
    (mx-check "classic: emote keeps its star prefix"
              (mx-render (list (mx-msg "$p" "waves" :msgtype "m.emote")))
              "16:00 * Ann waves\n")
    (mx-check "classic: member event has no sender column"
              (mx-render (list (mx-msg "$p" "joined the room"
                                       :msgtype "m.member")))
              "16:00 joined the room\n")
    (mx-check "classic: reply quote and indented body"
              (mx-render
               (list (mx-msg "$parent" "the parent" :sender "@bob:hs"
                             :sender-name "Bob")
                     (mx-msg "$p" "the reply" :reply-to "$parent")))
              reply)
    (mx-check "classic: reaction row under the body"
              (mx-render
               (list (mx-msg "$p" "react me"
                             :reactions '((:key "👍" :count 1)))))
              (concat "16:00 Ann            react me\n"
                      "                     ‹ 👍\n"))
    (mx-check "classic: poll option rows under the body"
              (mx-render (list poll))
              (concat "16:00 Ann            Lunch?\n"
                      "                     ☑ Pizza (1)\n"
                      "                     ☐ Sushi\n"))
    (mx-check "classic: picture placeholder on its own indented line"
              (mx-render (list pic))
              (concat "16:00 Ann            \n"
                      "                     [image: pic.png]\n"))
    (mx-check "classic: sticker placeholder uses its alt text"
              (mx-render (list sticker))
              (concat "16:00 Ann            \n"
                      "                     [sticker: wave]\n"))
    (mx-check "classic: video preview and tag rows"
              (mx-render (list vid))
              (concat "16:00 Ann            \n"
                      "                     [video: clip.mp4]\n"
                      "                     [video: clip.mp4]\n"))
    (mx-check "classic: rich body renders inline"
              (mx-render (list rich))
              "16:00 Ann            bold and plain\n")
    (mx-check "classic: status riders follow the body"
              (mx-render (list (mx-msg "$p" "edited msg"
                                       :edited t :pending t
                                       :sender-trust "verified")))
              "16:00 Ann            edited msg (edited) ⏱\n")
    (mx-check "classic: read check rides after the body"
              (mx-render (list (mx-msg "$p" "seen msg"
                                       :read-check t
                                       :read-by '("@bob:hs"))))
              "16:00 Ann            seen msg ✓✓\n"))

  ;; ---- B1: block membership and bounds ----

  (let ((buf (mx-room-with (list (mx-msg "$plain" "hello")))))
    (unwind-protect
        (with-current-buffer buf
          (mx-check "block: membership includes the leading avatar cell"
                    (list (get-text-property (point-min) 'elneo-room-msg-block)
                          (eq (car (elneo-room--msg-block-bounds "$plain"))
                              (point-min)))
                    '("$plain" t)))
      (kill-buffer buf)))

  (dolist (case
           (list
            (list "plain" (list (mx-msg "$plain" "hello")) '("$plain"))
            (list "emote"
                  (list (mx-msg "$p" "waves" :msgtype "m.emote")) '("$p"))
            (list "member"
                  (list (mx-msg "$p" "joined the room" :msgtype "m.member"))
                  '("$p"))
            (list "reply"
                  (list (mx-msg "$parent" "the parent" :sender "@bob:hs"
                                :sender-name "Bob")
                        (mx-msg "$p" "the reply" :reply-to "$parent"))
                  '("$parent" "$p"))
            (list "multiline" (list (mx-msg "$p" "one\ntwo")) '("$p"))
            (list "rich"
                  (list (mx-msg "$p" "fallback"
                                :formatted-body "<b>bold</b> and plain"))
                  '("$p"))
            (list "picture"
                  (list (mx-msg "$p" "pic.png" :msgtype "m.image"
                                :media '((source (url . "mxc://h/p"))
                                         (mimetype . "image/png")
                                         (filename . "pic.png"))))
                  '("$p"))
            (list "sticker"
                  (list (mx-msg "$p" "wave" :msgtype "m.sticker"
                                :media '((source (url . "mxc://h/s"))
                                         (mimetype . "image/png"))))
                  '("$p"))
            (list "video preview"
                  (list (mx-msg "$p" "clip.mp4" :msgtype "m.video"
                                :media '((source (url . "mxc://h/v"))
                                         (thumb_source (url . "mxc://h/t"))
                                         (mimetype . "video/mp4")
                                         (filename . "clip.mp4"))))
                  '("$p"))
            (list "poll"
                  (list (mx-msg "$p" "Lunch?" :msgtype "m.poll.start"
                                :poll (mx-poll
                                       (list "o1" "Pizza" 1 t '("@me:hs"))
                                       '("o2" "Sushi" 0 nil nil))))
                  '("$p"))
            (list "reactions"
                  (list (mx-msg "$p" "react me"
                                :reactions '((:key "👍" :count 1))))
                  '("$p"))
            (list "status and check"
                  (list (mx-msg "$p" "seen msg" :edited t :pending t
                                :read-check t :read-by '("@bob:hs")))
                  '("$p"))))
    (mx-check-block-contract (nth 0 case) (nth 1 case) (nth 2 case)))

  ;; ---- point commands on a multi-row block ----

  (let ((msgs
         (list
          (mx-msg "$parent" "the parent" :sender "@bob:hs"
                  :sender-name "Bob")
          (mx-msg "$p" "the reply" :reply-to "$parent" :is-own t
                  :reactions '((:key "👍" :count 1)) :edited t
                  :read-check t :read-by '("@bob:hs")
                  :poll (mx-poll (list "o1" "Pizza" 1 t '("@me:hs"))
                                 '("o2" "Sushi" 0 nil nil)))
          (mx-msg "$after" "afterward"))))
    (let ((buf (mx-room-with msgs)))
      (unwind-protect
          (with-current-buffer buf
            ;; Header, quote, body, poll, reaction and riders all
            ;; belong to the reply.
            (dolist (case (list (list "header" "Ann" t)
                                (list "quote" "↳" nil)
                                (list "body" "the reply" t)
                                (list "poll" "Pizza" t)
                                (list "reaction" "👍" t)
                                (list "status" "(edited)" nil)
                                (list "check" "✓✓" nil)))
              (let* ((label (nth 0 case))
                     (needle (nth 1 case))
                     (line-start (nth 2 case))
                     (copy (mx-copy-at needle line-start))
                     (reply (mx-reply-at needle line-start)))
                (mx-check (format "point: copy resolves from %s" label)
                          copy (list :ok "the reply"))
                (mx-check (format "point: reply resolves from %s" label)
                          reply (list :ok "$p")))))
        (kill-buffer buf)))

    ;; Every message command goes through the same point resolution.
    (let ((buf (mx-room-with msgs)))
      (unwind-protect
          (with-current-buffer buf
            (mx-check "key: react resolves from the header"
                      (mx-reactor-at "Ann" t)
                      (list :ok '("$p" "👍")))
            (mx-check "key: react resolves from the body"
                      (mx-reactor-at "the reply" t)
                      (list :ok '("$p" "👍")))
            (mx-check "key: react resolves from the quote"
                      (mx-reactor-at "↳" nil)
                      (list :ok '("$p" "👍")))
            (mx-check "key: react resolves from the reaction row"
                      (mx-reactor-at "👍" t)
                      (list :ok '("$p" "👍")))
            (mx-check "key: pin resolves from the header"
                      (mx-pin-at "Ann" t)
                      (list :ok "$p"))
            (mx-check "key: pin resolves from the reaction row"
                      (mx-pin-at "👍" t)
                      (list :ok "$p")))
          (kill-buffer buf)))

    ;; Edit and delete need an own text message; keep each command's
    ;; draft state in its own buffer.
    (let ((buf (mx-room-with msgs)))
      (unwind-protect
          (with-current-buffer buf
            (mx-goto "Ann" t)
            (call-interactively #'elneo-room--e)
            (mx-check "key: edit resolves from the header"
                      elneo-room--edit-to "$p"))
        (kill-buffer buf)))

    (let ((buf (mx-room-with msgs)))
      (unwind-protect
          (with-current-buffer buf
            (mx-goto "↳" nil)
            (call-interactively #'elneo-room--e)
            (mx-check "key: edit resolves from the quote"
                      elneo-room--edit-to "$p"))
        (kill-buffer buf)))

    (let ((buf (mx-room-with msgs)))
      (unwind-protect
          (with-current-buffer buf
            (let (redacted)
              (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) t))
                        ((symbol-function 'elneo-redact-message)
                         (lambda (_profile _room id &rest _)
                           (setq redacted id))))
                (mx-goto "the reply" t)
                (call-interactively #'elneo-room--d))
              (mx-check "key: delete resolves from the body"
                        redacted "$p")))
        (kill-buffer buf)))

    (let ((buf (mx-room-with msgs)))
      (unwind-protect
          (with-current-buffer buf
            (let (redacted)
              (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) t))
                        ((symbol-function 'elneo-redact-message)
                         (lambda (_profile _room id &rest _)
                           (setq redacted id))))
                (mx-goto "👍" t)
                (call-interactively #'elneo-room--d))
              (mx-check "key: delete resolves from the reaction row"
                        redacted "$p")))
        (kill-buffer buf)))

    (let ((buf (mx-room-with msgs)))
      (unwind-protect
          (with-current-buffer buf
            (let (root)
              (cl-letf (((symbol-function 'elneo-thread-open)
                         (lambda (_profile _room root-id &rest _)
                           (setq root root-id))))
                (mx-goto "the reply" t)
                (call-interactively #'elneo-room--t))
              (mx-check "key: thread resolves from the body"
                        root "$p")))
        (kill-buffer buf)))

    (let ((buf (mx-room-with msgs)))
      (unwind-protect
          (with-current-buffer buf
            (let (root)
              (cl-letf (((symbol-function 'elneo-thread-open)
                         (lambda (_profile _room root-id &rest _)
                           (setq root root-id))))
                (mx-goto "↳" nil)
                (call-interactively #'elneo-room--t))
              (mx-check "key: thread resolves from the quote"
                        root "$p")))
        (kill-buffer buf)))

    ;; RET on the quote still jumps to the quoted parent, not the reply.
    (let ((buf (mx-room-with msgs)))
      (unwind-protect
          (with-current-buffer buf
            (let (target)
              (cl-letf (((symbol-function 'elneo-room--jump-to-reply)
                         (lambda (id) (setq target id))))
                (mx-goto "↳" nil)
                (call-interactively #'elneo-room--ret))
              (mx-check "key: RET on a quote jumps to its parent"
                        target "$parent")))
        (kill-buffer buf))))

  ;; ---- B2: block-wide resolution and synthetic ids ----

  (let ((msgs
         (list
          (mx-msg "$parent" "the parent" :sender "@bob:hs"
                  :sender-name "Bob")
          (mx-msg "$p" "the reply" :reply-to "$parent" :is-own t
                  :reactions '((:key "👍" :count 1)) :edited t
                  :read-check t :read-by '("@bob:hs")
                  :poll (mx-poll (list "o1" "Pizza" 1 t '("@me:hs"))
                                 '("o2" "Sushi" 0 nil nil)))
          (mx-msg "$after" "afterward"))))
    (let ((buf (mx-room-with msgs)))
      (unwind-protect
          (with-current-buffer buf
            (dolist (case (list (list "header" "Ann" t)
                                (list "quote" "↳" nil)
                                (list "body" "the reply" t)
                                (list "poll" "Pizza" t)
                                (list "reaction" "👍" t)
                                (list "status" "(edited)" nil)
                                (list "check" "✓✓" nil)))
              (mx-check (format "resolve: %s row is the message" (car case))
                        (mx-message-id-at (nth 1 case) (nth 2 case))
                        "$p"))
            (let ((bounds (elneo-room--msg-block-bounds "$p")))
              (goto-char (1- (cdr bounds)))
              (mx-check "resolve: the trailing newline is the message"
                        (elneo-room--event-id-at-point)
                        "$p")))
        (kill-buffer buf))))

  ;; An unregistered block (a placeholder without a seen entry) does not
  ;; resolve.
  (let ((buf (mx-room-with (list (mx-msg "$p" "hello")))))
    (unwind-protect
        (with-current-buffer buf
          (remhash "$p" elneo-room--seen)
          (mx-check "resolve: an unregistered block does not resolve"
                    (mx-message-id-at "hello" t)
                    nil))
      (kill-buffer buf)))

  ;; The quote's synthetic image id must not shadow the reply; RET still
  ;; jumps to the parent rather than resolving the message.
  (let* ((parent (mx-msg "$parent" "pic.png" :msgtype "m.image"
                         :media '((source (url . "mxc://h/p"))
                                  (mimetype . "image/png")
                                  (filename . "pic.png"))))
         (reply (mx-msg "$p" "look" :reply-to "$parent"))
         (buf (let ((elneo-room-reply-quote 'full))
                (mx-room-with (list parent reply)))))
    (unwind-protect
        (with-current-buffer buf
          (mx-goto "[image]" nil)
          (mx-check "resolve: the quote image carries its synthetic id"
                    (get-text-property (point) 'elneo-room-event-id)
                    "$parent#quote")
          (mx-check "resolve: the quote image row resolves the reply"
                    (elneo-room--event-id-at-point)
                    "$p")
          (mx-check "resolve: copy on the quote image gets the reply"
                    (mx-copy-at "[image]" nil)
                    (list :ok "look"))
          (let (target)
            (cl-letf (((symbol-function 'elneo-room--jump-to-reply)
                       (lambda (id) (setq target id))))
              (mx-goto "[image]" nil)
              (call-interactively #'elneo-room--ret))
            (mx-check "resolve: RET on the quote image jumps to the parent"
                      target "$parent")))
      (kill-buffer buf)))

  ;; A rich-body image placeholder carries `$id#imgN' but belongs to its
  ;; message.
  (when (fboundp 'libxml-parse-html-region)
    (let ((buf (let ((elneo-room-load-embedded-images t))
                 (mx-room-with
                  (list (mx-msg "$p" "look"
                                :formatted-body
                                "<p>look <img src=\"mxc://h/i.png\"></p><p>after</p>"))))))
      (unwind-protect
          (with-current-buffer buf
            (mx-goto "[image]" nil)
            (mx-check "resolve: the rich image carries its synthetic id"
                      (get-text-property (point) 'elneo-room-event-id)
                      "$p#img1")
            (mx-check "resolve: the rich image row resolves the message"
                      (elneo-room--event-id-at-point)
                      "$p")
            (mx-check "resolve: copy on the rich image gets the message"
                      (mx-copy-at "[image]" nil)
                      (list :ok "look")))
        (kill-buffer buf))))

  ;; RET on media keeps the media path ahead of message resolution.
  (let ((buf (mx-room-with
              (list (mx-msg "$p" "pic.png" :msgtype "m.image"
                            :media '((source (url . "mxc://h/p"))
                                     (mimetype . "image/png")
                                     (filename . "pic.png")))))))
    (unwind-protect
        (with-current-buffer buf
          (let (opened)
            (cl-letf (((symbol-function 'elneo-room-open-media-at-point)
                       (lambda () (interactive) (setq opened t))))
              (mx-goto "[image: pic.png]" nil)
              (call-interactively #'elneo-room--ret))
            (mx-check "resolve: RET on media opens the media"
                      opened t)))
      (kill-buffer buf)))

  ;; ---- element-specific commands ----

  (let ((buf (mx-room-with
              (list (mx-msg "$p" "pic.png" :msgtype "m.image"
                            :media '((source (url . "mxc://h/p"))
                                     (mimetype . "image/png")
                                     (filename . "pic.png")))))))
    (unwind-protect
        (with-current-buffer buf
          (let (download)
            (cl-letf (((symbol-function 'elneo-download-media)
                       (lambda (profile source kind _cb name)
                         (setq download (list profile source kind name)))))
              (mx-goto "[image: pic.png]" nil)
              (call-interactively #'elneo-room-open-media-at-point))
            (mx-check "media: open resolves the media property on its row"
                      download '("mxtest" ((url . "mxc://h/p")) "file"
                                 "pic.png"))))
      (kill-buffer buf)))

  (let* ((poll (mx-poll (list "o1" "Pizza" 1 t '("@me:hs"))
                        '("o2" "Sushi" 0 nil nil)))
         (buf (mx-room-with
               (list (mx-msg "$p" "Lunch?" :msgtype "m.poll.start"
                             :poll poll)))))
    (unwind-protect
        (with-current-buffer buf
          (let (vote)
            (cl-letf (((symbol-function 'completing-read)
                       (lambda (&rest _) "Pizza (1)"))
                      ((symbol-function 'elneo-poll-vote)
                       (lambda (_profile _room id selections &rest _)
                         (setq vote (list id selections)))))
              (mx-goto "Pizza" t)
              (call-interactively #'elneo-room--p))
            (mx-check "poll: vote resolves the poll event from an option row"
                      vote '("$p" ("o1")))))
      (kill-buffer buf)))

  ;; ---- read marker positions ----

  (let ((msgs (list (mx-msg "$parent" "the parent" :sender "@bob:hs"
                            :sender-name "Bob")
                    (mx-msg "$p" "the reply" :reply-to "$parent"
                            :edited t
                            :reactions '((:key "👍" :count 1))))))
    (let ((buf (mx-room-with msgs)))
      (unwind-protect
          (with-current-buffer buf
            (setq-local elneo-room-read-style 'cursor)
            (mx-check "read: cursor on a message header before the body is not read yet"
                      (mx-pending-read-at "Ann" t) "$parent")
            (mx-check "read: cursor inside the body is not read yet"
                      (mx-pending-read-at "the reply" t) "$parent")
            (mx-check "read: cursor on a status rider past the body marks the reply"
                      (mx-pending-read-at "(edited)") "$p")
            (mx-check "read: cursor past the body anchor marks the reply"
                      (mx-pending-read-at "👍" t) "$p"))
        (kill-buffer buf))))

  ;; ---- read marker on a synthetic stacked block ----
  ;;
  ;; The format engine is not here yet, so build the block by hand:
  ;; header above the body, status and reaction rows below it.
  (let ((buf (mx-room)))
    (unwind-protect
        (with-current-buffer buf
          (setq-local elneo-room-read-style 'cursor)
          (let ((beg (point)))
            (insert "16:00 Ann        first body\n")
            (put-text-property beg (point) 'elneo-room-msg-block "$first")
            (put-text-property (1- (point)) (point)
                               'elneo-room-body-anchor "$first"))
          (let ((beg (point)))
            (insert "16:01 Bob\n")
            (insert "  stacked body")
            (let ((anchor (point)))
              (insert "\n")
              (put-text-property anchor (1+ anchor)
                                 'elneo-room-body-anchor "$stacked"))
            (insert " (edited)\n")
            (insert "    ‹ 👍 ×1\n")
            (put-text-property beg (point)
                               'elneo-room-msg-block "$stacked"))
          (setq-local elneo-room--last-event-id "$stacked")
          (mx-check "read: stacked header before the body is not read yet"
                    (mx-pending-read-at "16:01 Bob" t) "$first")
          (mx-check "read: stacked body is not read yet"
                    (mx-pending-read-at "stacked body") "$first")
          (mx-check "read: stacked status row past the body marks the message"
                    (mx-pending-read-at " (edited)" t) "$stacked")
          (mx-check "read: stacked reaction row past the body marks the message"
                    (mx-pending-read-at "👍" t) "$stacked"))
      (kill-buffer buf)))

  ;; ---- live updates through the public hooks ----

  (let ((buf (mx-room-with
              (list (mx-msg "$before" "before")
                    (mx-msg "$p" "react me"
                            :reactions '((:key "👍" :count 1)))
                    (mx-msg "$after" "after")))))
    (unwind-protect
        (with-current-buffer buf
          (elneo-room--on-reactions-update
           (list :profile "mxtest" :room-id "!r:mxtest.org"
                 :event-id "$p"
                 :reactions '((:key "❤" :count 2))))
          (mx-check "update: reaction line refreshes in place"
                    (progn
                      (goto-char (point-min))
                      (list (and (search-forward "‹ ❤ ×2" nil t) t)
                            (and (search-forward "👍" nil t))))
                    (list t nil))
          (mx-check "update: neighbors survive a reaction update"
                    (progn
                      (goto-char (point-min))
                      (list (and (search-forward "before" nil t) t)
                            (and (search-forward "after" nil t) t)))
                    (list t t))
          (elneo-room--on-reactions-update
           (list :profile "mxtest" :room-id "!r:mxtest.org"
                 :event-id "$p" :reactions nil))
          (mx-check "update: empty reaction list removes the line"
                    (progn
                      (goto-char (point-min))
                      (and (not (search-forward "‹" nil t)) t))
                    t))
      (kill-buffer buf)))

  (let* ((poll (mx-poll (list "o1" "Pizza" 1 t '("@me:hs"))
                        '("o2" "Sushi" 0 nil nil)))
         (new-poll (mx-poll (list "o1" "Pasta" 3 t '("@a:hs" "@b:hs" "@me:hs"))
                            '("o2" "Sushi" 0 nil nil)))
         (buf (mx-room-with
               (list (mx-msg "$before" "before")
                     (mx-msg "$p" "Lunch?" :msgtype "m.poll.start"
                             :poll poll)
                     (mx-msg "$after" "after")))))
    (unwind-protect
        (with-current-buffer buf
          (elneo-room--on-poll-update
           (list :profile "mxtest" :room-id "!r:mxtest.org"
                 :event-id "$p" :poll new-poll))
          (mx-check "update: poll rows refresh in place"
                    (progn
                      (goto-char (point-min))
                      (list (and (search-forward "Pasta (3)" nil t) t)
                            (and (search-forward "Pizza" nil t))))
                    (list t nil))
          (mx-check "update: neighbors survive a poll update"
                    (progn
                      (goto-char (point-min))
                      (list (and (search-forward "before" nil t) t)
                            (and (search-forward "after" nil t) t)))
                    (list t t)))
      (kill-buffer buf)))

  ;; ---- B4b: extras and async rows by property ----

  ;; Reactions on a poll message sit below the poll rows; add, change
  ;; and remove find that row by property inside the block.
  (let* ((poll (mx-poll (list "o1" "Pizza" 1 t '("@me:hs"))
                        '("o2" "Sushi" 0 nil nil)))
         (buf (mx-room-with
               (list (mx-msg "$before" "before")
                     (mx-msg "$p" "Lunch?" :msgtype "m.poll.start"
                             :poll poll)
                     (mx-msg "$after" "after"))))
         (upd (lambda (entries)
                (elneo-room--on-reactions-update
                 (list :profile "mxtest" :room-id "!r:mxtest.org"
                       :event-id "$p" :reactions entries)))))
    (unwind-protect
        (with-current-buffer buf
          (funcall upd '((:key "👍" :count 1)))
          (let ((bounds (elneo-room--msg-block-bounds "$p")))
            (mx-check "b4b react add: reaction row is inside the block"
                      (and bounds
                           (save-excursion
                             (goto-char (point-min))
                             (and (search-forward "‹ 👍" nil t)
                                  (<= (car bounds) (match-beginning 0))
                                  (< (match-end 0) (cdr bounds))
                                  t)))
                      t)
            (mx-check "b4b react add: reaction stays below the poll options"
                      (save-excursion
                        (goto-char (point-min))
                        (and (< (progn (search-forward "Pizza") (point))
                                (progn (search-forward "‹ 👍")
                                       (match-beginning 0)))
                             t))
                      t))
          (mx-check-exact-stamp "b4b react add" "$p")
          (mx-check "b4b react add: history stays read-only"
                    (mx-readonly-gap) nil)
          (mx-check-exact-stamp "b4b react add before" "$before")
          (mx-check-exact-stamp "b4b react add after" "$after")
          (funcall upd '((:key "❤" :count 2)))
          (mx-check "b4b react change: old row replaced, one row left"
                    (list (mx-text-count "👍")
                          (mx-text-count "❤ ×2")
                          (mx-text-count "‹"))
                    (list 0 1 1))
          (mx-check-exact-stamp "b4b react change" "$p")
          (funcall upd nil)
          (mx-check "b4b react remove: row and property gone"
                    (list (mx-text-count "‹")
                          (mx-prop-count 'elneo-room-reaction-line t)
                          (mx-text-count "Pizza"))
                    (list 0 0 1))
          (mx-check-exact-stamp "b4b react remove" "$p")
          (mx-check-exact-stamp "b4b react remove before" "$before")
          (mx-check-exact-stamp "b4b react remove after" "$after"))
      (kill-buffer buf)))

  ;; Media callback after a re-render with the fetch in flight: the
  ;; old fetch fills the fresh placeholder and its caption stays in
  ;; the fresh block.
  (let* ((media '((source (url . "mxc://h/p"))
                  (mimetype . "image/png")
                  (filename . "pic.png")))
         (buf (mx-room-with
               (list (mx-msg "$before" "before")
                     (mx-msg "$pic" "old caption" :msgtype "m.image"
                             :media media)
                     (mx-msg "$after" "after"))))
         (fetch-cb nil))
    (unwind-protect
        (with-current-buffer buf
          (cl-letf (((symbol-function 'elneo--image-for-display)
                     (lambda (path) path))
                    ((symbol-function 'create-image)
                     (lambda (&rest _) '(fake-image)))
                    ((symbol-function 'insert-image)
                     (lambda (_img string &rest _) (insert string)))
                    ((symbol-function 'default-font-height) (lambda () 24))
                    ((symbol-function 'default-font-width) (lambda () 10))
                    ((symbol-function 'elneo-download-media)
                     (lambda (_profile _source _format callback &rest _)
                       (setq fetch-cb callback))))
            (elneo-room--fetch-media-range (point-min) (point-max))
            (mx-check "b4b media in-flight: fetch started"
                      (list (and fetch-cb t)
                            (gethash "$pic" elneo-room--media-pending))
                      (list t t))
            (elneo-room--on-edited
             (list :profile "mxtest" :room-id "!r:mxtest.org"
                   :event-id "$pic" :body "new caption"
                   :msgtype "m.image" :media media))
            (mx-check "b4b media in-flight: re-render has the new caption"
                      (list (mx-text-count "old caption")
                            (mx-text-count "new caption"))
                      (list 0 1))
            (funcall fetch-cb "mxtest" '((@ok . t) (path . "/cache/pic.png")))
            (mx-check "b4b media in-flight: callback fills the new block"
                      (list (mx-text-count "[image]")
                            (mx-text-count "new caption")
                            (mx-prop-count 'elneo-room-media-thumb t))
                      (list 1 1 0))
            (mx-check-exact-stamp "b4b media in-flight" "$pic")
            (mx-check "b4b media in-flight: history stays read-only"
                      (mx-readonly-gap) nil)
            (mx-check "b4b media in-flight: caption is inside the block"
                      (let ((bounds (elneo-room--msg-block-bounds "$pic")))
                        (and bounds
                             (save-excursion
                               (goto-char (point-min))
                               (search-forward "new caption")
                               (<= (car bounds) (match-beginning 0))
                               (< (match-end 0) (cdr bounds)))))
                      t)
            (mx-check-exact-stamp "b4b media in-flight before" "$before")
            (mx-check-exact-stamp "b4b media in-flight after" "$after")))
      (kill-buffer buf)))

  ;; A stale media callback whose placeholder is gone is a no-op.
  (let* ((media '((source (url . "mxc://h/p"))
                  (mimetype . "image/png")
                  (filename . "pic.png")))
         (buf (mx-room-with
               (list (mx-msg "$before" "before")
                     (mx-msg "$pic" "old caption" :msgtype "m.image"
                             :media media)
                     (mx-msg "$after" "after"))))
         (fetch-cb nil))
    (unwind-protect
        (with-current-buffer buf
          (cl-letf (((symbol-function 'elneo-download-media)
                     (lambda (_profile _source _format callback &rest _)
                       (setq fetch-cb callback))))
            (elneo-room--fetch-media-range (point-min) (point-max))
            (elneo-room--on-edited
             (list :profile "mxtest" :room-id "!r:mxtest.org"
                   :event-id "$pic" :body "now text"
                   :msgtype "m.text" :media nil))
            (let ((text (buffer-substring-no-properties
                         (point-min) (point-max))))
              (funcall fetch-cb "mxtest"
                       '((@ok . t) (path . "/cache/pic.png")))
              (mx-check "b4b stale media: callback leaves the block alone"
                        (buffer-substring-no-properties
                         (point-min) (point-max))
                        text)
              (mx-check "b4b stale media: no media props returned"
                        (list (mx-prop-count 'elneo-room-media t)
                              (mx-prop-count 'elneo-room-media-thumb t))
                        (list 0 0))
              (mx-check-exact-stamp "b4b stale media" "$pic"))))
      (kill-buffer buf)))

  ;; Read-only history invariant across incremental updates: append,
  ;; day separators, edits and reaction rows insert text into history;
  ;; an unmarked insertion leaves it writable until the next full
  ;; render rewrites the property.
  (let ((buf (mx-room-with
              (list (mx-msg "$a" "first")
                    (mx-msg "$b" "second" :ts (+ mx-ts 1000))))))
    (unwind-protect
        (with-current-buffer buf
          (mx-check "read-only: full render covers history"
                    (mx-readonly-gap) nil)
          (goto-char elneo-room--append-point)
          (elneo-room--append-messages
           (list (mx-msg "$c" "third"
                         :ts (+ mx-ts (* 24 3600 1000)))))
          (mx-check "read-only: live append draws a day separator"
                    (mx-text-count
                     (elneo-room--day (+ mx-ts (* 24 3600 1000))))
                    1)
          (mx-check "read-only: live append and day separator"
                    (mx-readonly-gap) nil)
          (elneo-room--replace-message
           "$b" (mx-msg "$b" "edited second" :ts (+ mx-ts 1000)))
          (mx-check "read-only: edited block"
                    (list (mx-text-count "edited second")
                          (mx-readonly-gap))
                    (list 1 nil))
          (elneo-room--on-reactions-update
           (list :profile "mxtest" :room-id "!r:mxtest.org"
                 :event-id "$b" :reactions '((:key "👍" :count 1))))
          (mx-check "read-only: reaction row"
                    (list (mx-text-count "‹ 👍")
                          (mx-readonly-gap))
                    (list 1 nil)))
      (kill-buffer buf)))

  ;; ---- B4a: exact block replacement and re-keying ----

  ;; Edit: a media reply becomes plain text; old media props and text go.
  (let* ((parent (mx-msg "$parent" "the parent" :sender "@bob:hs"
                         :sender-name "Bob"))
         (pic (mx-msg "$p" "pic.png" :msgtype "m.image"
                      :reply-to "$parent"
                      :media '((source (url . "mxc://h/p"))
                               (mimetype . "image/png")
                               (filename . "pic.png"))))
         (buf (mx-room-with
               (list parent pic (mx-msg "$after" "after")))))
    (unwind-protect
        (with-current-buffer buf
          (let ((old-anchor (elneo-room--find-body-anchor "$p"))
                (old-start (car (elneo-room--msg-block-bounds "$p"))))
            (elneo-room--on-edited
             (list :profile "mxtest" :room-id "!r:mxtest.org"
                   :event-id "$p" :body "now text"
                   :msgtype "m.text" :media nil))
            (mx-check "b4a edit: old body and media text gone"
                      (list (mx-text-count "[image: pic.png]")
                            (and (string-search "now text" (buffer-string)) t))
                      (list 0 t))
            (mx-check "b4a edit: replacement starts where the block was"
                      (car (elneo-room--msg-block-bounds "$p"))
                      old-start)
            (mx-check "b4a edit: old body anchor is not reused"
                      (equal (get-text-property old-anchor
                                                'elneo-room-body-anchor)
                             "$p")
                      nil)
            (mx-check-exact-stamp
             "b4a edit" "$p"
             '(elneo-room-media t)
             '(elneo-room-media-data t)
             '(elneo-room-media-thumb t))
            (mx-check-exact-stamp "b4a edit neighbor" "$after")))
      (kill-buffer buf)))

  ;; Redaction: a poll block is replaced by the marker; poll rows go.
  (let* ((poll (mx-poll (list "o1" "Pizza" 1 t '("@me:hs"))
                        '("o2" "Sushi" 0 nil nil)))
         (buf (mx-room-with
               (list (mx-msg "$before" "before")
                     (mx-msg "$p" "Lunch?" :msgtype "m.poll.start"
                             :poll poll)
                     (mx-msg "$after" "after")))))
    (unwind-protect
        (with-current-buffer buf
          (let ((elneo-room-redaction-history nil))
            (elneo-room--on-redaction
             (list :profile "mxtest" :room-id "!r:mxtest.org"
                   :event-id "$p")))
          (mx-check "b4a redaction: marker replaces the message"
                    (list (mx-text-count "[redacted]")
                          (mx-text-count "Pizza")
                          (and (string-search "before" (buffer-string)) t)
                          (and (string-search "after" (buffer-string)) t))
                    (list 1 0 t t))
          (mx-check-exact-stamp
           "b4a redaction" "$p"
           '(elneo-room-poll-line t))
          (mx-check-exact-stamp "b4a redaction neighbor" "$before")
          (mx-check-exact-stamp "b4a redaction neighbor" "$after"))
      (kill-buffer buf)))

  ;; Read-mark re-render moves the ✓✓ from one own message to the next.
  (let ((buf (mx-room-with
              (list (mx-msg "$own1" "first own" :is-own t)
                    (mx-msg "$own2" "second own" :is-own t
                            :ts (+ mx-ts 60000))))))
    (unwind-protect
        (with-current-buffer buf
          (setq-local elneo-room-read-marks 'check)
          (setq-local elneo-room--read-check-id nil)
          (puthash "@bob:hs" (list :target-ts mx-ts)
                   elneo-room--receipts)
          (elneo-room--apply-read-marks)
          (mx-check "b4a read mark: first own message gets the check"
                    (list (mx-text-count "✓✓")
                          (and (plist-get (gethash "$own1" elneo-room--seen)
                                         :read-check)
                               t))
                    (list 1 t))
          (mx-check-exact-stamp "b4a read mark" "$own1")
          (mx-check-exact-stamp "b4a read mark" "$own2")
          (puthash "@bob:hs" (list :target-ts (+ mx-ts 60000))
                   elneo-room--receipts)
          (elneo-room--apply-read-marks)
          (mx-check "b4a read mark: check advances to the second message"
                    (list (mx-text-count "✓✓")
                          (plist-get (gethash "$own1" elneo-room--seen)
                                     :read-check)
                          (and (plist-get (gethash "$own2" elneo-room--seen)
                                          :read-check)
                               t))
                    (list 1 nil t))
          (mx-check-exact-stamp "b4a read mark advance" "$own1")
          (mx-check-exact-stamp "b4a read mark advance" "$own2"))
      (kill-buffer buf)))

  ;; Send lifecycle: provisional stamp, ack re-key, failure, retry re-key.
  (let ((buf (mx-room-with (list (mx-msg "$before" "before")))))
    (unwind-protect
        (with-current-buffer buf
          (let ((elneo-accounts '(("mxtest" :user-id "@me:hs")))
                (req 1))
            (cl-letf (((symbol-function 'elneo-send-message)
                       (lambda (&rest _) (cl-incf req))))
              (elneo-room--insert-provisional "$~pending-1" "hello" nil nil)
              (mx-check "b4a provisional: block rendered with ⏱"
                        (and (string-search "hello ⏱" (buffer-string)) t)
                        t)
              (mx-check-exact-stamp "b4a provisional" "$~pending-1")
              (mx-check-exact-stamp "b4a provisional neighbor" "$before")
              (elneo-room--on-send-ack
               '((@req . 1) (@ok . t) (event_id . "$real:1"))
               "$~pending-1" nil "hello")
              (mx-check "b4a ack: block now keyed by the real id"
                        (list (mx-text-count "hello ⏱")
                              (and (gethash "$real:1" elneo-room--seen) t)
                              (gethash "$~pending-1" elneo-room--seen)
                              elneo-room--last-event-id)
                        (list 0 t nil "$real:1"))
              (mx-check-exact-stamp
               "b4a ack" "$real:1"
               '(elneo-room-msg-block "$~pending-1")
               '(elneo-room-event-id "$~pending-1")
               '(elneo-room-body-anchor "$~pending-1"))
              (mx-check-exact-stamp "b4a ack neighbor" "$before")
              ;; Failure flips the same id in place.
              (elneo-room--on-send-ack
               '((@req . 1) (@ok . nil) (@error . "broken"))
               "$real:1" nil "hello")
              (mx-check "b4a failure: block shows the retry rider"
                        (and (string-search "hello ✗ (R retry · K remove)"
                                            (buffer-string))
                             t)
                        t)
              (mx-check-exact-stamp "b4a failure" "$real:1")
              ;; Retry re-keys to a fresh provisional id.
              (goto-char (point-min))
              (search-forward "hello")
              (elneo-room--R)
              (mx-check "b4a retry: old id gone, new pending id present"
                        (list (gethash "$real:1" elneo-room--seen)
                              (and (gethash "$~pending-2" elneo-room--seen) t)
                              (and (string-search "hello ⏱" (buffer-string)) t))
                        (list nil t t))
              (mx-check-exact-stamp
               "b4a retry" "$~pending-2"
               '(elneo-room-msg-block "$real:1")
               '(elneo-room-event-id "$real:1")
               '(elneo-room-body-anchor "$real:1"))
              (mx-check-exact-stamp "b4a retry neighbor" "$before"))))
      (kill-buffer buf)))

  ;; Delete/remove drops exactly one block and leaves its neighbors stamped.
  (let ((buf (mx-room-with
              (list (mx-msg "$before" "before")
                    (mx-msg "$p" "removed body")
                    (mx-msg "$after" "after")))))
    (unwind-protect
        (with-current-buffer buf
          (elneo-room--remove-message "$p")
          (mx-check "b4a remove: block text and seen entry gone"
                    (list (mx-text-count "removed body")
                          (gethash "$p" elneo-room--seen)
                          (and (string-search "before" (buffer-string)) t)
                          (and (string-search "after" (buffer-string)) t))
                    (list 0 nil t t))
          (mx-check "b4a remove: bounds and anchor lookups are nil"
                    (list (elneo-room--msg-block-bounds "$p")
                          (elneo-room--find-body-anchor "$p"))
                    (list nil nil))
          (mx-check "b4a remove: no stale block properties"
                    (list (mx-prop-count 'elneo-room-msg-block "$p")
                          (mx-prop-count 'elneo-room-event-id "$p")
                          (mx-prop-count 'elneo-room-body-anchor "$p"))
                    (list 0 0 0))
          (mx-check-exact-stamp "b4a remove neighbor" "$before")
          (mx-check-exact-stamp "b4a remove neighbor" "$after"))
      (kill-buffer buf)))

  ;; ---- F1: format compiler and token primitives ----

  (defun mx-format-shape (nodes)
    "Compact shape of compiled format NODES."
    (mapcar (lambda (node)
              (if (eq (plist-get node :type) 'literal)
                  (plist-get node :text)
                (list (plist-get node :name) (plist-get node :raw))))
            nodes))

  (defun mx-format-error (format)
    "Error message from compiling FORMAT, or nil when it compiles."
    (condition-case err
        (progn (elneo-room--compile-format format) nil)
      (elneo-room--format-error (cadr err))))

  (mx-check "f1 format: literal newlines pass through to the body token"
            (mx-format-shape
             (elneo-room--compile-format "hello\nworld %b"))
            '("hello\nworld " (?b nil)))
  (mx-check "f1 format: every token parses in order"
            (mx-format-shape
             (elneo-room--compile-format "%a%t %h%n\n%q%b%s%c%p%r"))
            '((?a nil) (?t nil) " " (?h nil) (?n nil) "\n"
              (?q nil) (?b nil) (?s nil) (?c nil) (?p nil) (?r nil)))
  (mx-check "f1 format: %% collapses to a literal percent"
            (mx-format-shape
             (elneo-room--compile-format "100%% %b %%"))
            '("100% " (?b nil) " %"))
  (mx-check "f1 format: raw modifier marks the sender token"
            (mx-format-shape
             (elneo-room--compile-format "%-n:%b"))
            '((?n t) ":" (?b nil)))
  (mx-check "f1 format: unmodified sender token stays padded"
            (mx-format-shape
             (elneo-room--compile-format "%n:%b"))
            '((?n nil) ":" (?b nil)))
  (mx-check "f1 format: compact sender token parses"
            (mx-format-shape
             (elneo-room--compile-format "%N:%b"))
            '((?N nil) ":" (?b nil)))
  (mx-check "f1 format: raw timestamp modifier parses"
            (mx-format-shape
             (elneo-room--compile-format "[%-t] %b"))
            '("[" (?t t) "] " (?b nil)))
  (mx-check "f1 format: padded and compact sender tokens collide"
            (mx-format-error "%n%N")
            "Duplicate format token %N")
  (mx-check "f1 format: modifier not allowed on compact sender"
            (mx-format-error "%-N")
            "Modifier not allowed on token %-N")

  (mx-check "f1 format: unknown token is invalid"
            (mx-format-error "%x%b")
            "Unknown format token %x")
  (mx-check "f1 format: dangling percent is invalid"
            (mx-format-error "hello %")
            "Dangling percent at end of format")
  (mx-check "f1 format: dangling modifier is invalid"
            (mx-format-error "%b%-")
            "Dangling modifier at end of format")
  (mx-check "f1 format: modifier on a non-sender token is invalid"
            (mx-format-error "%-b")
            "Modifier not allowed on token %-b")
  (mx-check "f1 format: repeated token is invalid"
            (mx-format-error "%a%a%b")
            "Duplicate format token %a")
  (mx-check "f1 format: repeated body token is invalid"
            (mx-format-error "%b%b")
            "Duplicate format token %b")
  (mx-check "f1 format: missing body token is invalid"
            (mx-format-error "no body here")
            "Format is missing the required body token")
  (mx-check "f1 format: non-string format is invalid"
            (mx-format-error nil)
            "Format must be a string")

  (let ((buf (mx-room))
        (layout (elneo-room--make-layout 0 80))
        (body-layout (elneo-room--make-layout 4 80)))
    (unwind-protect
        (with-current-buffer buf
          (setq-local elneo-room-avatars nil)
          (setq-local elneo-room-sender-width 10)
          (puthash "$parent"
                   (mx-msg "$parent" "parent"
                           :sender "@bob:hs" :sender-name "Bob")
                   elneo-room--seen)
          (cl-flet ((emit (name msg context &optional raw)
                        (erase-buffer)
                        (goto-char (point-min))
                        (elneo-room--format-emit-token
                         (list :type 'token :name name :raw raw)
                         msg context)
                        (buffer-substring-no-properties
                         (point-min) (point-max))))
            (let ((msg (mx-msg "$f1" "body" :edited t :read-check t))
                  (context (list :layout layout)))
              (elneo-room--format-emit-token
               (list :type 'token :name ?t :raw nil) msg context)
              (elneo-room--format-emit-token
               (list :type 'token :name ?n :raw nil) msg context)
              (elneo-room--format-emit-token
               (list :type 'token :name ?n :raw t) msg context)
              (elneo-room--format-emit-token
               (list :type 'token :name ?s :raw nil) msg context)
              (elneo-room--format-emit-token
               (list :type 'token :name ?c :raw nil) msg context)
              (mx-check "f1 emitter: time, padded/raw sender, status, check"
                        (buffer-substring-no-properties
                         (point-min) (point-max))
                        "16:00 Ann        Ann (edited) ✓✓")
              (mx-check "f1 emitter: raw timestamp drops its trailing space"
                        (emit ?t msg context t)
                        "16:00")
              (mx-check "f1 emitter: avatar empty with avatars off"
                        (emit ?a msg context) "")
              (setq-local elneo-room-avatars t)
              (mx-check "f1 emitter: avatar cell with avatars on"
                        (emit ?a msg context) "A  ")
              (setq-local elneo-room-avatars nil)
              (mx-check "f1 emitter: thread glyph"
                        (emit ?h (mx-msg "$th" "body"
                                         :thread-root "$root")
                              context)
                        (concat elneo-room-thread-glyph " "))
              (mx-check "f1 emitter: quote fragment"
                        (emit ?q (mx-msg "$reply" "reply"
                                         :reply-to "$parent")
                              context)
                        "↳ Bob: parent")
              (mx-check "f1 emitter: body uses the context layout"
                        (emit ?b (mx-msg "$body" "one\ntwo")
                              (list :layout body-layout))
                        "one\n    two")
              (mx-check "f1 emitter: compact sender truncates without padding"
                        (emit ?N (mx-msg "$compact" "body"
                                         :sender "@long:hs"
                                         :sender-name "Bartholomew")
                              context)
                        "Bartholom… ")
              (mx-check "f1 emitter: compact sender omits member names"
                        (emit ?N (mx-msg "$member" "joined the room"
                                         :msgtype "m.member")
                              context)
                        "")
              (mx-check "f1 emitter: poll rows"
                        (emit ?p (mx-msg "$poll" "Lunch?"
                                         :msgtype "m.poll.start"
                                         :poll (mx-poll
                                                (list "o1" "Pizza" 1 t
                                                      '("@me:hs"))
                                                '("o2" "Sushi" 0 nil nil)))
                              context)
                        "☑ Pizza (1)\n☐ Sushi\n")
              (mx-check "f1 emitter: reaction rows fall back to msg"
                        (emit ?r (mx-msg "$react" "react"
                                         :reactions
                                         '((:key "👍" :count 1)))
                              context)
                        "‹ 👍\n")
              (mx-check "f1 emitter: context reactions override msg"
                        (emit ?r (mx-msg "$react2" "react"
                                         :reactions
                                         '((:key "👎" :count 1)))
                              (list :layout layout
                                    :reactions '((:key "👍" :count 1))))
                        "‹ 👍\n")
              (mx-check "f1 emitter: nil context reactions suppress rows"
                        (emit ?r (mx-msg "$react3" "react"
                                         :reactions
                                         '((:key "👎" :count 1)))
                              (list :layout layout :reactions nil))
                        ""))))
      (kill-buffer buf)))

  ;; ---- F2a: classic template through the engine ----

  ;; The read check stays outside the block's tint and read-dim spans.
  (let ((buf (mx-room-with
              (list (mx-msg "$p" "seen" :thread-root "$root"
                            :read-check t :read-by '("@bob:hs"))))))
    (unwind-protect
        (with-current-buffer buf
          (goto-char (point-min))
          (search-forward "seen")
          (let* ((body-pos (1- (point)))
                 (body-face (get-text-property body-pos 'face))
                 (faces (if (listp body-face) body-face (list body-face)))
                 (check-pos (progn (search-forward "✓✓")
                                   (match-beginning 0))))
            (mx-check "f2a classic: riders stay tinted and read-dimmed"
                      (list (and (memq 'elneo-room-thread faces) t)
                            (and (memq 'elneo-room-read faces) t))
                      (list t t))
            (mx-check "f2a classic: read check stays outside the dim pass"
                      (get-text-property check-pos 'face)
                      'elneo-room-read)))
      (kill-buffer buf)))

  ;; A block re-render keeps the reaction row from the reactions hash.
  (let ((buf (mx-room-with (list (mx-msg "$p" "hello")))))
    (unwind-protect
        (with-current-buffer buf
          (elneo-room--on-reactions-update
           (list :profile "mxtest" :room-id "!r:mxtest.org"
                 :event-id "$p" :reactions '((:key "👍" :count 1))))
          (elneo-room--on-edited
           (list :profile "mxtest" :room-id "!r:mxtest.org"
                 :event-id "$p" :body "new body" :msgtype "m.text"
                 :media nil))
          (mx-check "f2a replace: hash reaction row survives re-render"
                    (list (mx-text-count "new body")
                          (mx-text-count "‹ 👍"))
                    (list 1 1)))
      (kill-buffer buf)))

  ;; Clearing all reactions also clears the seen entry, so a rebuild
  ;; does not resurrect the removed row.
  (let ((buf (mx-room-with
              (list (mx-msg "$p" "hello"
                            :reactions '((:key "👍" :count 1)))))))
    (unwind-protect
        (with-current-buffer buf
          (elneo-room--on-reactions-update
           (list :profile "mxtest" :room-id "!r:mxtest.org"
                 :event-id "$p" :reactions nil))
          (mx-check "f2a reaction clear: seen plist drops reactions"
                    (plist-get (gethash "$p" elneo-room--seen) :reactions)
                    nil)
          (cl-letf (((symbol-function 'elneo-room-get)
                     (lambda (&rest _)
                       (list :display-name "Test"
                             :room-id "!r:mxtest.org"))))
            (elneo-room--rebuild))
          (mx-check "f2a reaction clear: rebuild keeps the row gone"
                    (mx-text-count "‹") 0))
      (kill-buffer buf)))

  ;; ---- F2b: geometry and block rules for arbitrary formats ----

  (defun mx-stacked-format ()
    "Stacked format: header above a column-0 body and rows."
    "%a%t%h%-n\n%q%b%s%c%p%r")

  ;; The body token's output column fixes the block layout, not the
  ;; base layout handed to the renderer.
  (let* ((format (mx-stacked-format))
         (base (elneo-room--make-layout 19 80))
         (derived (elneo-room--make-layout 0 80))
         (buf (mx-room)))
    (unwind-protect
        (with-current-buffer buf
          (setq-local elneo-room-avatars nil)
          (let ((start (point)))
            (mx-format-block (mx-msg "$p" "hello") format base)
            (mx-check "f2b stacked: plain header and body at column 0"
                      (buffer-substring-no-properties
                       (point-min) (point-max))
                      "16:00 Ann\nhello\n")
            (mx-check "f2b stacked: block layout comes from the body line"
                      (list (get-text-property start 'elneo-room-layout)
                            (get-text-property start 'wrap-prefix))
                      (list derived ""))
            (let ((bounds (elneo-room--msg-block-bounds "$p")))
              (mx-check "f2b stacked: plain block covers header and body"
                        (list bounds
                              (and bounds
                                   (mx-block-covered-p
                                    (car bounds) (cdr bounds) "$p")))
                        (list (cons start (point)) t)))))
      (kill-buffer buf)))

  (let* ((format (mx-stacked-format))
         (base (elneo-room--make-layout 19 80))
         (derived (elneo-room--make-layout 0 80))
         (parent (mx-msg "$parent" "the parent"
                         :sender "@bob:hs" :sender-name "Bob"))
         (buf (mx-room)))
    (unwind-protect
        (with-current-buffer buf
          (setq-local elneo-room-avatars nil)
          (puthash "$parent" parent elneo-room--seen)
          (mx-format-block
           (mx-msg "$reply" "the reply" :reply-to "$parent")
           format base)
          (mx-check "f2b stacked: reply puts quote and body below the header"
                    (buffer-substring-no-properties
                     (point-min) (point-max))
                    "16:00 Ann\n↳ Bob: the parent\nthe reply\n")
          (goto-char (point-min))
          (search-forward "↳")
          (mx-check "f2b stacked: quote keeps its reply target"
                    (get-text-property (1- (point)) 'elneo-room-reply-target)
                    "$parent")
          (let ((bounds (elneo-room--msg-block-bounds "$reply")))
            (mx-check "f2b stacked: reply block layout and membership"
                      (list (equal (get-text-property
                                    (point-min) 'elneo-room-layout)
                                   derived)
                            bounds
                            (and bounds
                                 (mx-block-covered-p
                                  (car bounds) (cdr bounds) "$reply")))
                      (list t (cons (point-min) (point-max)) t))))
      (kill-buffer buf)))

  ;; A quote keeps the column where its token starts, and an inline
  ;; body breaks below it at that same column.
  (let* ((base (elneo-room--make-layout 0 80))
         (parent (mx-msg "$parent" "the parent"
                         :sender "@bob:hs" :sender-name "Bob"))
         (buf (mx-room)))
    (unwind-protect
        (with-current-buffer buf
          (setq-local elneo-room-avatars nil)
          (puthash "$parent" parent elneo-room--seen)
          (let ((start (point)))
            (mx-format-block
             (mx-msg "$reply" "the reply" :reply-to "$parent")
             "%-n | %q%b" base)
            (mx-check "f2b quote: body breaks below the quote column"
                      (buffer-substring-no-properties
                       (point-min) (point-max))
                      "Ann | ↳ Bob: the parent\n      the reply\n")
            (mx-check "f2b quote: derived layout uses the quote column"
                      (get-text-property start 'elneo-room-layout)
                      (elneo-room--make-layout 6 80))))
      (kill-buffer buf)))

  (let* ((format (mx-stacked-format))
         (base (elneo-room--make-layout 19 80))
         (buf (mx-room)))
    (unwind-protect
        (with-current-buffer buf
          (setq-local elneo-room-avatars nil)
          (mx-format-block (mx-msg "$p" "one\ntwo") format base)
          (mx-check "f2b stacked: hard newlines stay at the body column"
                    (buffer-substring-no-properties
                     (point-min) (point-max))
                    "16:00 Ann\none\ntwo\n"))
      (kill-buffer buf)))

  ;; A plain body at a nonzero token column indents its hard newlines
  ;; and sizes its width from that column.
  (let* ((base (elneo-room--make-layout 19 80))
         (buf (mx-room)))
    (unwind-protect
        (with-current-buffer buf
          (setq-local elneo-room-avatars nil)
          (let ((start (point)))
            (mx-format-block (mx-msg "$p" "one\ntwo") "  %b" base)
            (mx-check "f2b body: token column indents hard newlines"
                      (buffer-substring-no-properties
                       (point-min) (point-max))
                      "  one\n  two\n")
            (mx-check "f2b body: derived width subtracts the token column"
                      (get-text-property start 'elneo-room-layout)
                      (elneo-room--make-layout 2 80))))
      (kill-buffer buf)))

  ;; Picture body on a line with header content breaks to its own
  ;; line at the body token's column.
  (let* ((base (elneo-room--make-layout 0 80))
         (pic (mx-msg "$pic" "pic.png" :msgtype "m.image"
                      :media '((source (url . "mxc://h/p"))
                               (mimetype . "image/png")
                               (filename . "pic.png"))))
         (buf (mx-room)))
    (unwind-protect
        (with-current-buffer buf
          (setq-local elneo-room-avatars nil)
          (mx-format-block pic "%-n:%b" base)
          (mx-check "f2b block body: picture breaks to the body column"
                    (buffer-substring-no-properties
                     (point-min) (point-max))
                    "Ann:\n    [image: pic.png]\n")
          (mx-check "f2b block body: picture block gets the body layout"
                    (get-text-property (point-min) 'elneo-room-layout)
                    (elneo-room--make-layout 4 80)))
      (kill-buffer buf)))

  ;; Explicit newline before the body needs no extra break, and the
  ;; picture starts at column 0 with the stacked header above it.
  (let* ((format (mx-stacked-format))
         (base (elneo-room--make-layout 19 80))
         (pic (mx-msg "$pic" "pic.png" :msgtype "m.image"
                      :media '((source (url . "mxc://h/p"))
                               (mimetype . "image/png")
                               (filename . "pic.png"))))
         (buf (mx-room)))
    (unwind-protect
        (with-current-buffer buf
          (setq-local elneo-room-avatars nil)
          (mx-format-block pic format base)
          (mx-check "f2b stacked: picture needs no extra break after newline"
                    (buffer-substring-no-properties
                     (point-min) (point-max))
                    "16:00 Ann\n[image: pic.png]\n")
          (let ((bounds (elneo-room--msg-block-bounds "$pic")))
            (mx-check "f2b stacked: picture block layout and membership"
                      (list (equal (get-text-property
                                    (point-min) 'elneo-room-layout)
                                   (elneo-room--make-layout 0 80))
                            bounds
                            (and bounds
                                 (mx-block-covered-p
                                  (car bounds) (cdr bounds) "$pic")))
                      (list t (cons (point-min) (point-max)) t))))
      (kill-buffer buf)))

  ;; Rich body width follows the derived body column.
  (let* ((format (mx-stacked-format))
         (base (elneo-room--make-layout 19 24))
         (derived (elneo-room--make-layout 0 24))
         (msg (mx-msg "$rich" "aaaa bbbb cccc dddd eeee ffff"
                      :formatted-body
                      "<p>aaaa bbbb cccc dddd eeee ffff</p>"))
         (buf (mx-room)))
    (unwind-protect
        (with-current-buffer buf
          (setq-local elneo-room-avatars nil)
          (setq-local elneo-room-rich-bodies t)
          (let ((start (point)))
            (mx-format-block msg format base)
            (let* ((text (buffer-substring-no-properties
                          (point-min) (point-max)))
                   (lines (split-string text "\n" t)))
              (mx-check "f2b rich: body wraps to the derived width"
                        (> (length lines) 2) t)
              (mx-check "f2b rich: wrapped lines stay at column 0"
                        (cl-every (lambda (line)
                                    (not (string-prefix-p " " line)))
                                  (cdr lines))
                        t)
              (mx-check "f2b rich: block carries the derived width"
                        (get-text-property start 'elneo-room-layout)
                        derived))))
      (kill-buffer buf)))

  ;; Media callback caption row uses the derived layout, not the base.
  (let* ((format (mx-stacked-format))
         (base (elneo-room--make-layout 19 80))
         (derived (elneo-room--make-layout 0 80))
         (media '((source (url . "mxc://h/p"))
                  (mimetype . "image/png")
                  (filename . "pic.png")))
         (msg (mx-msg "$pic" "caption here" :msgtype "m.image"
                      :media media))
         (buf (mx-room)))
    (unwind-protect
        (with-current-buffer buf
          (setq-local elneo-room-avatars nil)
          (mx-format-block msg format base)
          (cl-letf (((symbol-function 'elneo--image-for-display)
                     (lambda (path) path))
                    ((symbol-function 'create-image)
                     (lambda (&rest _) '(fake-image)))
                    ((symbol-function 'insert-image)
                     (lambda (_img string &rest _) (insert string)))
                    ((symbol-function 'default-font-height)
                     (lambda () 24)))
            (elneo-room--on-media
             buf "$pic" '((@ok . t) (path . "/cache/png"))))
          (mx-check "f2b stacked: media caption sits at column 0"
                    (mx-line-with "caption here") "caption here")
          (let ((pos (save-excursion
                       (goto-char (point-min))
                       (search-forward "caption here")
                       (match-beginning 0))))
            (mx-check "f2b stacked: media caption keeps the derived layout"
                      (list (get-text-property pos 'elneo-room-layout)
                            (get-text-property pos 'wrap-prefix))
                      (list derived "")))
          (let ((bounds (elneo-room--msg-block-bounds "$pic")))
            (mx-check "f2b stacked: media caption extends block membership"
                      (and bounds
                           (mx-block-covered-p
                            (car bounds) (cdr bounds) "$pic"))
                      t)))
      (kill-buffer buf)))

  ;; Poll rows start their own line at the body column.
  (let* ((format (mx-stacked-format))
         (base (elneo-room--make-layout 19 80))
         (msg (mx-msg "$poll" "Lunch?" :msgtype "m.poll.start"
                      :poll (mx-poll (list "o1" "Pizza" 1 t '("@me:hs"))
                                     '("o2" "Sushi" 0 nil nil))))
         (buf (mx-room)))
    (unwind-protect
        (with-current-buffer buf
          (setq-local elneo-room-avatars nil)
          (mx-format-block msg format base)
          (mx-check "f2b stacked: poll rows start their own line at column 0"
                    (buffer-substring-no-properties
                     (point-min) (point-max))
                    (concat "16:00 Ann\nLunch?\n"
                            "☑ Pizza (1)\n☐ Sushi\n"))
          (let ((bounds (elneo-room--msg-block-bounds "$poll")))
            (mx-check "f2b stacked: poll block layout and membership"
                      (list (equal (get-text-property
                                    (point-min) 'elneo-room-layout)
                                   (elneo-room--make-layout 0 80))
                            bounds
                            (and bounds
                                 (mx-block-covered-p
                                  (car bounds) (cdr bounds) "$poll")))
                      (list t (cons (point-min) (point-max)) t))))
      (kill-buffer buf)))

  ;; Reaction rows start their own line at the body column.
  (let* ((format (mx-stacked-format))
         (base (elneo-room--make-layout 19 80))
         (msg (mx-msg "$react" "react me"
                      :reactions '((:key "👍" :count 1))))
         (buf (mx-room)))
    (unwind-protect
        (with-current-buffer buf
          (setq-local elneo-room-avatars nil)
          (mx-format-block msg format base)
          (mx-check "f2b stacked: reaction row starts its own line at column 0"
                    (buffer-substring-no-properties
                     (point-min) (point-max))
                    "16:00 Ann\nreact me\n‹ 👍\n")
          (let ((bounds (elneo-room--msg-block-bounds "$react")))
            (mx-check "f2b stacked: reaction block layout and membership"
                      (list (equal (get-text-property
                                    (point-min) 'elneo-room-layout)
                                   (elneo-room--make-layout 0 80))
                            bounds
                            (and bounds
                                 (mx-block-covered-p
                                  (car bounds) (cdr bounds) "$react")))
                      (list t (cons (point-min) (point-max)) t))))
      (kill-buffer buf)))

  ;; Status/check stay on the body line; block marks cover the header
  ;; and body, while the read check stays outside the pass.
  (let* ((format (mx-stacked-format))
         (base (elneo-room--make-layout 19 80))
         (msg (mx-msg "$p" "seen msg" :thread-root "$root"
                      :edited t :read-check t :read-by '("@bob:hs")))
         (buf (mx-room)))
    (unwind-protect
        (with-current-buffer buf
          (setq-local elneo-room-avatars nil)
          (mx-format-block msg format base)
          (mx-check "f2b stacked: status and check follow the body"
                    (buffer-substring-no-properties
                     (point-min) (point-max))
                    (concat "16:00 " elneo-room-thread-glyph
                            " Ann\nseen msg (edited) ✓✓\n"))
          (goto-char (point-min))
          (search-forward "seen")
          (let* ((body-face (get-text-property (1- (point)) 'face))
                 (faces (if (listp body-face) body-face (list body-face)))
                 (check-pos (progn (search-forward "✓✓")
                                   (match-beginning 0))))
            (mx-check "f2b stacked: header and body take tint and read dim"
                      (list (and (memq 'elneo-room-thread faces) t)
                            (and (memq 'elneo-room-read faces) t))
                      (list t t))
            (mx-check "f2b stacked: check stays outside the mark pass"
                      (get-text-property check-pos 'face)
                      'elneo-room-read)))
      (kill-buffer buf)))

  ;; Member and emote rows keep their semantics under the stacked
  ;; format: no sender cell on member rows, raw emote keeps its star.
  (let* ((format (mx-stacked-format))
         (base (elneo-room--make-layout 19 80))
         (buf (mx-room)))
    (unwind-protect
        (with-current-buffer buf
          (setq-local elneo-room-avatars nil)
          (mx-format-block
           (mx-msg "$member" "joined the room" :msgtype "m.member")
           format base)
          (let ((member-end (point)))
            (mx-format-block
             (mx-msg "$emote" "waves" :msgtype "m.emote")
             format base)
            (mx-check "f2b stacked: member and emote keep their semantics"
                      (buffer-substring-no-properties
                       (point-min) (point-max))
                      (concat "16:00 \njoined the room\n"
                              "16:00 * Ann\nwaves\n"))
            (let ((member-bounds (cons (point-min) member-end))
                  (emote-bounds (cons member-end (point-max))))
              (mx-check "f2b stacked: member and emote blocks cover their rows"
                        (list (mx-block-covered-p
                               (car member-bounds) (cdr member-bounds)
                               "$member")
                              (mx-block-covered-p
                               (car emote-bounds) (cdr emote-bounds)
                               "$emote"))
                        (list t t)))))
      (kill-buffer buf)))

  ;; Classic template: derived geometry follows the real prefix
  ;; column, not the padded sender grid (17), for emote, member and
  ;; thread-glyph reply rows.
  (let ((buf (mx-room)))
    (unwind-protect
        (with-current-buffer buf
          (setq-local elneo-room-avatars nil)
          (setq-local elneo-room-sender-width 10)
          (elneo-room--append-messages
           (list (mx-msg "$emote" "one\ntwo" :msgtype "m.emote")))
          (mx-check "classic emote: hard newlines use the real prefix column"
                    (buffer-substring-no-properties
                     (point-min) (point-max))
                    "16:00 * Ann one\n            two\n")
          (mx-check "classic emote: layout and wrap-prefix use the body column"
                    (list (get-text-property (point-min) 'elneo-room-layout)
                          (get-text-property (point-min) 'wrap-prefix))
                    (list (elneo-room--make-layout 12 80)
                          "            ")))
      (kill-buffer buf)))

  (let ((buf (mx-room)))
    (unwind-protect
        (with-current-buffer buf
          (setq-local elneo-room-avatars nil)
          (setq-local elneo-room-sender-width 10)
          (elneo-room--append-messages
           (list (mx-msg "$member" "joined the room" :msgtype "m.member")))
          (mx-check "classic member: body starts at the real prefix column"
                    (buffer-substring-no-properties
                     (point-min) (point-max))
                    "16:00 joined the room\n")
          (mx-check "classic member: layout and wrap-prefix use the body column"
                    (list (get-text-property (point-min) 'elneo-room-layout)
                          (get-text-property (point-min) 'wrap-prefix))
                    (list (elneo-room--make-layout 6 80)
                          "      ")))
      (kill-buffer buf)))

  (let ((buf (mx-room)))
    (unwind-protect
        (with-current-buffer buf
          (setq-local elneo-room-avatars nil)
          (setq-local elneo-room-sender-width 10)
          (puthash "$parent"
                   (mx-msg "$parent" "parent"
                           :sender "@bob:hs" :sender-name "Bob")
                   elneo-room--seen)
          (elneo-room--append-messages
           (list (mx-msg "$reply" "reply"
                         :thread-root "$root" :reply-to "$parent")))
          (mx-check "classic thread reply: quote and body use the glyph column"
                    (buffer-substring-no-properties
                     (point-min) (point-max))
                    (concat "16:00 " elneo-room-thread-glyph
                            " Ann        ↳ Bob: parent\n"
                            "                    reply\n"))
          (mx-check "classic thread reply: layout and wrap-prefix use the glyph column"
                    (list (get-text-property (point-min) 'elneo-room-layout)
                          (get-text-property (point-min) 'wrap-prefix))
                    (list (elneo-room--make-layout 20 80)
                          "                    ")))
      (kill-buffer buf)))

  ;; ---- F3: public styles ----

  (mx-check "f3 default: message style is auto"
            elneo-room-message-style 'auto)
  (mx-check "f3 styles: classic, compact, irc, stacked and clbuttic are predefined"
            (mapcar #'car elneo-room-message-styles)
            '(classic compact irc stacked clbuttic))

  (let ((buf (mx-room)))
    (unwind-protect
        (with-current-buffer buf
          (setq-local elneo-room-avatars nil)
          (setq-local elneo-room-sender-width 10)
          (setq-local elneo-room-message-style 'clbuttic)
          (elneo-room--append-messages (list (mx-msg "$p" "hello")))
          (mx-check "f3 clbuttic: classic with an unpadded sender"
                    (buffer-substring-no-properties
                     (point-min) (point-max))
                    "16:00 Ann hello\n")
          (mx-check "f3 clbuttic: layout follows the raw sender column"
                    (list (get-text-property (point-min) 'elneo-room-layout)
                          (get-text-property (point-min) 'wrap-prefix))
                    (list (elneo-room--make-layout 10 80)
                          "          ")))
      (kill-buffer buf)))

  ;; Compact keeps the classic line shape without padding and truncates
  ;; long names to the sender width.
  (let ((buf (mx-room)))
    (unwind-protect
        (with-current-buffer buf
          (setq-local elneo-room-avatars nil)
          (setq-local elneo-room-sender-width 10)
          (setq-local elneo-room-message-style 'compact)
          (elneo-room--append-messages
           (list (mx-msg "$short" "hello")
                 (mx-msg "$long" "long hello"
                         :sender "@bartholomew:hs"
                         :sender-name "Bartholomew")
                 (mx-msg "$member" "joined the room"
                         :msgtype "m.member")))
          (mx-check "f3 compact: short names stay tight, long names truncate"
                    (buffer-substring-no-properties
                     (point-min) (point-max))
                    (concat "16:00 Ann hello\n"
                            "16:00 Bartholom… long hello\n"
                            "16:00 joined the room\n"))
          (let ((bounds (elneo-room--msg-block-bounds "$long")))
            (mx-check "f3 compact: layout follows the truncated sender"
                      (list (get-text-property
                             (car bounds) 'elneo-room-layout)
                            (get-text-property
                             (car bounds) 'wrap-prefix))
                      (list (elneo-room--make-layout 17 80)
                            "                 "))))
      (kill-buffer buf)))

  ;; The IRC style puts bracketed time and the compact sender inline.
  (let ((buf (mx-room)))
    (unwind-protect
        (with-current-buffer buf
          (setq-local elneo-room-avatars nil)
          (setq-local elneo-room-sender-width 10)
          (setq-local elneo-room-message-style 'irc)
          (elneo-room--append-messages
           (list (mx-msg "$short" "hello")
                 (mx-msg "$member" "joined the room"
                         :msgtype "m.member")))
          (mx-check "f3 irc: bracketed time and tight sender"
                    (buffer-substring-no-properties
                     (point-min) (point-max))
                    (concat "[16:00] Ann hello\n"
                            "[16:00] joined the room\n"))
          (mx-check "f3 irc: layout follows the body column"
                    (list (get-text-property (point-min) 'elneo-room-layout)
                          (get-text-property (point-min) 'wrap-prefix))
                    (list (elneo-room--make-layout 12 80)
                          "            ")))
      (kill-buffer buf)))

  ;; auto still renders classic on desktop.
  (let ((default (mx-render (list (mx-msg "$p" "hello"))))
        (buf (mx-room)))
    (unwind-protect
        (with-current-buffer buf
          (setq-local elneo-room-avatars nil)
          (setq-local elneo-room-message-style 'classic)
          (elneo-room--append-messages (list (mx-msg "$p" "hello")))
          (mx-check "f3 auto: desktop default matches classic"
                    default
                    (buffer-substring-no-properties
                     (point-min) (point-max))))
      (kill-buffer buf)))

  ;; auto picks stacked on Android; explicit classic still wins.
  (let ((buf (mx-room)))
    (unwind-protect
        (with-current-buffer buf
          (setq-local elneo-room-avatars nil)
          (setq-local elneo-room-sender-width 10)
          (cl-letf (((symbol-function 'featurep)
                     (lambda (feature) (eq feature 'android))))
            (elneo-room--append-messages (list (mx-msg "$p" "hello"))))
          (mx-check "f4 android auto: renders stacked"
                    (buffer-substring-no-properties
                     (point-min) (point-max))
                    "16:00 Ann\nhello\n")
          (mx-check "f4 android auto: stacked body is full width"
                    (list (get-text-property (point-min) 'elneo-room-layout)
                          (get-text-property (point-min) 'wrap-prefix))
                    (list (elneo-room--make-layout 0 80) "")))
      (kill-buffer buf)))

  (let ((buf (mx-room)))
    (unwind-protect
        (with-current-buffer buf
          (setq-local elneo-room-avatars nil)
          (setq-local elneo-room-sender-width 10)
          (setq-local elneo-room-message-style 'classic)
          (cl-letf (((symbol-function 'featurep)
                     (lambda (feature) (eq feature 'android))))
            (elneo-room--append-messages (list (mx-msg "$p" "hello"))))
          (mx-check "f4 android classic override: renders classic"
                    (buffer-substring-no-properties
                     (point-min) (point-max))
                    "16:00 Ann        hello\n")
          (mx-check "f4 android classic override: classic body column"
                    (list (get-text-property (point-min) 'elneo-room-layout)
                          (get-text-property (point-min) 'wrap-prefix))
                    (list (elneo-room--make-layout 17 80)
                          "                 ")))
      (kill-buffer buf)))

  ;; Explicit stacked style renders header, quote and body stacked.
  (let* ((parent (mx-msg "$parent" "the parent"
                         :sender "@bob:hs" :sender-name "Bob"))
         (reply (mx-msg "$reply" "the reply" :reply-to "$parent"))
         (buf (mx-room)))
    (unwind-protect
        (with-current-buffer buf
          (setq-local elneo-room-avatars nil)
          (setq-local elneo-room-sender-width 10)
          (setq-local elneo-room-message-style 'stacked)
          (puthash "$parent" parent elneo-room--seen)
          (elneo-room--append-messages (list reply))
          (mx-check "f3 stacked: renders header above quote and body"
                    (buffer-substring-no-properties
                     (point-min) (point-max))
                    "16:00 Ann\n↳ Bob: the parent\nthe reply\n")
          (mx-check "f3 stacked: block layout is full width"
                    (list (get-text-property (point-min) 'elneo-room-layout)
                          (get-text-property (point-min) 'wrap-prefix))
                    (list (elneo-room--make-layout 0 80) "")))
      (kill-buffer buf)))

  ;; A custom style plist changes placement.
  (let ((buf (mx-room)))
    (unwind-protect
        (with-current-buffer buf
          (setq-local elneo-room-avatars nil)
          (setq-local elneo-room-sender-width 10)
          (setq-local elneo-room-message-style '(:format "%-n > %b"))
          (elneo-room--append-messages (list (mx-msg "$p" "hello")))
          (mx-check "f3 custom style: custom format moves the body"
                    (buffer-substring-no-properties
                     (point-min) (point-max))
                    "Ann > hello\n")
          (mx-check "f3 custom style: layout follows the custom body column"
                    (list (get-text-property (point-min) 'elneo-room-layout)
                          (get-text-property (point-min) 'wrap-prefix))
                    (list (elneo-room--make-layout 6 80)
                          "      ")))
      (kill-buffer buf)))

  ;; Named styles from the alist resolve the same way as custom specs.
  (let ((elneo-room-message-styles
         (cons '(tiny . (:format "%-n:%b"))
               elneo-room-message-styles))
        (buf (mx-room)))
    (unwind-protect
        (with-current-buffer buf
          (setq-local elneo-room-avatars nil)
          (setq-local elneo-room-sender-width 10)
          (setq-local elneo-room-message-style 'tiny)
          (elneo-room--append-messages (list (mx-msg "$p" "hello")))
          (mx-check "f3 named style: style symbol uses its entry"
                    (buffer-substring-no-properties
                     (point-min) (point-max))
                    "Ann:hello\n"))
      (kill-buffer buf)))

  ;; Invalid specs warn once per style and fall back to classic.
  (dolist (style (list '(:format "%x %b")
                       '(:description "no format")
                       'missing-style))
    (let ((elneo-room--style-warned (make-hash-table :test 'equal))
          (warnings nil)
          (buf (mx-room)))
      (unwind-protect
          (with-current-buffer buf
            (setq-local elneo-room-avatars nil)
            (setq-local elneo-room-sender-width 10)
            (setq-local elneo-room-message-style style)
            (cl-letf (((symbol-function 'display-warning)
                       (lambda (&rest args) (push args warnings))))
              (elneo-room--append-messages
               (list (mx-msg "$a" "one") (mx-msg "$b" "two"))))
            (mx-check (format "f3 invalid style %S: falls back to classic"
                              style)
                      (buffer-substring-no-properties
                       (point-min) (point-max))
                      (concat "16:00 Ann        one\n"
                              "16:00 Ann        two\n"))
            (mx-check (format "f3 invalid style %S: warns once" style)
                      (length warnings) 1))
        (kill-buffer buf))))

  ;; Point commands resolve from every row of a stacked block.
  (let* ((poll (mx-poll (list "o1" "Pizza" 1 t '("@me:hs"))
                        '("o2" "Sushi" 0 nil nil)))
         (parent (mx-msg "$parent" "the parent" :sender "@bob:hs"
                         :sender-name "Bob"))
         (reply (mx-msg "$p" "the reply" :reply-to "$parent" :is-own t
                        :reactions '((:key "👍" :count 1)) :edited t
                        :read-check t :read-by '("@bob:hs")
                        :poll poll))
         (pic (mx-msg "$pic" "pic.png" :msgtype "m.image"
                      :sender "@cara:hs" :sender-name "Cara"
                      :media '((source (url . "mxc://h/p"))
                               (mimetype . "image/png")
                               (filename . "pic.png"))))
         (buf (mx-room-with (list parent reply pic) 'stacked)))
    (unwind-protect
        (with-current-buffer buf
          (dolist (case (list
                         (list "header" "Ann" t "$p" "the reply")
                         (list "quote" "↳" nil "$p" "the reply")
                         (list "body" "the reply" t "$p" "the reply")
                         (list "poll option" "Pizza" t "$p" "the reply")
                         (list "reaction" "👍" t "$p" "the reply")
                         (list "status footer" "(edited)" nil "$p" "the reply")
                         (list "check footer" "✓✓" nil "$p" "the reply")
                         (list "media" "[image: pic.png]" nil "$pic" "pic.png")))
            (let ((label (nth 0 case))
                  (needle (nth 1 case))
                  (line-start (nth 2 case))
                  (id (nth 3 case))
                  (body (nth 4 case)))
              (mx-check (format "f3 stacked point: resolves from %s" label)
                        (mx-message-id-at needle line-start) id)
              (mx-check (format "f3 stacked point: copy from %s" label)
                        (mx-copy-at needle line-start) (list :ok body))
              (mx-check (format "f3 stacked point: reply from %s" label)
                        (mx-reply-at needle line-start) (list :ok id))
              (mx-check (format "f3 stacked point: react from %s" label)
                        (mx-reactor-at needle line-start)
                        (list :ok (list id "👍")))
              (mx-check (format "f3 stacked point: pin from %s" label)
                        (mx-pin-at needle line-start) (list :ok id))))
          (let (target)
            (cl-letf (((symbol-function 'elneo-room--jump-to-reply)
                       (lambda (id) (setq target id))))
              (mx-goto "↳" nil)
              (call-interactively #'elneo-room--ret))
            (mx-check "f3 stacked point: RET on quote jumps to parent"
                      target "$parent"))
          (let (opened)
            (cl-letf (((symbol-function 'elneo-room-open-media-at-point)
                       (lambda () (interactive) (setq opened t))))
              (mx-goto "[image: pic.png]" nil)
              (call-interactively #'elneo-room--ret))
            (mx-check "f3 stacked point: RET on media opens it"
                      opened t))
          (let (vote)
            (cl-letf (((symbol-function 'completing-read)
                       (lambda (&rest _) "Pizza (1)"))
                      ((symbol-function 'elneo-poll-vote)
                       (lambda (_profile _room id selections &rest _)
                         (setq vote (list id selections)))))
              (mx-goto "Pizza" t)
              (call-interactively #'elneo-room--p))
            (mx-check "f3 stacked point: poll vote from an option row"
                      vote '("$p" ("o1")))))
      (kill-buffer buf)))

  ;; Edit, reaction and poll updates replace the right block under stacked.
  (let ((buf (mx-room)))
    (unwind-protect
        (with-current-buffer buf
          (setq-local elneo-room-avatars nil)
          (setq-local elneo-room-sender-width 10)
          (setq-local elneo-room-message-style 'stacked)
          (elneo-room--append-messages
           (list (mx-msg "$before" "before")
                 (mx-msg "$p" "old body")
                 (mx-msg "$after" "after")))
          (elneo-room--on-edited
           (list :profile "mxtest" :room-id "!r:mxtest.org"
                 :event-id "$p" :body "new body"
                 :msgtype "m.text" :media nil))
          (let ((bounds (elneo-room--msg-block-bounds "$p")))
            (mx-check "f3 stacked edit: replacement keeps the stacked block"
                      (list (buffer-substring-no-properties
                             (car bounds) (cdr bounds))
                            (get-text-property (car bounds)
                                               'elneo-room-layout)
                            (get-text-property (car bounds)
                                               'wrap-prefix))
                      (list "16:00 Ann\nnew body (edited)\n"
                            (elneo-room--make-layout 0 80)
                            "")))
          (mx-check-exact-stamp "f3 stacked edit" "$p")
          (mx-check-exact-stamp "f3 stacked edit neighbor" "$before")
          (mx-check-exact-stamp "f3 stacked edit neighbor" "$after"))
      (kill-buffer buf)))

  (let ((buf (mx-room)))
    (unwind-protect
        (with-current-buffer buf
          (setq-local elneo-room-avatars nil)
          (setq-local elneo-room-sender-width 10)
          (setq-local elneo-room-message-style 'stacked)
          (elneo-room--append-messages
           (list (mx-msg "$before" "before")
                 (mx-msg "$p" "react me"
                         :reactions '((:key "👍" :count 1)))
                 (mx-msg "$after" "after")))
          (elneo-room--on-reactions-update
           (list :profile "mxtest" :room-id "!r:mxtest.org"
                 :event-id "$p" :reactions '((:key "❤" :count 2))))
          (let ((bounds (elneo-room--msg-block-bounds "$p")))
            (mx-check "f3 stacked reaction: row refreshed in the block"
                      (list (buffer-substring-no-properties
                             (car bounds) (cdr bounds))
                            (mx-text-count "👍"))
                      (list "16:00 Ann\nreact me\n‹ ❤ ×2\n" 0)))
          (mx-check-exact-stamp "f3 stacked reaction" "$p")
          (mx-check-exact-stamp "f3 stacked reaction neighbor" "$before")
          (mx-check-exact-stamp "f3 stacked reaction neighbor" "$after"))
      (kill-buffer buf)))

  (let* ((poll (mx-poll (list "o1" "Pizza" 1 t '("@me:hs"))
                        '("o2" "Sushi" 0 nil nil)))
         (new-poll (mx-poll
                    (list "o1" "Pasta" 3 t '("@a:hs" "@b:hs" "@me:hs"))
                    '("o2" "Sushi" 0 nil nil)))
         (buf (mx-room)))
    (unwind-protect
        (with-current-buffer buf
          (setq-local elneo-room-avatars nil)
          (setq-local elneo-room-sender-width 10)
          (setq-local elneo-room-message-style 'stacked)
          (elneo-room--append-messages
           (list (mx-msg "$before" "before")
                 (mx-msg "$p" "Lunch?" :msgtype "m.poll.start"
                         :poll poll)
                 (mx-msg "$after" "after")))
          (elneo-room--on-poll-update
           (list :profile "mxtest" :room-id "!r:mxtest.org"
                 :event-id "$p" :poll new-poll))
          (let ((bounds (elneo-room--msg-block-bounds "$p")))
            (mx-check "f3 stacked poll: rows refreshed in the block"
                      (buffer-substring-no-properties
                       (car bounds) (cdr bounds))
                      "16:00 Ann\nLunch?\n☑ Pasta (3)\n☐ Sushi\n"))
          (mx-check-exact-stamp "f3 stacked poll" "$p")
          (mx-check-exact-stamp "f3 stacked poll neighbor" "$before")
          (mx-check-exact-stamp "f3 stacked poll neighbor" "$after"))
      (kill-buffer buf)))

  ;; Media update and callback keep the caption row in the stacked block.
  (let* ((media '((source (url . "mxc://h/p"))
                  (mimetype . "image/png")
                  (filename . "pic.png")))
         (buf (mx-room))
         (fetch-cb nil))
    (unwind-protect
        (with-current-buffer buf
          (setq-local elneo-room-avatars nil)
          (setq-local elneo-room-sender-width 10)
          (setq-local elneo-room-message-style 'stacked)
          (elneo-room--append-messages
           (list (mx-msg "$before" "before")
                 (mx-msg "$pic" "old caption" :msgtype "m.image"
                         :media media)
                 (mx-msg "$after" "after")))
          (cl-letf (((symbol-function 'elneo--image-for-display)
                     (lambda (path) path))
                    ((symbol-function 'create-image)
                     (lambda (&rest _) '(fake-image)))
                    ((symbol-function 'insert-image)
                     (lambda (_img string &rest _) (insert string)))
                    ((symbol-function 'default-font-height) (lambda () 24))
                    ((symbol-function 'default-font-width) (lambda () 10))
                    ((symbol-function 'elneo-download-media)
                     (lambda (_profile _source _format callback &rest _)
                       (setq fetch-cb callback))))
            (elneo-room--fetch-media-range (point-min) (point-max))
            (elneo-room--on-edited
             (list :profile "mxtest" :room-id "!r:mxtest.org"
                   :event-id "$pic" :body "new caption"
                   :msgtype "m.image" :media media))
            (funcall fetch-cb "mxtest"
                     '((@ok . t) (path . "/cache/pic.png")))
            (let ((pos (save-excursion
                         (goto-char (point-min))
                         (search-forward "new caption")
                         (match-beginning 0))))
              (mx-check "f3 stacked media: caption stays at column 0"
                        (mx-line-with "new caption")
                        "new caption (edited)")
              (mx-check "f3 stacked media: caption keeps the stacked layout"
                        (list (get-text-property pos 'elneo-room-layout)
                              (get-text-property pos 'wrap-prefix))
                        (list (elneo-room--make-layout 0 80) ""))
              (mx-check "f3 stacked media: caption resolves the message"
                        (mx-message-id-at "new caption" nil) "$pic")
              (mx-check "f3 stacked media: copy from the caption"
                        (mx-copy-at "new caption" nil)
                        (list :ok "new caption")))
            (mx-check-exact-stamp "f3 stacked media" "$pic")
            (mx-check-exact-stamp "f3 stacked media neighbor" "$before")
            (mx-check-exact-stamp "f3 stacked media neighbor" "$after")))
      (kill-buffer buf)))

  ;; ---- thread root through the public open path ----

  (let* ((page `((@ok . t)
                 (room_id . "!r:mxtest.org")
                 (thread_root . "$root")
                 (root . ((event_id . "$root")
                          (sender . "@ann:hs")
                          (body . "the root")
                          (ts . ,mx-ts)
                          (msgtype . "m.text")))
                 (messages . [])))
         (buf (cl-letf (((symbol-function 'elneo-room-thread-messages)
                         (lambda (_profile _room _root _limit _from cb)
                           (funcall cb "mxtest" page)))
                        ((symbol-function 'pop-to-buffer) #'ignore))
                (elneo-thread-open "mxtest" "!r:mxtest.org" "$root" nil))))
    (unwind-protect
        (with-current-buffer buf
          (goto-char (point-min))
          (search-forward "the root")
          (goto-char (line-beginning-position))
          (mx-check "thread: the pinned root uses the classic layout"
                    (buffer-substring-no-properties
                     (line-beginning-position) (line-end-position))
                    "@  16:00 @ann:hs        the root")
          (let ((old (elneo-room--block-bounds "$root"))
                (new (elneo-room--msg-block-bounds "$root")))
            (mx-check "thread: root block bounds and membership"
                      (list new old
                            (and new
                                 (eq (char-after (1- (cdr new))) ?\n)
                                 (mx-block-covered-p
                                  (car new) (cdr new) "$root")))
                      (list old old t))
            (mx-check-exact-stamp "thread root" "$root")
            (mx-check "thread: root block carries its layout"
                      (and new
                           (equal (get-text-property
                                   (car new) 'elneo-room-layout)
                                  (elneo-room--layout-classic)))
                      t))
          (mx-check "point: copy resolves from the thread root block"
                    (mx-copy-at "the root" t)
                    (list :ok "the root")))
      (kill-buffer buf)))

  ;; The pinned thread root follows the selected message style.
  (let* ((page `((@ok . t)
                 (room_id . "!r:mxtest.org")
                 (thread_root . "$sroot")
                 (root . ((event_id . "$sroot")
                          (sender . "@ann:hs")
                          (body . "the root")
                          (ts . ,mx-ts)
                          (msgtype . "m.text")))
                 (messages . [])))
         (buf (let ((elneo-room-avatars nil)
                    (elneo-room-sender-width 10)
                    (elneo-room-message-style 'stacked))
                (cl-letf (((symbol-function 'elneo-room-thread-messages)
                           (lambda (_profile _room _root _limit _from cb)
                             (funcall cb "mxtest" page)))
                          ((symbol-function 'pop-to-buffer) #'ignore))
                  (elneo-thread-open "mxtest" "!r:mxtest.org" "$sroot" nil)))))
    (unwind-protect
        (with-current-buffer buf
          (let* ((bounds (elneo-room--msg-block-bounds "$sroot"))
                 (beg (car bounds))
                 (end (cdr bounds)))
            (mx-check "thread: stacked root renders header above body"
                      (and bounds
                           (buffer-substring-no-properties beg end))
                      "16:00 @ann:hs\nthe root\n")
            (mx-check "thread: stacked root block carries its layout"
                      (and bounds
                           (list (get-text-property beg 'elneo-room-layout)
                                 (get-text-property beg 'wrap-prefix)))
                      (list (elneo-room--make-layout 0 80) ""))
            (mx-check-exact-stamp "thread root stacked" "$sroot")
            (mx-check "point: stacked thread root resolves from its header"
                      (mx-copy-at "16:00 @ann:hs")
                      (list :ok "the root"))))
      (kill-buffer buf)))

  (message "message-layout-test: %d passed, %d failed" pass fail)
  (kill-emacs (if (= fail 0) 0 1)))
