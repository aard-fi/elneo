;;; touch-pull-test.el --- pull past the left limit to reveal the bar -*- lexical-binding: t; -*-

;; A left-to-right touch drag that starts at the room window's left
;; scroll limit accumulates until the threshold is crossed, then
;; reveals a hidden/rail room bar and consumes the rest of the
;; gesture.  Everything else delegates to `touch-screen-scroll'.
;;
;; Run: emacs -Q --batch -L lisp -l test/touch-pull-test.el

(require 'cl-lib)
(require 'elneo-room)
(require 'elneo-room-bar)

(let ((pass 0) (fail 0))
  (defun mx-check (label got expected)
    (if (equal got expected)
        (progn (cl-incf pass) (message "ok: %s" label))
      (cl-incf fail)
      (message "FAIL: %s — got %S, expected %S" label got expected)))
  (defun mx-clear-pull ()
    (set-frame-parameter (selected-frame) 'elneo-room-bar-pull nil)
    (setq elneo-room-bar--dismiss-frame nil)
    (remove-hook 'post-command-hook
                 #'elneo-room-bar--dismiss-after-command)
    (remove-hook 'pre-command-hook #'elneo-room-bar--on-pre-command))
  (defun mx-global-hook-p (hook function)
    (and (memq function (default-value hook)) t))

  ;; ---- Pure gesture step: threshold, horizontal dominance, cancel.
  (mx-check "pull: a short rightward drag accumulates"
            (elneo-room--pull-step nil -15 2 t 40)
            '((15 . 2) . continue))
  (mx-check "pull: reaching the threshold fires"
            (elneo-room--pull-step '(15 . 2) -30 1 t 40)
            '(done . pull))
  (mx-check "pull: a single long drag fires at once"
            (elneo-room--pull-step nil -45 2 t 40)
            '(done . pull))
  (mx-check "pull: a leftward drag delegates"
            (elneo-room--pull-step nil 20 0 t 40)
            '(nil . delegate))
  (mx-check "pull: away from the left limit delegates"
            (elneo-room--pull-step nil -50 0 nil 40)
            '(nil . delegate))
  (mx-check "pull: a vertical drag delegates"
            (elneo-room--pull-step nil -5 -15 t 40)
            '(nil . delegate))
  (mx-check "pull: vertical motion cancels a pending pull"
            (elneo-room--pull-step '(15 . 2) 0 -20 t 40)
            '(nil . delegate))
  (mx-check "pull: reversing past the start delegates"
            (elneo-room--pull-step '(15 . 2) 20 0 t 40)
            '(nil . delegate))
  (mx-check "pull: after firing the rest of the gesture is consumed"
            (elneo-room--pull-step 'done -20 0 nil 40)
            '(done . consume))

  ;; ---- Room-bar reveal: hidden and rail change, wide stays put.
  (let ((buf (generate-new-buffer " *mx-bar-reveal*"))
        (calls nil))
    (unwind-protect
        (let ((elneo-room-bar--buffer buf))
          (with-current-buffer buf (setq elneo-room-bar--state 'rail))
          (cl-letf (((symbol-function 'elneo-room-bar--window-in-frame)
                     (lambda (&optional _frame) nil))
                    ((symbol-function 'elneo-room-bar-refresh-full)
                     (lambda () (push 'refresh calls)))
                    ((symbol-function 'elneo-room-bar--display-buffer)
                     (lambda (&optional _frame) (push 'display calls) 'fake)))
            (mx-check "reveal: a hidden bar is revealable"
                      (elneo-room-bar-revealable-p) t)
            (mx-check "reveal: showing a hidden rail returns true"
                      (elneo-room-bar-reveal) t)
            (with-current-buffer buf
              (mx-check "reveal: a hidden bar comes back wide"
                        elneo-room-bar--state 'wide))
            (mx-check "reveal: the hidden shape change refreshes once"
                      (cl-count 'refresh calls) 1)
            (mx-check "reveal: the hidden bar is displayed"
                      (cl-count 'display calls) 1)
            (setq calls nil)
            (mx-check "reveal: a hidden wide bar still shows"
                      (elneo-room-bar-reveal) t)
            (mx-check "reveal: an already-wide hidden bar does not re-render"
                      (cl-count 'refresh calls) 0)
            (mx-check "reveal: an already-wide hidden bar displays"
                      (cl-count 'display calls) 1))
          ;; Visible rail: expand it through the shape toggle.
          (with-current-buffer buf (setq elneo-room-bar--state 'rail))
          (let ((toggled nil))
            (cl-letf (((symbol-function 'elneo-room-bar--window-in-frame)
                       (lambda (&optional _frame) 'bar-window))
                      ((symbol-function 'elneo-room-bar-toggle-state)
                       (lambda (&optional state) (setq toggled (or state 'none)))))
              (mx-check "reveal: a visible rail is revealable"
                        (elneo-room-bar-revealable-p) t)
              (mx-check "reveal: expanding a visible rail returns true"
                        (elneo-room-bar-reveal) t)
              (mx-check "reveal: expanding a visible rail requests wide"
                        toggled 'wide)))
          ;; Visible wide: nothing to do.
          (mx-clear-pull)
          (with-current-buffer buf (setq elneo-room-bar--state 'wide))
          (let ((toggled nil))
            (cl-letf (((symbol-function 'elneo-room-bar--window-in-frame)
                       (lambda (&optional _frame) 'bar-window))
                      ((symbol-function 'elneo-room-bar-toggle-state)
                       (lambda (&optional state) (setq toggled (or state 'none)))))
              (mx-check "reveal: a visible wide bar is not revealable"
                        (elneo-room-bar-revealable-p) nil)
              (mx-check "reveal: a visible wide bar is left alone"
                        (elneo-room-bar-reveal) nil)
              (mx-check "reveal: a visible wide bar does not toggle"
                        toggled nil)
              (mx-check "reveal: a visible wide bar does not arm dismissal"
                        (frame-parameter (selected-frame)
                                         'elneo-room-bar-pull)
                        nil))))
      (mx-clear-pull)
      (when (buffer-live-p buf) (kill-buffer buf))))

  ;; ---- Touch command: accumulates per touch, reveals once, delegates
  ;; everything else and resets for the next touch.
  (with-temp-buffer
    (elneo-room-mode)
    (mx-check "binding: room mode handles touchscreen-scroll"
              (key-binding [touchscreen-scroll])
              #'elneo-room--touch-scroll))
  ;; Enablement defaults to Android only.
  (let ((elneo-room-pull-reveal 'auto))
    (cl-letf (((symbol-function 'featurep)
               (lambda (_feature) nil)))
      (mx-check "policy: auto is off on non-Android"
                (elneo-room--pull-reveal-enabled-p) nil))
    (cl-letf (((symbol-function 'featurep)
               (lambda (feature) (eq feature 'android))))
      (mx-check "policy: auto is on on Android"
                (elneo-room--pull-reveal-enabled-p) t)))
  (let ((elneo-room-pull-reveal t))
    (cl-letf (((symbol-function 'featurep)
               (lambda (_feature) nil)))
      (mx-check "policy: desktop opt-in enables the pull"
                (elneo-room--pull-reveal-enabled-p) t)))
  (let ((elneo-room-pull-reveal nil))
    (cl-letf (((symbol-function 'featurep)
               (lambda (feature) (eq feature 'android))))
      (mx-check "policy: explicit nil disables Android too"
                (elneo-room--pull-reveal-enabled-p) nil)))
  (let ((buf (generate-new-buffer " *mx-touch-disabled*"))
        (calls nil))
    (unwind-protect
        (progn
          (switch-to-buffer buf)
          (elneo-room-mode)
          (let ((window (selected-window)))
            (cl-letf (((symbol-function 'elneo-room-bar-revealable-p)
                       (lambda () t))
                      ((symbol-function 'elneo-room-bar-reveal)
                       (lambda (&optional _frame)
                         (push 'reveal calls)))
                      ((symbol-function 'touch-screen-scroll)
                       (lambda (event)
                         (push (list 'scroll (nth 2 event) (nth 3 event))
                               calls))))
              (let ((elneo-room-pull-reveal 'auto)
                    (touch-screen-current-tool
                     (list 7 window (cons 0 0) 'scroll
                           nil 0 0 0 0 (cons 0 0))))
                (cl-letf (((symbol-function 'featurep)
                           (lambda (_feature) nil)))
                  (elneo-room--touch-scroll
                   (list 'touchscreen-scroll window -50 0)))
                (mx-check "policy: a disabled pull scrolls normally"
                          calls '((scroll -50 0)))
                (setq calls nil)
                (let ((elneo-room-pull-reveal t))
                  (elneo-room--touch-scroll
                   (list 'touchscreen-scroll window -50 0)))
                (mx-check "policy: an opted-in desktop pull reveals"
                          calls '(reveal))))))
      (when (buffer-live-p buf) (kill-buffer buf))))
  (let ((buf (generate-new-buffer " *mx-touch-room*"))
        (calls nil))
    (unwind-protect
        (progn
          (switch-to-buffer buf)
          (elneo-room-mode)
          (setq-local elneo-room--pull-state nil)
          (let ((window (selected-window))
                (elneo-room-pull-reveal t)
                (elneo-room-pull-reveal-threshold 40))
            (cl-letf (((symbol-function 'elneo-room-bar-revealable-p)
                       (lambda () t))
                      ((symbol-function 'elneo-room-bar-reveal)
                       (lambda (&optional _frame) (push 'reveal calls)))
                      ((symbol-function 'touch-screen-scroll)
                       (lambda (event)
                         (push (list 'scroll (nth 2 event) (nth 3 event))
                               calls))))
              (let ((tool (list 1 window (cons 0 0) 'scroll
                                nil 0 0 0 0 (cons 0 0))))
                (let ((touch-screen-current-tool tool))
                  (elneo-room--touch-scroll
                   (list 'touchscreen-scroll window -15 2))
                  (mx-check "touch: a short pull does nothing yet"
                            calls nil)
                  (elneo-room--touch-scroll
                   (list 'touchscreen-scroll window -30 1))
                  (mx-check "touch: crossing the threshold reveals the bar"
                            calls '(reveal))
                  (elneo-room--touch-scroll
                   (list 'touchscreen-scroll window -20 0))
                  (mx-check "touch: the rest of the pull is consumed"
                            calls '(reveal))))
              ;; A normal vertical/horizontal gesture delegates.
              (setq calls nil)
              (let ((tool (list 2 window (cons 0 0) 'scroll
                                nil 0 0 0 0 (cons 0 0))))
                (let ((touch-screen-current-tool tool))
                  (elneo-room--touch-scroll
                   (list 'touchscreen-scroll window -5 -15))
                  (mx-check "touch: a vertical drag scrolls normally"
                            calls '((scroll -5 -15)))
                  (mx-check "touch: a delegated drag keeps no pull state"
                            (cdr-safe elneo-room--pull-state) nil)))
              ;; Off the left limit delegates; a vertical scroll on the
              ;; tool also blocks the pull.
              (setq calls nil)
              (let ((tool (list 3 window (cons 0 0) 'scroll
                                nil 0 0 0 0 (cons 0 0))))
                (let ((touch-screen-current-tool tool))
                  (cl-letf (((symbol-function 'window-hscroll)
                             (lambda (&optional _window) 2)))
                    (elneo-room--touch-scroll
                     (list 'touchscreen-scroll window -50 0)))
                  (mx-check "touch: a horizontally scrolled window delegates"
                            calls '((scroll -50 0)))))
              (setq calls nil)
              (let ((tool (list 4 window (cons 0 0) 'scroll
                                nil 0 0 1 0 (cons 0 0))))
                (let ((touch-screen-current-tool tool))
                  (elneo-room--touch-scroll
                   (list 'touchscreen-scroll window -50 0))
                  (mx-check "touch: a vertically scrolled tool does not pull"
                            calls '((scroll -50 0)))))
              ;; A new touch tool resets a finished gesture.
              (setq calls nil)
              (let ((tool (list 5 window (cons 0 0) 'scroll
                                nil 0 0 0 0 (cons 0 0))))
                (let ((touch-screen-current-tool tool))
                  (elneo-room--touch-scroll
                   (list 'touchscreen-scroll window -45 0))
                  (mx-check "touch: a new touch can pull again"
                            calls '(reveal))))
              ;; When the bar is already wide, leave the gesture to scroll.
              (setq calls nil)
              (let ((tool (list 6 window (cons 0 0) 'scroll
                                nil 0 0 0 0 (cons 0 0))))
                (let ((touch-screen-current-tool tool))
                  (cl-letf (((symbol-function 'elneo-room-bar-revealable-p)
                             (lambda () nil)))
                    (elneo-room--touch-scroll
                     (list 'touchscreen-scroll window -45 0)))
                  (mx-check "touch: a wide bar delegates the pull"
                            calls '((scroll -45 0))))))))
      (when (buffer-live-p buf) (kill-buffer buf))))

  ;; ---- Dismissal: the pull-revealed bar reverts after the next input
  ;; in the frame that triggered the pull, but not during the same touch.
  (let* ((frame (selected-frame))
         (buf (generate-new-buffer " *mx-bar-pull*"))
         (deleted nil)
         (bar-window (cl-gensym "bar-window")))
    (unwind-protect
        (progn
          (mx-clear-pull)
          (with-current-buffer buf (setq elneo-room-bar--state 'rail))
          (let ((elneo-room-bar--buffer buf))
            (cl-letf (((symbol-function 'elneo-room-bar--window-in-frame)
                       (lambda (&optional _frame) nil))
                      ((symbol-function 'elneo-room-bar-refresh-full)
                       #'ignore)
                      ((symbol-function 'elneo-room-bar--display-buffer)
                       (lambda (&optional _frame) bar-window))
                      ((symbol-function 'delete-window)
                       (lambda (window) (push window deleted))))
              (mx-check "dismiss: a pull records hidden origin and shape"
                        (progn
                          (elneo-room-bar-reveal frame)
                          (frame-parameter frame 'elneo-room-bar-pull))
                        '(hidden rail))
              (mx-check "dismiss: a pull arms pre-command-hook"
                        (mx-global-hook-p 'pre-command-hook
                                          #'elneo-room-bar--on-pre-command)
                        t)
              (let ((touch-screen-current-tool 'touch-a))
                (elneo-room-bar--on-pre-command))
              (mx-check "dismiss: an active touch does not dismiss"
                        (mx-global-hook-p 'post-command-hook
                                          #'elneo-room-bar--dismiss-after-command)
                        nil)
              (let ((touch-screen-current-tool nil)
                    (this-command 'touch-screen-scroll))
                (elneo-room-bar--on-pre-command))
              (mx-check "dismiss: touch scrolling in the bar does not dismiss"
                        (mx-global-hook-p 'post-command-hook
                                          #'elneo-room-bar--dismiss-after-command)
                        nil)
              (let ((touch-screen-current-tool nil)
                    (this-command 'mwheel-scroll))
                (elneo-room-bar--on-pre-command))
              (mx-check "dismiss: wheel scrolling does not dismiss"
                        (mx-global-hook-p 'post-command-hook
                                          #'elneo-room-bar--dismiss-after-command)
                        nil)
              (let ((touch-screen-current-tool nil)
                    (this-command 'mouse-drag-vertical-line))
                (elneo-room-bar--on-pre-command))
              (mx-check "dismiss: border dragging does not dismiss"
                        (mx-global-hook-p 'post-command-hook
                                          #'elneo-room-bar--dismiss-after-command)
                        nil)
              (let ((touch-screen-current-tool nil)
                    (this-command (lambda () (interactive))))
                (elneo-room-bar--on-pre-command))
              (mx-check "dismiss: transient drag commands do not error or dismiss"
                        (mx-global-hook-p 'post-command-hook
                                          #'elneo-room-bar--dismiss-after-command)
                        nil)
              (let ((touch-screen-current-tool nil)
                    (this-command 'mouse-set-point)
                    (track-mouse 'dragging))
                (elneo-room-bar--on-pre-command))
              (mx-check "dismiss: an active mouse drag does not dismiss"
                        (mx-global-hook-p 'post-command-hook
                                          #'elneo-room-bar--dismiss-after-command)
                        nil)
              (let ((touch-screen-current-tool nil))
                (elneo-room-bar--on-pre-command))
              (mx-check "dismiss: the next input queues dismissal"
                        (mx-global-hook-p 'post-command-hook
                                          #'elneo-room-bar--dismiss-after-command)
                        t)
              (mx-check "dismiss: the bar stays up while the command runs"
                        (with-current-buffer buf elneo-room-bar--state)
                        'wide)
              (cl-letf (((symbol-function 'elneo-room-bar--window-in-frame)
                         (lambda (&optional _frame) bar-window)))
                (elneo-room-bar--dismiss-after-command))
              (mx-check "dismiss: a hidden bar is hidden again"
                        deleted (list bar-window))
              (mx-check "dismiss: a hidden rail comes back rail"
                        (with-current-buffer buf elneo-room-bar--state)
                        'rail)
              (mx-check "dismiss: hidden pull state is cleared"
                        (frame-parameter frame 'elneo-room-bar-pull)
                        nil)
              (mx-check "dismiss: hidden dismissal removes its hooks"
                        (or (mx-global-hook-p
                             'pre-command-hook
                             #'elneo-room-bar--on-pre-command)
                            (mx-global-hook-p
                             'post-command-hook
                             #'elneo-room-bar--dismiss-after-command))
                        nil)))
          (set-frame-parameter frame 'elneo-room-bar-pull nil))
      (mx-clear-pull)
      (when (buffer-live-p buf) (kill-buffer buf))))

  (let* ((frame (selected-frame))
         (buf (generate-new-buffer " *mx-bar-rail-pull*"))
         (toggles nil))
    (unwind-protect
        (progn
          (mx-clear-pull)
          (with-current-buffer buf (setq elneo-room-bar--state 'rail))
          (let ((elneo-room-bar--buffer buf))
            (cl-letf (((symbol-function 'elneo-room-bar--window-in-frame)
                       (lambda (&optional _frame) 'bar-window))
                      ((symbol-function 'elneo-room-bar-toggle-state)
                       (lambda (&optional state)
                         (push (or state 'toggle) toggles)
                         (with-current-buffer buf
                           (setq elneo-room-bar--state
                                 (or state
                                     (if (eq elneo-room-bar--state 'rail)
                                         'wide 'rail)))))))
              (elneo-room-bar-reveal frame)
              (mx-check "dismiss: a rail pull records rail origin"
                        (frame-parameter frame 'elneo-room-bar-pull)
                        '(rail rail))
              (let ((touch-screen-current-tool 'touch-b))
                (elneo-room-bar--on-pre-command))
              (mx-check "dismiss: rail touch keeps the bar"
                        (mx-global-hook-p 'post-command-hook
                                          #'elneo-room-bar--dismiss-after-command)
                        nil)
              (let ((touch-screen-current-tool nil))
                (elneo-room-bar--on-pre-command))
              (elneo-room-bar--dismiss-after-command)
              (mx-check "dismiss: a rail pull folds back to the rail"
                        toggles '(rail wide))
              (mx-check "dismiss: the rail shape is restored"
                        (with-current-buffer buf elneo-room-bar--state)
                        'rail)
              (mx-check "dismiss: rail pull state is cleared"
                        (frame-parameter frame 'elneo-room-bar-pull)
                        nil)
              (mx-check "dismiss: rail dismissal removes its hooks"
                        (or (mx-global-hook-p
                             'pre-command-hook
                             #'elneo-room-bar--on-pre-command)
                            (mx-global-hook-p
                             'post-command-hook
                             #'elneo-room-bar--dismiss-after-command))
                        nil))))
      (mx-clear-pull)
      (when (buffer-live-p buf) (kill-buffer buf))))

  ;; A pull recorded on a frame that was deleted before the next command
  ;; leaves the global hook behind; the next run clears it.
  (mx-clear-pull)
  (add-hook 'pre-command-hook #'elneo-room-bar--on-pre-command)
  (elneo-room-bar--on-pre-command)
  (mx-check "dismiss: a stale pre-command hook removes itself"
            (mx-global-hook-p 'pre-command-hook
                              #'elneo-room-bar--on-pre-command)
            nil)

  (message "touch-pull-test: %d passed, %d failed" pass fail)
  (kill-emacs (if (= fail 0) 0 1)))
