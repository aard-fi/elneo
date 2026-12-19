;;; bar-swipe-test.el --- touch swipes page the room bar -*- lexical-binding: t; -*-

;; Horizontal swipes on the room bar page through the list: finger left
;; pages down and finger right jumps to the top.  Vertical drags
;; delegate to `touch-screen-scroll'.
;;
;; Run: emacs -Q --batch -L lisp -l test/bar-swipe-test.el

(require 'cl-lib)
(require 'elneo-room-bar)

(let ((pass 0) (fail 0))
  (defun mx-check (label got expected)
    (if (equal got expected)
        (progn (cl-incf pass) (message "ok: %s" label))
      (cl-incf fail)
      (message "FAIL: %s — got %S, expected %S" label got expected)))

  ;; ---- Pure swipe step: dominance, threshold, paging and top.
  (mx-check "swipe: a short leftward drag accumulates"
            (elneo-room-bar--swipe-step nil 20 0 40)
            '((1 20 0) . continue))
  (mx-check "swipe: crossing the left threshold pages down"
            (elneo-room-bar--swipe-step nil 45 2 40)
            '(done . page-down))
  (mx-check "swipe: a long left drag still pages down once"
            (elneo-room-bar--swipe-step nil 150 0 40)
            '(done . page-down))
  (mx-check "swipe: a short rightward drag accumulates"
            (elneo-room-bar--swipe-step nil -20 1 40)
            '((-1 -20 1) . continue))
  (mx-check "swipe: crossing the right threshold jumps to the top"
            (elneo-room-bar--swipe-step nil -45 0 40)
            '(done . top))
  (mx-check "swipe: a single long right drag jumps to the top"
            (elneo-room-bar--swipe-step nil -130 0 40)
            '(done . top))
  (mx-check "swipe: a vertical drag delegates"
            (elneo-room-bar--swipe-step nil -5 -15 40)
            '(delegated . delegate))
  (mx-check "swipe: delegated gestures stay delegated"
            (elneo-room-bar--swipe-step 'delegated 50 0 40)
            '(delegated . delegate))
  (mx-check "swipe: vertical motion cancels a pending swipe"
            (elneo-room-bar--swipe-step '(1 20 0) 0 -30 40)
            '(delegated . delegate))
  (mx-check "swipe: reversing cancels a pending swipe"
            (elneo-room-bar--swipe-step '(1 20 0) -25 0 40)
            '(delegated . delegate))
  (mx-check "swipe: after firing the rest is consumed"
            (elneo-room-bar--swipe-step 'done 50 0 40)
            '(done . consume))

  ;; ---- Mode binding.
  (with-temp-buffer
    (elneo-room-bar-mode)
    (mx-check "binding: bar mode handles touchscreen-scroll"
              (key-binding [touchscreen-scroll])
              #'elneo-room-bar--touch-scroll))

  ;; ---- Handler: paging, top, per-touch reset and delegation.
  (let ((buf (generate-new-buffer " *mx-bar-swipe*"))
        (calls nil))
    (unwind-protect
        (progn
          (switch-to-buffer buf)
          (elneo-room-bar-mode)
          (setq elneo-room-bar--buffer buf
                elneo-room-bar--swipe-state nil)
          (let ((window (selected-window))
                (elneo-room-bar-swipe-threshold 40))
            (cl-letf (((symbol-function 'elneo-room-bar--touch-scroll-default)
                       (lambda (event)
                         (push (list 'scroll (nth 2 event) (nth 3 event))
                               calls)))
                      ((symbol-function 'elneo-room-bar--scroll-page)
                       (lambda (_window)
                         (push '(page down) calls)))
                      ((symbol-function 'elneo-room-bar--scroll-top)
                       (lambda (_window) (push 'top calls))))
              (let ((tool (list 1 window (cons 0 0) 'scroll
                                nil 0 0 0 0 (cons 0 0))))
                (let ((touch-screen-current-tool tool))
                  (elneo-room-bar--touch-scroll
                   (list 'touchscreen-scroll window 20 0))
                  (mx-check "handler: a short swipe does nothing yet"
                            calls nil)
                  (elneo-room-bar--touch-scroll
                   (list 'touchscreen-scroll window 30 1))
                  (mx-check "handler: crossing the threshold pages down"
                            calls '((page down)))
                  (elneo-room-bar--touch-scroll
                   (list 'touchscreen-scroll window 30 0))
                  (mx-check "handler: the rest of the swipe is consumed"
                            calls '((page down)))))
              (setq calls nil)
              (let ((tool (list 2 window (cons 0 0) 'scroll
                                nil 0 0 0 0 (cons 0 0))))
                (let ((touch-screen-current-tool tool))
                  (elneo-room-bar--touch-scroll
                   (list 'touchscreen-scroll window -50 0))
                  (mx-check "handler: swiping right jumps to the top"
                            calls '(top))
                  (elneo-room-bar--touch-scroll
                   (list 'touchscreen-scroll window -90 1))
                  (mx-check "handler: the rest of the right swipe is consumed"
                            calls '(top))))
              (setq calls nil)
              (let ((tool (list 3 window (cons 0 0) 'scroll
                                nil 0 0 0 0 (cons 0 0))))
                (let ((touch-screen-current-tool tool))
                  (elneo-room-bar--touch-scroll
                   (list 'touchscreen-scroll window -150 0))
                  (mx-check "handler: a single long right swipe jumps to top"
                            calls '(top))))
              (setq calls nil)
              (let ((tool (list 4 window (cons 0 0) 'scroll
                                nil 0 0 0 0 (cons 0 0))))
                (let ((touch-screen-current-tool tool))
                  (elneo-room-bar--touch-scroll
                   (list 'touchscreen-scroll window -5 -20))
                  (elneo-room-bar--touch-scroll
                   (list 'touchscreen-scroll window 50 0))
                  (mx-check "handler: a vertical drag stays a normal scroll"
                            calls '((scroll 50 0) (scroll -5 -20))))))))
      (setq elneo-room-bar--swipe-state nil
            elneo-room-bar--buffer nil)
      (when (buffer-live-p buf) (kill-buffer buf))))

  ;; ---- Advice routing: touch scrolls on a bar window find the handler
  ;; even when another buffer or window is selected.
  (let ((buf (generate-new-buffer " *mx-bar-route*"))
        (routed nil) (original nil))
    (unwind-protect
        (progn
          (setq elneo-room-bar--buffer buf)
          (let ((window (selected-window))
                (event (list 'touchscreen-scroll (selected-window) 50 0))
                (fake #'ignore))
            (cl-letf (((symbol-function 'window-buffer)
                       (lambda (_window) buf))
                      ((symbol-function 'elneo-room-bar--touch-scroll)
                       (lambda (ev) (setq routed ev))))
              (elneo-room-bar--touch-scroll-around
               (lambda (ev) (setq original ev)) event)
              (mx-check "routing: a bar window routes to the bar handler"
                        routed event)
              (mx-check "routing: the original handler is not called"
                        original nil))
            (setq routed nil original nil)
            (cl-letf (((symbol-function 'window-buffer)
                       (lambda (_window) (current-buffer))))
              (elneo-room-bar--touch-scroll-around
               (lambda (ev) (setq original ev)) event)
              (mx-check "routing: another window keeps its handler"
                        original event)
              (mx-check "routing: the bar handler is not called"
                        routed nil))
            (setq routed nil original nil)
            (cl-letf (((symbol-function 'window-buffer)
                       (lambda (_window) buf)))
              (let ((elneo-room-bar--in-touch-scroll t))
                (elneo-room-bar--touch-scroll-around
                 (lambda (ev) (setq original ev)) event))
              (mx-check "routing: delegation inside the bar does not recurse"
                        original event)
              (mx-check "routing: the bar handler is not re-entered"
                        routed nil))))
      (setq elneo-room-bar--buffer nil)
      (when (buffer-live-p buf) (kill-buffer buf))))

  (message "results: %d passed, %d failed" pass fail)
  (kill-emacs (if (zerop fail) 0 1)))
