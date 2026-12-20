;;; media-open-test.el --- external open dispatch -*- lexical-binding: t; -*-

;; `elneo-open-file-default' is the default for
;; `elneo-open-file-function': on Android it keeps what Emacs shows
;; well — text files and pictures it can decode — and sends the rest
;; to whichever app claims the type: the gallery or media player for
;; media, whatever handles a format we have no business rendering as
;; text.  The port's Java side rewrites the file URI into a content://
;; document URI, so the other app gets a read grant instead of a path
;; only Emacs can reach.  Desktop Emacs keeps visiting every file
;; (ready-player-mode, image-mode).  These tests pin the dispatch, the
;; URI shape, the text/binary split and the error report; the
;; on-device half is a manual pass (see docs/android-plan.org).
;;
;; `featurep' reads the C-level feature list, so a `let' binding of
;; `features' does not fool it — the Android cases stub `featurep'
;; instead.
;;
;; Run: emacs -Q --batch -L lisp -l test/media-open-test.el

(require 'elneo-room)

(defmacro mx-with-android (&rest body)
  "Run BODY as if on the Android port."
  `(cl-letf (((symbol-function 'featurep)
               (lambda (feature) (eq feature 'android))))
     ,@body))

(let ((pass 0) (fail 0))
  (defun mx-check (label got expected)
    (if (equal got expected)
        (progn (cl-incf pass) (message "ok: %s" label))
      (cl-incf fail)
      (message "FAIL: %s — got %S, expected %S" label got expected)))

  (mx-check "default: the custom variable defaults to the dispatcher"
            elneo-open-file-function
            'elneo-open-file-default)

  ;; ---- Download names carry an extension even when the event has no
  ;; file name.  Android's content provider derives the MIME type from
  ;; the cache file's name; an extensionless file comes out as
  ;; application/octet-stream, so the picker offers document browsers
  ;; instead of the gallery or a video player.
  (mx-check "name: an existing extension is kept"
            (elneo-room--media-file-name
             "clip.mp4" '((mimetype . "video/mp4")))
            "clip.mp4")
  (mx-check "name: a nameless video gets its mimetype extension"
            (elneo-room--media-file-name
             nil '((mimetype . "video/mp4")))
            "media.mp4")
  (mx-check "name: a generic media name gets its extension"
            (elneo-room--media-file-name
             "media" '((mimetype . "video/webm")))
            "media.webm")
  (mx-check "name: voice notes get an audio extension"
            (elneo-room--media-file-name
             "voice" '((mimetype . "audio/ogg")))
            "voice.ogg")
  (mx-check "name: an empty name still becomes a file name"
            (elneo-room--media-file-name
             "" '((mimetype . "video/mp4")))
            "media.mp4")
  (mx-check "name: mime parameters do not hide the extension"
            (elneo-room--media-file-name
             nil '((mimetype . "video/mp4; codecs=avc1")))
            "media.mp4")
  (mx-check "name: an unknown type adds no bogus extension"
            (elneo-room--media-file-name
             nil '((mimetype . "application/octet-stream")))
            "media")

  ;; ---- A nameless video opened from the room passes an
  ;; extension-bearing name to the download.
  (let ((calls nil))
    (with-temp-buffer
      (setq-local elneo-room--profile "main")
      (insert (propertize "[video]"
                          'elneo-room-media t
                          'elneo-room-media-data
                          '((source . ((url . "mxc://hs/v1")))
                            (mimetype . "video/mp4"))
                          'elneo-room-media-name nil
                          'elneo-room-event-id "$v1"))
      (goto-char (point-min))
      (cl-letf (((symbol-function 'elneo-download-media)
                 (lambda (&rest args) (setq calls args)))
                ((symbol-function 'message) #'ignore))
        (elneo-room-open-media-at-point)))
    (mx-check "open: a nameless video downloads as media.mp4"
              (nth 4 calls) "media.mp4"))

  ;; ---- Sample files, since the text/binary split is Emacs's own
  ;; coding detection over real bytes.
  (let* ((dir (make-temp-file "elneo-open" t))
         (text (expand-file-name "notizen.txt" dir))
         (picture (expand-file-name "bild.png" dir))
         (video (expand-file-name "clip.mp4" dir))
         (pdf (expand-file-name "scan.pdf" dir)))
    (unwind-protect
        (progn
          (write-region "Erste Zeile\nZweite Zeile\n" nil text nil 'silent)
          (write-region "\211PNG\r\n\032\n\0\0\0\rIHDR\0\0\0\1"
                        nil picture nil 'silent)
          (write-region "\0\0\0\030ftypisom\0\0\2\0" nil video nil 'silent)
          (write-region "%PDF-1.7\n1 0 obj\n<< /Type /Catalog >>\nendobj\n"
                        nil pdf nil 'silent)

          ;; ---- Desktop: visit any file in Emacs.
          (let ((calls nil))
            (cl-letf (((symbol-function 'featurep) (lambda (_f) nil))
                      ((symbol-function 'find-file)
                       (lambda (path) (push (list 'find-file path) calls)))
                      ((symbol-function 'android-browse-url)
                       (lambda (url &optional send) (push (list url send) calls))))
              (elneo-open-file-default video))
            (mx-check "desktop: find-file gets the downloaded path"
                      calls (list (list 'find-file video))))

          ;; ---- Android: text stays in Emacs.
          (let ((calls nil))
            (mx-with-android
             (cl-letf (((symbol-function 'find-file)
                        (lambda (path) (push (list 'find-file path) calls)))
                       ((symbol-function 'android-browse-url)
                        (lambda (url &optional _send)
                          (push (list 'android url) calls))))
               (elneo-open-file-default text)))
            (mx-check "android: a text file opens in Emacs"
                      calls (list (list 'find-file text))))

          ;; ---- Android: a picture this Emacs decodes stays in Emacs
          ;; too — image-mode is the viewer.
          (let ((calls nil))
            (mx-with-android
             (cl-letf (((symbol-function 'display-images-p) (lambda () t))
                       ((symbol-function 'image-type-from-file-header)
                        (lambda (_path) 'png))
                       ((symbol-function 'find-file)
                        (lambda (path) (push (list 'find-file path) calls)))
                       ((symbol-function 'android-browse-url)
                        (lambda (url &optional _send)
                          (push (list 'android url) calls))))
               (elneo-open-file-default picture)))
            (mx-check "android: a displayable picture opens in Emacs"
                      calls (list (list 'find-file picture))))

          ;; ---- Android: video goes out as an ACTION_VIEW (SEND nil)
          ;; of a file:// URI built from the expanded path.
          (let ((calls nil))
            (mx-with-android
             (cl-letf (((symbol-function 'android-browse-url)
                        (lambda (url &optional send)
                          (push (list url send) calls)))
                       ((symbol-function 'find-file)
                        (lambda (_path) (error "find-file must not run"))))
               (elneo-open-file-default video)))
            (mx-check "android: a video turns into a file:// ACTION_VIEW"
                      calls
                      (list (list (concat "file://" video) nil))))

          ;; ---- Android: a PDF reads as ASCII yet is no text file.
          ;; Stock Emacs maps it to `doc-view-mode-maybe', which needs
          ;; Ghostscript the phone lacks — so it goes out.
          (let ((calls nil))
            (mx-with-android
             (cl-letf (((symbol-function 'android-browse-url)
                        (lambda (url &optional send)
                          (push (list url send) calls)))
                       ((symbol-function 'find-file)
                        (lambda (_path) (error "find-file must not run"))))
               (elneo-open-file-default pdf)))
            (mx-check "android: a PDF without a viewer mode goes out"
                      calls (list (list (concat "file://" pdf) nil))))

          ;; ---- Android: pdf-tools registers `pdf-view-mode' for
          ;; .pdf.  A mode the user installed is trusted, so the PDF
          ;; stays inside this time.
          (let ((calls nil))
            (mx-with-android
             (let ((auto-mode-alist
                    (cons '("\\.[pP][dD][fF]\\'" . pdf-view-mode)
                          auto-mode-alist)))
               (cl-letf (((symbol-function 'pdf-view-mode) #'ignore)
                         ((symbol-function 'find-file)
                          (lambda (path) (push (list 'find-file path) calls)))
                         ((symbol-function 'android-browse-url)
                          (lambda (url &optional _send)
                            (push (list 'android url) calls))))
                 (elneo-open-file-default pdf))))
            (mx-check "android: pdf-tools keeps PDFs in Emacs"
                      calls (list (list 'find-file pdf))))

          ;; ---- Android: a picture this Emacs cannot decode stays a
          ;; binary — image-mode would show it as bytes, so it goes
          ;; out to the gallery.
          (let ((calls nil))
            (mx-with-android
             (cl-letf (((symbol-function 'display-images-p) (lambda () t))
                       ((symbol-function 'image-type-from-file-header)
                        (lambda (_path) nil))
                       ((symbol-function 'find-file)
                        (lambda (_path) (error "find-file must not run")))
                       ((symbol-function 'android-browse-url)
                        (lambda (url &optional send)
                          (push (list url send) calls))))
               (elneo-open-file-default picture)))
            (mx-check "android: an undecodable picture goes out"
                      calls (list (list (concat "file://" picture) nil))))

          ;; ---- Android without an app for the type: report, do not
          ;; crash and do not fall back to a buffer of bytes.
          (let ((message-text nil)
                (opened nil))
            (mx-with-android
             (cl-letf (((symbol-function 'android-browse-url)
                        (lambda (&rest _)
                          (error "No Activity found to handle file")))
                       ((symbol-function 'find-file)
                        (lambda (path) (push path opened)))
                       ((symbol-function 'message)
                        (lambda (fmt &rest args)
                          (setq message-text (apply #'format fmt args)))))
               (elneo-open-file-default video)))
            (mx-check "android: an unopenable file says so by name"
                      (and message-text
                           (string-match-p
                            "no application can open clip\\.mp4\\|No Activity"
                            message-text)
                           t)
                      t)
            (mx-check "android: an unopenable file opens nothing else"
                      opened nil)))
      (delete-directory dir t)))

  (message "media-open-test: %d passed, %d failed" pass fail)
  (kill-emacs (if (= fail 0) 0 1)))
