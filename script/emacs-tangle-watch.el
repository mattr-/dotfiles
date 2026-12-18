;;; mattr-emacs-tangle-watch.el --- Watch and tangle an Org config -*- lexical-binding: t; -*-

(require 'filenotify)
(require 'org)
(require 'ob-tangle)
(require 'subr-x)

(defconst mattr-tangle-source
  (expand-file-name
   (or (getenv "MATTR_TANGLE_SOURCE")
       "/Users/mattr-/.local/share/chezmoi/home/dot_config/emacs/mattr-.org")))

(defconst mattr-tangle-destination
  (file-name-as-directory
   (expand-file-name
    (or (getenv "MATTR_TANGLE_DESTINATION")
        "~/.config/emacs"))))

(defvar mattr-tangle--watch-descriptor nil
  "Directory watch.  Catches the source being replaced, created, or renamed.")
(defvar mattr-tangle--file-watch-descriptor nil
  "File watch.  Catches in-place writes to the source.")
(defvar mattr-tangle--file-watch-inode nil
  "Inode of the source when the file watch was added.")
(defvar mattr-tangle--timer nil)
(defvar mattr-tangle--last-source-hash nil)

(defun mattr-tangle--log (format-string &rest arguments)
  (message "[%s] %s"
           (format-time-string "%Y-%m-%d %H:%M:%S")
           (apply #'format format-string arguments)))

(defun mattr-tangle--source-hash ()
  "Return a SHA-256 hash of the source file's contents, or nil."
  (when (file-readable-p mattr-tangle-source)
    (with-temp-buffer
      (set-buffer-multibyte nil)
      (insert-file-contents-literally mattr-tangle-source)
      (secure-hash 'sha256 (current-buffer)))))

(defun mattr-tangle--source-inode ()
  (when-let* ((attributes (file-attributes mattr-tangle-source)))
    (file-attribute-inode-number attributes)))

(defun mattr-tangle--remove-file-watch ()
  (when mattr-tangle--file-watch-descriptor
    (ignore-errors
      (file-notify-rm-watch mattr-tangle--file-watch-descriptor))
    (setq mattr-tangle--file-watch-descriptor nil
          mattr-tangle--file-watch-inode nil)))

(defun mattr-tangle--ensure-file-watch ()
  "Watch the current source file, re-adding the watch if it was replaced."
  (let ((inode (mattr-tangle--source-inode)))
    (unless (and mattr-tangle--file-watch-descriptor
                 (file-notify-valid-p mattr-tangle--file-watch-descriptor)
                 inode
                 (equal inode mattr-tangle--file-watch-inode))
      (mattr-tangle--remove-file-watch)
      (when inode
        (condition-case error-data
            (setq mattr-tangle--file-watch-descriptor
                  (file-notify-add-watch mattr-tangle-source
                                         '(change attribute-change)
                                         #'mattr-tangle--file-event)
                  mattr-tangle--file-watch-inode inode)
          (file-notify-error
           (mattr-tangle--log "ERROR: could not watch %s: %s"
                              mattr-tangle-source
                              (error-message-string error-data))))))))

(defun mattr-tangle--source-file-p (file)
  (and (stringp file)
       (string= (expand-file-name file) mattr-tangle-source)))

(defun mattr-tangle--inside-directory-p (file directory)
  (let ((relative (file-relative-name (expand-file-name file)
                                      (file-name-as-directory
                                       (expand-file-name directory)))))
    (and (not (file-name-absolute-p relative))
         (not (string-prefix-p "../" relative))
         (not (string= relative "..")))))

(defun mattr-tangle--install-file (source relative-name)
  (let* ((destination (expand-file-name relative-name
                                        mattr-tangle-destination))
         (destination-directory (file-name-directory destination))
         temporary-file)
    (make-directory destination-directory t)
    (setq temporary-file
          (make-temp-file
           (expand-file-name ".mattr-emacs-tangle-" destination-directory)))
    (unwind-protect
        (progn
          (copy-file source temporary-file t t)
          (set-file-modes temporary-file (or (file-modes source) #o644))
          (rename-file temporary-file destination t)
          (setq temporary-file nil)
          destination)
      (when (and temporary-file (file-exists-p temporary-file))
        (delete-file temporary-file)))))

(defun mattr-tangle-now (&optional force)
  "Tangle the Org config in isolation and atomically install its output.
With FORCE non-nil, tangle even when the source content is unchanged."
  (interactive (list t))
  (let ((source-hash (mattr-tangle--source-hash)))
    (unless source-hash
      (error "Tangle source is not readable: %s" mattr-tangle-source))
    (when (or force
              (not (equal source-hash mattr-tangle--last-source-hash)))
      (let ((work-directory (make-temp-file "mattr-emacs-tangle-" t))
            generated-files
            installed-files)
        (unwind-protect
            (let* ((staged-source
                    (expand-file-name (file-name-nondirectory
                                       mattr-tangle-source)
                                      work-directory))
                   (default-directory work-directory)
                   (org-confirm-babel-evaluate nil))
              (copy-file mattr-tangle-source staged-source t t)
              (mattr-tangle--log "Tangling %s in %s"
                                 mattr-tangle-source work-directory)
              (setq generated-files (org-babel-tangle-file staged-source))
              (unless generated-files
                (error "Tangling did not generate any files"))
              (dolist (generated-file generated-files)
                (let ((absolute-file (expand-file-name generated-file
                                                       work-directory)))
                  (unless (and (file-regular-p absolute-file)
                               (mattr-tangle--inside-directory-p
                                absolute-file work-directory))
                    (error "Refusing generated file outside workspace: %s"
                           absolute-file))
                  (push (mattr-tangle--install-file
                         absolute-file
                         (file-relative-name absolute-file work-directory))
                        installed-files)))
              (setq mattr-tangle--last-source-hash source-hash)
              (mattr-tangle--log "Installed: %s"
                                 (string-join (nreverse installed-files) ", ")))
          (delete-directory work-directory t))))))

(defun mattr-tangle--maybe-tangle ()
  (setq mattr-tangle--timer nil)
  (mattr-tangle--ensure-file-watch)
  (condition-case-unless-debug error-data
      (mattr-tangle-now)
    (error
     (mattr-tangle--log "ERROR: %s" (error-message-string error-data)))))

(defun mattr-tangle--schedule ()
  (when (timerp mattr-tangle--timer)
    (cancel-timer mattr-tangle--timer))
  (setq mattr-tangle--timer
        (run-at-time 0.35 nil #'mattr-tangle--maybe-tangle)))

(defun mattr-tangle--directory-event (event)
  "Handle EVENT from the directory watch.
Only events naming the source file matter; lock and auto-save files
 in the same directory are ignored."
  (when (or (mattr-tangle--source-file-p (nth 2 event))
            (mattr-tangle--source-file-p (nth 3 event)))
    (mattr-tangle--schedule)))

(defun mattr-tangle--file-event (event)
  "Handle EVENT from the file watch."
  (when (memq (nth 1 event) '(deleted renamed stopped))
    ;; The watched inode is gone; the scheduled run re-adds the watch
    ;; once the replacement file exists.
    (mattr-tangle--remove-file-watch))
  (mattr-tangle--schedule))

(defun mattr-tangle-stop ()
  "Stop watching the Org config."
  (interactive)
  (when (timerp mattr-tangle--timer)
    (cancel-timer mattr-tangle--timer)
    (setq mattr-tangle--timer nil))
  (mattr-tangle--remove-file-watch)
  (when mattr-tangle--watch-descriptor
    (file-notify-rm-watch mattr-tangle--watch-descriptor)
    (setq mattr-tangle--watch-descriptor nil))
  (mattr-tangle--log "Watcher stopped"))

(defun mattr-tangle-start ()
  "Start watching the Org config and perform an immediate tangle."
  (interactive)
  (mattr-tangle-stop)
  (setq mattr-tangle--watch-descriptor
        (file-notify-add-watch
         (file-name-directory mattr-tangle-source)
         '(change attribute-change)
         #'mattr-tangle--directory-event))
  (mattr-tangle--ensure-file-watch)
  (mattr-tangle-now t)
  (mattr-tangle--log "Watching %s with %s"
                     mattr-tangle-source file-notify--library))

(if noninteractive
    (mattr-tangle-now t)
  (setq debug-on-error t
        inhibit-startup-screen t
        initial-scratch-message nil)
  (mattr-tangle-start)
  (switch-to-buffer "*Messages*"))

(provide 'mattr-emacs-tangle-watch)
;;; mattr-emacs-tangle-watch.el ends here
