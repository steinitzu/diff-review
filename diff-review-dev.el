;;; diff-review-dev.el --- Reload diff-review in a running Emacs -*- lexical-binding: t; -*-

;; This file is not part of GNU Emacs.

;;; Commentary:

;; `diff-review-reload' loads the package's source again, for hacking on it
;; with reviews open.  A plain `load' leaves three things as they were, and
;; the reload fixes each:
;;
;;   - a `defface' does not replace a face's default spec;
;;   - a `defvar-keymap' does not replace a keymap, so new keys never reach
;;     the modes; the new bindings go into the keymap objects the open
;;     buffers already hold;
;;   - a `defcustom' keeps its value: one still at the old default takes the
;;     new default, one the user set stays.
;;
;; Each file is byte-compiled and its .elc loaded, so the running Emacs
;; runs compiled code.  The .elc files go to
;; `diff-review-dev-compile-directory', never beside the source: there a
;; stale .elc would win every `require', the tests' included.  Called
;; before diff-review loads, `diff-review-dev-use-compiled' puts that
;; directory on `load-path' when its files are newer than the source, so a
;; new Emacs starts from them; otherwise it starts from the source.
;;
;; Open reviews are then redrawn.  A function deleted from the source stays
;; defined until Emacs restarts.  Changes to this file take effect from the
;; reload after the one that loads them.
;;
;; Nothing loads this file, and it loads no part of the package:
;;
;;   (require 'diff-review-dev)
;;   (diff-review-dev-use-compiled)
;;   (require 'diff-review)

;;; Code:

(require 'bytecomp)

(declare-function diff-review--render-all "diff-review")

(defvar diff-review-dev-compile-directory (locate-user-emacs-file "diff-review-elc/")
  "Where the reload puts the compiled files.")

(defconst diff-review-dev--source-directory
  (file-name-directory (or load-file-name buffer-file-name))
  "The checkout, where the source is.")

(defun diff-review-dev--compiled (file)
  "Where FILE's compiled file goes."
  (expand-file-name (concat (file-name-base file) ".elc") diff-review-dev-compile-directory))

(defun diff-review-dev--compile (file)
  "Byte-compile FILE: its .elc, or FILE itself when it does not compile."
  (let* ((dest (diff-review-dev--compiled file))
         (byte-compile-dest-file-function (lambda (_) dest)))
    (make-directory diff-review-dev-compile-directory t)
    (if (eq (byte-compile-file file) t)
        dest
      (delete-file dest)                ; an old one must not pass for this source
      file)))

(defun diff-review-dev-use-compiled ()
  "Load diff-review from its compiled files when they are newer than the source.
Call it before diff-review loads.  Returns non-nil when it did."
  (let ((dir (file-name-as-directory diff-review-dev-compile-directory)))
    (when (and (file-exists-p (expand-file-name "diff-review.elc" dir))
               (seq-every-p
                (lambda (elc)
                  (let ((el (expand-file-name (concat (file-name-base elc) ".el")
                                              diff-review-dev--source-directory)))
                    (and (file-exists-p el) (file-newer-than-file-p elc el))))
                (directory-files dir t "\\.elc\\'")))
      (add-to-list 'load-path (directory-file-name dir))
      t)))

(defun diff-review-dev--files ()
  "The package's source files that are loaded, diff-review.el first."
  (seq-filter #'file-exists-p
              (mapcar (lambda (feature)
                        (expand-file-name (format "%s.el" feature) diff-review-dev--source-directory))
                      (seq-filter #'featurep '(diff-review diff-review-magit)))))

(defun diff-review-dev--symbols (pred)
  "The diff-review symbols satisfying PRED."
  (let (symbols)
    (mapatoms (lambda (sym)
                (when (and (string-prefix-p "diff-review" (symbol-name sym))
                           (funcall pred sym))
                  (push sym symbols))))
    symbols))

(defun diff-review-dev--keymap-p (sym)
  "Whether SYM is a variable holding a keymap."
  (and (boundp sym) (string-suffix-p "-map" (symbol-name sym)) (keymapp (symbol-value sym))))

(defun diff-review-dev--option-p (sym)
  "Whether SYM is an option the user has not set, by Customize or `setopt'.
A `setq' leaves no mark; the reload compares its value with the old default."
  (and (custom-variable-p sym)
       (not (or (get sym 'saved-value) (get sym 'customized-value)
                (get sym 'theme-value) (get sym 'custom-check-value)))))

(defun diff-review-dev--standard (sym)
  "SYM's default value, or `void' when it does not evaluate."
  (condition-case nil (eval (car (get sym 'standard-value)) t) (error 'void)))

;;;###autoload
(defun diff-review-reload ()
  "Compile and load diff-review's source again, and redraw the open reviews.
A file that does not compile is loaded from its source; *Compile-Log*
says why."
  (interactive)
  (let (loaded
        (files (diff-review-dev--files))
        (maps (mapcar (lambda (sym) (cons sym (symbol-value sym)))
                      (diff-review-dev--symbols #'diff-review-dev--keymap-p)))
        (options (mapcar (lambda (sym) (list sym (diff-review-dev--standard sym)))
                         (diff-review-dev--symbols #'diff-review-dev--option-p))))
    (dolist (face (diff-review-dev--symbols #'facep))
      (put face 'face-defface-spec nil))          ; so `defface' sets it again
    (dolist (map maps) (makunbound (car map)))  ; so `defvar-keymap' builds it again
    (unwind-protect
        ;; One at a time: a file compiles against the macros loaded before it.
        (dolist (file files)
          (let ((elc (diff-review-dev--compile file)))
            (load elc nil t t)
            (push (file-name-nondirectory elc) loaded)))
      ;; The new bindings go into the old objects, which buffers and parents hold.
      (pcase-dolist (`(,sym . ,old) maps)
        (when (and (boundp sym) (keymapp (symbol-value sym)))
          (setcdr old (cdr (symbol-value sym))))
        (set sym old)))
    (pcase-dolist (`(,sym ,old) options)
      (let ((new (diff-review-dev--standard sym)))
        (when (and (equal (symbol-value sym) old) (not (equal old new)) (not (eq new 'void)))
          (funcall (or (get sym 'custom-set) #'set-default) sym new))))
    (dolist (buffer (buffer-list))
      (with-current-buffer buffer
        (when (derived-mode-p 'diff-review-mode)
          (diff-review--render-all))))
    (message "Reloaded %s" (mapconcat #'identity (nreverse loaded) ", "))))

(provide 'diff-review-dev)
;;; diff-review-dev.el ends here
