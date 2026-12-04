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
;; Open reviews are then redrawn.  A function deleted from the source stays
;; defined until Emacs restarts.  Changes to this file take effect from the
;; reload after the one that loads them.
;;
;; Nothing loads this file: require it, or let the autoload find it.

;;; Code:

(require 'diff-review)

(defun diff-review-dev--files ()
  "The package's source files that are loaded, diff-review.el first."
  (let ((dir (file-name-directory (locate-library "diff-review.el"))))
    (seq-filter #'file-exists-p
                (mapcar (lambda (feature) (expand-file-name (format "%s.el" feature) dir))
                        (seq-filter #'featurep '(diff-review diff-review-magit))))))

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
  "Load diff-review's source again and redraw the open reviews."
  (interactive)
  (let ((files (diff-review-dev--files))
        (maps (mapcar (lambda (sym) (cons sym (symbol-value sym)))
                      (diff-review-dev--symbols #'diff-review-dev--keymap-p)))
        (options (mapcar (lambda (sym) (list sym (diff-review-dev--standard sym)))
                         (diff-review-dev--symbols #'diff-review-dev--option-p))))
    (dolist (face (diff-review-dev--symbols #'facep))
      (put face 'face-defface-spec nil))          ; so `defface' sets it again
    (dolist (map maps) (makunbound (car map)))  ; so `defvar-keymap' builds it again
    (unwind-protect
        (dolist (file files) (load file nil t t))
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
    (message "Reloaded %s" (mapconcat #'file-name-nondirectory files ", "))))

(provide 'diff-review-dev)
;;; diff-review-dev.el ends here
