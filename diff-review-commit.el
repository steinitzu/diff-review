;;; diff-review-commit.el --- Commit review files to their notes repository -*- lexical-binding: t; -*-

;; URL: https://github.com/xiaoxinghu/diff-review

;; This file is not part of GNU Emacs.

;;; Commentary:

;; With `diff-review-directory' inside a git repository, a notes
;; repository say, `diff-review-commit-mode' commits there every review
;; file Emacs writes: a while after the last write to it, one commit per
;; review file, whose message is a snapshot of the review, such as
;;
;;   review(backend): feat/traces, 12/75 viewed, 3 comments (1 open), approved
;;
;; Only the review file goes in the commit: whatever else is staged or
;; modified in that repository stays as it was.  Git runs in the
;; background, with the repository's hooks and signing; nothing is
;; pushed.  Reviews under a repository's own git directory, with
;; `diff-review-directory' nil, are never committed.
;;
;;   (diff-review-commit-mode)

;;; Code:

(require 'cl-lib)
(require 'diff-review)
(require 'format-spec)
(require 'subr-x)

(defgroup diff-review-commit nil
  "Commit review files to the repository they are in."
  :group 'diff-review)

(defcustom diff-review-commit-delay 30
  "Seconds after the last write to a repository's reviews before committing them."
  :type 'number)

(defcustom diff-review-commit-message
  "review(%r): %b, %v/%n viewed, %c comments (%o open)%V"
  "The message of a review file's commit, the review as it is then.
A `format-spec' string: %r the reviewed repository, %b the branch or
head revision, %v the files viewed, %n the files, %c the comments, %o
the open ones, %V \", \" and the verdict, or nothing.  Or a function
called with the review file, in its review buffer when there is one,
that returns the message."
  :type '(choice string function))

(defvar diff-review-commit--repos (make-hash-table :test #'equal)
  "Directory to (TOPLEVEL . GIT-DIR) of its work tree, or `none'.")
(defvar diff-review-commit--names (make-hash-table :test #'equal)
  "Review root to the name of its main worktree's folder.")
(defvar diff-review-commit--snapshots (make-hash-table :test #'equal)
  "Review file to its `format-spec' spec when it was last written.")
(defvar diff-review-commit--pending (make-hash-table :test #'equal)
  "Toplevel to the review files written there and not yet queued.")
(defvar diff-review-commit--timers (make-hash-table :test #'equal)
  "Toplevel to the timer that queues its pending files.")
(defvar diff-review-commit--queues (make-hash-table :test #'equal)
  "Toplevel to its queued (FILE . MESSAGE) commits, the next first.")
(defvar diff-review-commit--running (make-hash-table :test #'equal)
  "Toplevel to the git process running there: one at a time, for the index's lock.")
(defvar diff-review-commit--exiting nil
  "Non-nil while Emacs exits: a busy repository is not retried.")

(defconst diff-review-commit--log "*diff-review-commit*"
  "The buffer keeping the git commands run and their output.")

;;;###autoload
(define-minor-mode diff-review-commit-mode
  "Commit the review files Emacs writes to the git repository they are in.
Only with `diff-review-directory' set: a while after the last write,
`diff-review-commit-delay', each review file written goes in a commit
of its own, `diff-review-commit-message'."
  :global t
  :group 'diff-review-commit
  (if diff-review-commit-mode
      (progn
        (add-hook 'diff-review-after-write-functions #'diff-review-commit--written)
        (add-hook 'kill-buffer-hook #'diff-review-commit--killed)
        (add-hook 'kill-emacs-hook #'diff-review-commit-flush))
    (remove-hook 'diff-review-after-write-functions #'diff-review-commit--written)
    (remove-hook 'kill-buffer-hook #'diff-review-commit--killed)
    (remove-hook 'kill-emacs-hook #'diff-review-commit-flush)))

(defun diff-review-commit--repo (file)
  "The (TOPLEVEL . GIT-DIR) of the work tree FILE is in, or nil.
Cached per directory: every write asks."
  (let* ((dir (file-name-directory file))
         (repo (or (gethash dir diff-review-commit--repos)
                   (puthash dir
                            (or (let ((default-directory dir))
                                  ;; Fails in a git directory: review/ is never committed.
                                  (when-let* ((out (diff-review--git-maybe
                                                    "rev-parse" "--show-toplevel"
                                                    "--absolute-git-dir"))
                                              (lines (split-string out "\n" t))
                                              ((= (length lines) 2)))
                                    (cons (file-name-as-directory
                                           (diff-review--git-path (car lines) dir))
                                          (file-name-as-directory
                                           (diff-review--git-path (cadr lines) dir)))))
                                'none)
                            diff-review-commit--repos))))
    (and (consp repo) repo)))

(defun diff-review-commit--review-buffer (file)
  "The live review buffer of FILE, or nil."
  (when-let* ((buffer (find-buffer-visiting file)))
    (with-current-buffer buffer
      (and (derived-mode-p 'diff-review-mode) diff-review--data buffer))))

(defun diff-review-commit--spec ()
  "The `format-spec' spec of the review in the current buffer."
  (let ((verdict (substring-no-properties (diff-review--verdict-text))))
    `((?r . ,(with-memoization (gethash diff-review--root diff-review-commit--names)
               (file-name-nondirectory
                (directory-file-name (or (diff-review--main-worktree diff-review--root)
                                         diff-review--root)))))
      (?b . ,(or diff-review--head-name ""))
      (?v . ,(number-to-string (seq-count #'diff-review--viewed-p diff-review--files)))
      (?n . ,(number-to-string (length diff-review--files)))
      (?c . ,(number-to-string (length diff-review--comments)))
      (?o . ,(number-to-string (diff-review--open-count diff-review--comments)))
      (?V . ,(if (string-empty-p verdict) "" (concat ", " verdict))))))

(defun diff-review-commit--message (file top)
  "The commit message of review FILE in the repository at TOP.
From its review buffer, else as it was when last written, else its name."
  (let ((buffer (diff-review-commit--review-buffer file)))
    (if (functionp diff-review-commit-message)
        (with-current-buffer (or buffer (current-buffer))
          (funcall diff-review-commit-message file))
      (if-let* ((spec (if buffer
                          (with-current-buffer buffer (diff-review-commit--spec))
                        (gethash file diff-review-commit--snapshots))))
          (format-spec diff-review-commit-message spec)
        (format "review: %s" (file-relative-name file top))))))

(defun diff-review-commit--written (file)
  "Note review FILE, just written, for a commit after the delay.
On `diff-review-after-write-functions'."
  (when-let* ((diff-review-directory)
              (top (car (diff-review-commit--repo file))))
    (when-let* ((buffer (diff-review-commit--review-buffer file)))
      ;; A snapshot: the buffer may be gone by commit time.
      (puthash file (with-current-buffer buffer (diff-review-commit--spec))
               diff-review-commit--snapshots))
    (cl-pushnew file (gethash top diff-review-commit--pending) :test #'equal)
    (diff-review-commit--schedule top diff-review-commit-delay)))

(defun diff-review-commit--schedule (top delay)
  "Queue the files pending at TOP after DELAY seconds, the timer restarted."
  (when-let* ((timer (gethash top diff-review-commit--timers)))
    (cancel-timer timer))
  (puthash top (run-at-time delay nil #'diff-review-commit--flush-repo top)
           diff-review-commit--timers))

(defun diff-review-commit--queue (top file)
  "Queue the commit of review FILE at TOP, with the message it has now."
  (puthash top (delete file (gethash top diff-review-commit--pending))
           diff-review-commit--pending)
  (let ((job (cons file (diff-review-commit--message file top))))
    (puthash top (append (gethash top diff-review-commit--queues) (list job))
             diff-review-commit--queues))
  (remhash file diff-review-commit--snapshots))

(defun diff-review-commit--flush-repo (top)
  "Commit the review files pending at TOP now."
  (when-let* ((timer (gethash top diff-review-commit--timers)))
    (cancel-timer timer)
    (remhash top diff-review-commit--timers))
  (dolist (file (reverse (gethash top diff-review-commit--pending)))
    (diff-review-commit--queue top file))
  (diff-review-commit--run top))

(defun diff-review-commit--killed ()
  "Commit the review in the buffer being killed now, if it has a write pending.
On `kill-buffer-hook': its message is taken while the buffer is alive."
  (when-let* (((derived-mode-p 'diff-review-mode))
              (file buffer-file-name))
    (maphash (lambda (top files)
               (when (member file files)
                 (diff-review-commit--queue top file)
                 (diff-review-commit--run top)))
             diff-review-commit--pending)))

(defun diff-review-commit-flush ()
  "Commit every review file pending, and wait for the commits.
On `kill-emacs-hook'."
  (interactive)
  (let ((diff-review-commit--exiting t)
        (deadline (+ (float-time) 30))
        tops)
    (maphash (lambda (top _) (push top tops)) diff-review-commit--pending)
    (mapc #'diff-review-commit--flush-repo tops)
    (while (and (> (hash-table-count diff-review-commit--running) 0)
                (< (float-time) deadline))
      (accept-process-output nil 0.05))))

(defun diff-review-commit--busy-p (gitdir)
  "Whether the repository of GITDIR is in no state for a partial commit now."
  (seq-some (lambda (name) (file-exists-p (expand-file-name name gitdir)))
            '("index.lock" "MERGE_HEAD" "CHERRY_PICK_HEAD" "REVERT_HEAD"
              "rebase-merge" "rebase-apply")))

(defun diff-review-commit--run (top)
  "Start the next commit queued at TOP, unless git runs there already."
  (unless (gethash top diff-review-commit--running)
    (when-let* ((job (car (gethash top diff-review-commit--queues))))
      (puthash top (cdr (gethash top diff-review-commit--queues)) diff-review-commit--queues)
      (if (diff-review-commit--busy-p (cdr (diff-review-commit--repo (car job))))
          (diff-review-commit--retry top job)
        (diff-review-commit--steps top job)))))

(defun diff-review-commit--retry (top job)
  "Put JOB, queued at TOP, back for after the delay: the repository is busy."
  (if diff-review-commit--exiting
      (diff-review-commit--fail job "the repository is busy")
    (cl-pushnew (car job) (gethash top diff-review-commit--pending) :test #'equal)
    (diff-review-commit--schedule top diff-review-commit-delay)
    (diff-review-commit--run top)))

(defun diff-review-commit--fail (job why)
  "Say briefly that JOB failed, for WHY; the log has the rest."
  (message "Review not committed, %s: %s (see %s)"
           why (file-name-nondirectory (car job)) diff-review-commit--log))

(defun diff-review-commit--steps (top job)
  "Commit JOB's file at TOP with its message, when it changed.
Status, add, then commit with the file as the pathspec: that commits it
alone, leaving what else is staged staged."
  (let ((path (file-relative-name (car job) top)))
    (diff-review-commit--git
     top (list "status" "--porcelain" "--" path)
     (lambda (ok out)
       (cond ((not ok) (diff-review-commit--done top job "git status failed"))
             ((string-empty-p out) (diff-review-commit--done top job))
             (t (diff-review-commit--git
                 top (list "add" "--" path)
                 (lambda (ok out)
                   (if (not ok)
                       (diff-review-commit--done top job "git add failed" out)
                     (diff-review-commit--git
                      top (list "commit" "-q" "-m" (cdr job) "--" path)
                      (lambda (ok out)
                        (diff-review-commit--done
                         top job (and (not ok) "git commit failed") out))))))))))))

(defun diff-review-commit--done (top job &optional failure out)
  "End JOB at TOP, FAILURE saying why it failed, with git's OUT; run the next."
  (remhash top diff-review-commit--running)
  (cond ((null failure))
        ;; Someone else's commit, or a merge or rebase begun meanwhile.
        ((and out (string-match-p "index\\.lock\\|during a merge\\|partial commit" out))
         (diff-review-commit--retry top job))
        (t (diff-review-commit--fail job failure)))
  (diff-review-commit--run top))

(defun diff-review-commit--git (top args then)
  "Run git with ARGS at TOP in the background; call THEN with success and output."
  (let* ((default-directory top)
         (output (generate-new-buffer " *diff-review-commit-git*"))
         (process
          (make-process
           :name "diff-review-commit" :buffer output :command (cons "git" args)
           :connection-type 'pipe :noquery t :file-handler t
           :sentinel
           (lambda (process _event)
             (unless (process-live-p process)
               (let ((ok (and (eq (process-status process) 'exit)
                              (zerop (process-exit-status process))))
                     (out (with-current-buffer output (buffer-string))))
                 (kill-buffer output)
                 (with-current-buffer (get-buffer-create diff-review-commit--log)
                   (goto-char (point-max))
                   (insert (format "%s $ git %s\n%s" top (string-join args " ") out)
                           (if ok "" (format "[exit %s]\n" (process-exit-status process)))))
                 (funcall then ok (string-trim out))))))))
    (puthash top process diff-review-commit--running)))

(provide 'diff-review-commit)
;;; diff-review-commit.el ends here
