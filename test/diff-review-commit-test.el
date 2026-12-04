;;; diff-review-commit-test.el --- Tests for diff-review-commit  -*- lexical-binding: t; -*-

;;; Commentary:

;; Loaded after diff-review-test.el, whose repositories these use.  The
;; notes repository is a folder beside the reviewed one, so it goes with it.

;;; Code:

(require 'ert)
(require 'diff-review-commit)

(defmacro diff-review-commit-test--with-notes (&rest body)
  "Run BODY in a fresh repository whose reviews go in a notes repository.
`notes' is the notes repository, with a commit, a staged file and a
modified one; `feature' a worktree with a commit on feat/x."
  (declare (indent 0))
  `(diff-review-test--with-repo
     (let* ((feature (diff-review-test--worktree repo "wt" "-b" "feat/x"))
            (diff-review-directory (diff-review-test--notes repo))
            (notes (file-name-directory (directory-file-name (diff-review--directory repo))))
            (diff-review-commit-delay 1000))
       (diff-review-test--commit-in feature "a.txt" "x\n" "feature one")
       (let ((default-directory notes))
         (make-directory notes t)
         (diff-review-test--git "init" "-q" "-b" "main")
         (diff-review-test--git "config" "user.name" "t")
         (diff-review-test--git "config" "user.email" "t@t")
         (diff-review-test--git "config" "commit.gpgsign" "false")
         (diff-review-test--write "modified.txt" "1\n")
         (diff-review-test--git "add" ".")
         (diff-review-test--git "commit" "-q" "-m" "notes")
         (diff-review-test--write "modified.txt" "2\n")
         (diff-review-test--write "staged.txt" "s\n")
         (diff-review-test--git "add" "staged.txt"))
       (dolist (table (list diff-review-commit--repos diff-review-commit--snapshots
                            diff-review-commit--pending diff-review-commit--timers
                            diff-review-commit--queues diff-review-commit--running))
         (clrhash table))
       (diff-review-commit-mode 1)
       (unwind-protect
           (progn ,@body)
         (diff-review-commit-mode -1)
         (maphash (lambda (_ timer) (cancel-timer timer)) diff-review-commit--timers)))))

(defun diff-review-commit-test--out (dir &rest args)
  "Git's output for ARGS in DIR."
  (let ((default-directory dir))
    (with-temp-buffer
      (apply #'call-process "git" nil t nil args)
      (string-trim (buffer-string)))))

(defun diff-review-commit-test--log (notes)
  "The subjects of the commits in NOTES, the latest first."
  (split-string (diff-review-commit-test--out notes "log" "--format=%s") "\n" t))

(defun diff-review-commit-test--wait ()
  "Wait for the git processes started to end."
  (while (> (hash-table-count diff-review-commit--running) 0)
    (accept-process-output nil 0.05)))

(defun diff-review-commit-test--open (repo)
  "Open the review of feat/x from REPO, the notes' file."
  (delete-other-windows)
  (let ((default-directory repo)) (diff-review-branch "feat/x")))

(ert-deftest diff-review-commit-test-snapshot ()
  "Several writes make one commit, of the review file alone, with the review
as it is; nothing changed makes none."
  (diff-review-commit-test--with-notes
    (diff-review-commit-test--open repo)
    (let ((name (file-name-nondirectory (directory-file-name repo)))
          (file (file-relative-name buffer-file-name notes)))
      (should (string-suffix-p "/feat/x.json" file))
      (diff-review--set-viewed (diff-review--file 0) t)
      (diff-review--add-comment nil nil nil "a thought")
      (diff-review--set-verdict "approved")
      (should (equal (gethash notes diff-review-commit--pending) (list buffer-file-name)))
      (diff-review-commit-flush)
      (should (equal (diff-review-commit-test--log notes)
                     (list (format "review(%s): feat/x, 1/1 viewed, 1 comments (1 open), approved"
                                   name)
                           "notes")))
      (should (equal (diff-review-commit-test--out notes "show" "--name-only" "--format=" "HEAD")
                     file))
      ;; What else was staged or modified is as it was.
      (should (equal (diff-review-commit-test--out notes "diff" "--cached" "--name-only")
                     "staged.txt"))
      (should (equal (diff-review-commit-test--out notes "diff" "--name-only") "modified.txt"))
      ;; Written again, the same: no commit.
      (diff-review--set-viewed (diff-review--file 0) t)
      (diff-review-commit-flush)
      (should (= (length (diff-review-commit-test--log notes)) 2)))))

(ert-deftest diff-review-commit-test-kill ()
  "Killing the review commits its pending write, with its message then;
the delay commits it otherwise."
  (diff-review-commit-test--with-notes
    (diff-review-commit-test--open repo)
    (diff-review--set-viewed (diff-review--file 0) t)
    (kill-buffer)
    (diff-review-commit-test--wait)
    (should (string-match-p ": feat/x, 1/1 viewed, 0 comments (0 open)\\'"
                            (car (diff-review-commit-test--log notes))))
    (diff-review-commit-test--open repo)
    (let ((diff-review-commit-delay 0))
      (diff-review--set-viewed (diff-review--file 0) nil))
    (while (gethash notes diff-review-commit--timers)
      (accept-process-output nil 0.05))
    (diff-review-commit-test--wait)
    (should (string-match-p ": feat/x, 0/1 viewed"
                            (car (diff-review-commit-test--log notes))))
    (should (= (length (diff-review-commit-test--log notes)) 3))))

(ert-deftest diff-review-commit-test-busy ()
  "A repository with its index locked is retried after the delay."
  (diff-review-commit-test--with-notes
    (diff-review-commit-test--open repo)
    (let ((lock (expand-file-name ".git/index.lock" notes)))
      (diff-review-test--write lock "")
      (diff-review--set-viewed (diff-review--file 0) t)
      (diff-review-commit--flush-repo notes)
      (diff-review-commit-test--wait)
      (should (= (length (diff-review-commit-test--log notes)) 1))
      (should (equal (gethash notes diff-review-commit--pending) (list buffer-file-name)))
      (should (gethash notes diff-review-commit--timers))
      (delete-file lock)
      (diff-review-commit-flush)
      (should (= (length (diff-review-commit-test--log notes)) 2)))))

(ert-deftest diff-review-commit-test-not-committed ()
  "No review directory, or one in no repository: nothing is pending."
  (diff-review-commit-test--with-notes
    (let ((diff-review-directory nil))
      (diff-review-commit-test--open repo)
      (should (string-search "/.git/review/" buffer-file-name))
      (diff-review--set-viewed (diff-review--file 0) t)
      (kill-buffer))
    (cl-letf (((symbol-function 'y-or-n-p) #'ignore)
              (diff-review-directory (concat (file-name-nondirectory (directory-file-name repo))
                                         "-plain/reviews")))
      (diff-review-commit-test--open repo)
      (should-not (diff-review-commit--repo buffer-file-name))
      (diff-review--set-viewed (diff-review--file 0) t)
      (kill-buffer))
    (should (= (hash-table-count diff-review-commit--pending) 0))))

(provide 'diff-review-commit-test)
;;; diff-review-commit-test.el ends here
