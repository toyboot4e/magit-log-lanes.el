;;; magit-log-lanes-test.el --- Tests of magit-log-lanes -*- lexical-binding: t -*-

;;; Code:

(require 'ert)
(require 'magit-log-lanes)

(defvar magit-log-lanes-test--time 0
  "Seconds after the first commit of the next commit, so that the commits keep their order.")

(defun magit-log-lanes-test--git (&rest args)
  "Run git with ARGS in `default-directory', with a configuration of its own."
  (let ((process-environment
         (append (list "GIT_CONFIG_GLOBAL=/dev/null" "GIT_CONFIG_NOSYSTEM=1"
                       (format "GIT_AUTHOR_DATE=@%d +0000" (+ 1700000000 magit-log-lanes-test--time))
                       (format "GIT_COMMITTER_DATE=@%d +0000" (+ 1700000000 magit-log-lanes-test--time)))
                 process-environment)))
    (unless (eq 0 (apply #'call-process "git" nil nil nil "-c" "user.name=t" "-c" "user.email=t@t" args))
      (error "git %S failed" args))))

(defun magit-log-lanes-test--commit (message)
  "Commit a new file with MESSAGE."
  (setq magit-log-lanes-test--time (1+ magit-log-lanes-test--time))
  (with-temp-file (expand-file-name (format "%d" magit-log-lanes-test--time)) (insert message))
  (magit-log-lanes-test--git "add" "-A")
  (magit-log-lanes-test--git "commit" "-q" "-m" message))

(defun magit-log-lanes-test--merge (branch)
  "Merge BRANCH with a merge commit."
  (setq magit-log-lanes-test--time (1+ magit-log-lanes-test--time))
  (magit-log-lanes-test--git "merge" "-q" "--no-ff" "-m" (format "Merge branch '%s'" branch) branch))

(ert-deftest magit-log-lanes-test-graph ()
  "Two branches merged into main draw as lazygit draws them."
  (skip-unless (executable-find "git"))
  (let ((default-directory (file-name-as-directory (make-temp-file "magit-log-lanes" t)))
        (magit-log-lanes-test--time 0))
    (magit-log-lanes-test--git "init" "-q" "-b" "main")
    (magit-log-lanes-test--commit "Initial commit")
    (magit-log-lanes-test--commit "Add parser")
    (magit-log-lanes-test--git "checkout" "-q" "-b" "feature")
    (magit-log-lanes-test--commit "Draft the lexer")
    (magit-log-lanes-test--git "checkout" "-q" "main")
    (magit-log-lanes-test--commit "Fix the README")
    (magit-log-lanes-test--git "checkout" "-q" "-b" "hotfix")
    (magit-log-lanes-test--commit "Handle empty input")
    (magit-log-lanes-test--git "checkout" "-q" "feature")
    (magit-log-lanes-test--commit "Finish the lexer")
    (magit-log-lanes-test--git "checkout" "-q" "main")
    (magit-log-lanes-test--merge "hotfix")
    (magit-log-lanes-test--merge "feature")
    (magit-log-lanes-test--commit "Release 1.0")
    (let ((was magit-log-lanes-mode))
      (unwind-protect
          (progn
            (magit-log-lanes-mode 1)
            (with-current-buffer (magit-log-setup-buffer (list "main") (list "--graph") nil)
              (should (equal (replace-regexp-in-string
                              "^[0-9a-f]+ " "" (buffer-substring-no-properties (point-min) (point-max)))
                             (concat "◯ Release 1.0\n"
                                     "⏣─╮ Merge branch 'feature'\n"
                                     "│ ◯ Finish the lexer\n"
                                     "│ ◯ Draft the lexer\n"
                                     "⏣─┼─╮ Merge branch 'hotfix'\n"
                                     "│ │ ◯ Handle empty input\n"
                                     "◯─┼─╯ Fix the README\n"
                                     "◯─╯ Add parser\n"
                                     "◯ Initial commit\n")))))
        (magit-log-lanes-mode (if was 1 -1))))))

;;; magit-log-lanes-test.el ends here
