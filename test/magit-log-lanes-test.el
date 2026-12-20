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

(defun magit-log-lanes-test--graph (args)
  "The graph that a log of main with ARGS draws, without the commit hashes and the note of more history."
  (let ((was magit-log-lanes-mode))
    (unwind-protect
        (progn
          (magit-log-lanes-mode 1)
          (with-current-buffer (magit-log-setup-buffer (list "main") args nil)
            (replace-regexp-in-string
             "Type \\+ to show more history" ""
             (replace-regexp-in-string "^[0-9a-f]+ " "" (buffer-substring-no-properties (point-min) (point-max))))))
      (magit-log-lanes-mode (if was 1 -1)))))

(defmacro magit-log-lanes-test--in-repo (&rest body)
  "Run BODY in a new repository with merges of two branches, between other commits on main."
  (declare (indent 0))
  `(let ((default-directory (file-name-as-directory (make-temp-file "magit-log-lanes" t)))
         (magit-log-lanes-test--time 0))
     (magit-log-lanes-test--git "init" "-q" "-b" "main")
     (magit-log-lanes-test--commit "r")
     (magit-log-lanes-test--git "checkout" "-q" "-b" "f")
     (magit-log-lanes-test--commit "f1")
     (magit-log-lanes-test--git "checkout" "-q" "main")
     (magit-log-lanes-test--commit "m1")
     (magit-log-lanes-test--merge "f")
     (magit-log-lanes-test--commit "m2")
     (magit-log-lanes-test--git "checkout" "-q" "-b" "h")
     (magit-log-lanes-test--commit "h1")
     (magit-log-lanes-test--git "checkout" "-q" "main")
     (magit-log-lanes-test--commit "m3")
     (magit-log-lanes-test--merge "h")
     (magit-log-lanes-test--commit "m4")
     ,@body))

(ert-deftest magit-log-lanes-test-hidden-parents ()
  "A log that leaves out commits draws no lane to them, and a commit that no lane leads to keeps off the slot of one
just above that ended."
  (skip-unless (executable-find "git"))
  (magit-log-lanes-test--in-repo
    (should (equal (magit-log-lanes-test--graph (list "--graph" "--no-merges"))
                   (concat "◯ m4\n"
                           "  ◯ h1\n"
                           "╭─╯ ◯ m3\n"
                           "◯───╯ m2\n"
                           "  ◯ f1\n"
                           "╭─╯ ◯ m1\n"
                           "◯───╯ r\n")))
    (should (equal (magit-log-lanes-test--graph (list "--graph" "--grep=^m[0-9]"))
                   (concat "◯ m4\n"
                           "  ◯ m3\n"
                           "  ◯ m2\n"
                           "◯ m1\n")))))

(ert-deftest magit-log-lanes-test-cut-log ()
  "A log cut at its limit draws the lanes to the parents below its last row, as git does."
  (skip-unless (executable-find "git"))
  (magit-log-lanes-test--in-repo
    (should (equal (magit-log-lanes-test--graph (list "--graph" "-n3"))
                   (concat "◯ m4\n"
                           "⏣─╮ Merge branch 'h'\n"
                           "│ ◯ h1\n")))))

(defmacro magit-log-lanes-test--in-new-repo (&rest body)
  "Run BODY in a new repository."
  (declare (indent 0))
  `(let ((default-directory (file-name-as-directory (make-temp-file "magit-log-lanes" t)))
         (magit-log-lanes-test--time 0))
     (magit-log-lanes-test--git "init" "-q" "-b" "main")
     ,@body))

(ert-deftest magit-log-lanes-test-diff-lines-like-lanes ()
  "A line of a diff made of the characters of git's lanes stays."
  (skip-unless (executable-find "git"))
  (magit-log-lanes-test--in-new-repo
    (with-temp-file "doc.md" (insert "a\n//\nb\n"))
    (magit-log-lanes-test--commit "r")
    (magit-log-lanes-test--git "checkout" "-q" "-b" "f")
    (magit-log-lanes-test--commit "f1")
    (magit-log-lanes-test--git "checkout" "-q" "main")
    (with-temp-file "doc.md" (insert "a\n//\nc\n"))
    (magit-log-lanes-test--commit "m1")
    (magit-log-lanes-test--merge "f")
    (should (string-match-p "^ *│ │  //$" (magit-log-lanes-test--graph (list "--graph" "-p"))))))

(ert-deftest magit-log-lanes-test-lane-limit ()
  "A limit of git's lanes, which this graph does not need, leaves it as it is."
  (skip-unless (executable-find "git"))
  (magit-log-lanes-test--in-repo
    (should (equal (magit-log-lanes-test--graph (list "--graph" "--graph-lane-limit=1"))
                   (magit-log-lanes-test--graph (list "--graph"))))))

(ert-deftest magit-log-lanes-test-merge-into-crossed-lane ()
  "A merge's parent that joins a lane that another lane crosses on its row still shows its join."
  (skip-unless (executable-find "git"))
  (magit-log-lanes-test--in-new-repo
    (magit-log-lanes-test--commit "r")
    (magit-log-lanes-test--git "checkout" "-q" "-b" "p2")
    (magit-log-lanes-test--commit "P2")
    (magit-log-lanes-test--git "checkout" "-q" "main")
    (magit-log-lanes-test--commit "P1")
    (magit-log-lanes-test--merge "p2")
    (magit-log-lanes-test--git "branch" "c")
    (magit-log-lanes-test--git "branch" "b" "p2")
    (magit-log-lanes-test--git "checkout" "-q" "c")
    (magit-log-lanes-test--commit "C")
    (magit-log-lanes-test--git "checkout" "-q" "b")
    (magit-log-lanes-test--commit "B")
    (magit-log-lanes-test--git "checkout" "-q" "main")
    (magit-log-lanes-test--commit "A")
    (let ((was magit-log-lanes-mode))
      (unwind-protect
          (progn
            (magit-log-lanes-mode 1)
            (with-current-buffer (magit-log-setup-buffer (list "main" "b" "c") (list "--graph") nil)
              (should (string-search
                       "⏣─┼─┤ Merge branch 'p2'\n"
                       (replace-regexp-in-string
                        "^[0-9a-f]+ " "" (buffer-substring-no-properties (point-min) (point-max)))))))
        (magit-log-lanes-mode (if was 1 -1))))))

(ert-deftest magit-log-lanes-test-range-cut ()
  "A range log cut short draws the lanes to the parents below its last row, as lazygit does, even those that the range
leaves out."
  (skip-unless (executable-find "git"))
  (magit-log-lanes-test--in-new-repo
    (magit-log-lanes-test--commit "r")
    (magit-log-lanes-test--git "checkout" "-q" "-b" "f")
    (magit-log-lanes-test--commit "f1")
    (magit-log-lanes-test--git "checkout" "-q" "main")
    (magit-log-lanes-test--commit "m1")
    (magit-log-lanes-test--git "checkout" "-q" "-b" "g")
    (magit-log-lanes-test--merge "f")
    (magit-log-lanes-test--commit "g1")
    (magit-log-lanes-test--git "checkout" "-q" "main")
    (magit-log-lanes-test--merge "g")
    (let ((was magit-log-lanes-mode))
      (unwind-protect
          (progn
            (magit-log-lanes-mode 1)
            (with-current-buffer (magit-log-setup-buffer (list "f..main") (list "--graph" "-n3") nil)
              ;; The graphs alone
              (should (equal (mapcar (lambda (line)
                                       (replace-regexp-in-string "\\`[0-9a-f]+ \\(.*?\\) [[:alnum:]].*" "\\1" line))
                                     (seq-take (split-string (buffer-substring-no-properties (point-min) (point-max))
                                                             "\n")
                                               3))
                             '("⏣─╮" "│ ◯" "│ ⏣─╮")))))
        (magit-log-lanes-mode (if was 1 -1))))))

;;; magit-log-lanes-test.el ends here
