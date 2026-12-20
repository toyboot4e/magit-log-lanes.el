;;; magit-log-lanes.el --- Draw Magit's log graph as lazygit does -*- lexical-binding: t -*-

;; Author: toyboot4e
;; SPDX-License-Identifier: CC0-1.0
;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1") (magit "4.0"))
;; Keywords: vc, tools
;; URL: https://github.com/toyboot4e/dotfiles

;;; Commentary:

;; `magit-log-lanes-mode' draws the graph of Magit's logs with Unicode, as lazygit does, with commits as
;; `magit-log-lanes-node', merges as `magit-log-lanes-merge', and lanes that bend with box-drawing characters. The graph
;; is laid out from the parents of each commit rather than taken from git, whose rows that only shift lanes go.

;;; Code:

(require 'cl-lib)
(require 'magit-log)

(defgroup magit-log-lanes nil
  "Draw Magit's log graph as lazygit does."
  :group 'magit-extensions)

(defcustom magit-log-lanes-node "◯"
  "The glyph of a commit."
  :type 'string)

(defcustom magit-log-lanes-merge "⏣"
  "The glyph of a merge."
  :type 'string)

;; Box-drawing glyph by the sides a cell connects, up 1, down 2, left 4 and right 8
(defconst magit-log-lanes--graph-box " │││─╯╮┤─╰╭├─┴┬┼")

;; While a graph log is inserted, a plist of how, and nil once its output is redrawn
(defvar magit-log-lanes--graph nil)

(defconst magit-log-lanes--filter-regexp
  (concat "\\`\\(?:--\\(?:no-merges\\|merges\\|grep\\|author\\|committer\\|since\\|after\\|until\\|before"
          "\\|min-parents\\|max-parents\\)\\|-[SG]\\)")
  "Arguments of git log that leave out commits whose children it shows.")

(defun magit-log-lanes--how (args)
  "How to draw the graph of a log of ARGS, as a plist.
:first-parent says that it follows only the first parent of each merge, :filtered that it leaves out commits whose
children it shows, and :limit how many commits it shows at most."
  (list :first-parent (and (member "--first-parent" args) t)
        :filtered (and (seq-find (lambda (arg) (string-match-p magit-log-lanes--filter-regexp arg)) args) t)
        :limit (seq-some (lambda (arg)
                           (and (string-match "\\`\\(?:-n\\|--max-count=\\)\\([0-9]+\\)\\'" arg)
                                (string-to-number (match-string 1 arg))))
                         args)))

(defun magit-log-lanes--insert-log (fn keep-error revs &optional args files)
  "Call FN with KEEP-ERROR, REVS, ARGS and FILES, asking git for parents when ARGS draw a graph."
  (if (and (member "--graph" args) (not (member "--reverse" args)))
      ;; Git marks the commits past its lane limit with rows that this graph does not parse, nor needs
      (let ((args (seq-remove (lambda (arg) (string-prefix-p "--graph-lane-limit=" arg)) args))
            (magit-log-heading-format
             (string-replace "--format=" "--format=%%x1e%%H %%P%%x1e" magit-log-heading-format))
            (magit-log-lanes--graph (magit-log-lanes--how args)))
        (funcall fn keep-error revs args files))
    (funcall fn keep-error revs args files)))

(defun magit-log-lanes--graph-string (bits &optional node glyph)
  "The graph of a row from BITS, the sides each cell connects, with GLYPH at slot NODE."
  (let ((chars (make-vector (length bits) nil)))
    (dotimes (col (length bits))
      (aset chars col (aref magit-log-lanes--graph-box (aref bits col))))
    (when node
      (aset chars (* 2 node) (string-to-char glyph)))
    (string-trim-right (concat chars) " +")))

(defun magit-log-lanes--shown (limit filtered)
  "The commits that the log after point shows, as a hash table, or nil when every parent counts.
A parent that the log leaves out gets no lane, as it will not come.  A log cut at LIMIT shows the parents below its
last row, whose lanes run off its bottom as lazygit draws them, even those that a range leaves out, unless FILTERED says
that it leaves out commits too."
  (let ((shown (make-hash-table :test #'equal)))
    (save-excursion
      (while (re-search-forward "\x1e\\([0-9a-f]+\\) " nil t)
        (puthash (match-string-no-properties 1) t shown)))
    (unless (and limit (not filtered) (>= (hash-table-count shown) limit))
      shown)))

(defun magit-log-lanes--draw-graph (how)
  "Replace git's graph after point with one laid out from parents, as lazygit does.
HOW is a plist of how, as `magit-log-lanes--how' makes it.  Git's rows that only shift lanes go, and each remaining
graph becomes spaces, which the washer's regexps match, with its glyphs in the `magit-log-lanes' property."
  (let ((first-parent (plist-get how :first-parent))
        (shown (magit-log-lanes--shown (plist-get how :limit) (plist-get how :filtered)))
        (pipes nil)                   ; Lanes leaving the last row, as (slot . hash), by slot
        (ended nil)                   ; The slot of the last row's commit, when no lane left it
        (lanes "")                    ; Their graph on a row without a commit
        (width 0)                     ; The width of git's graph, to which it pads each row of a commit
        rows)
    (while (not (eobp))
      (cond
       ((looking-at "\\([-_/|\\*o<>. ]*\\)\x1e\\([0-9a-f]+\\) ?\\([0-9a-f ]*\\)\x1e")
        (let* ((bol (point))
               (len (setq width (- (match-end 1) bol)))
               (seg (list (match-end 1) (match-end 0)))
               (run (match-string-no-properties 1))
               (hash (match-string-no-properties 2))
               (parents (split-string (match-string-no-properties 3) " " t))
               ;; `--left-right' marks the node with its side
               (side (cond ((string-search "<" run) "<") ((string-search ">" run) ">")))
               (parents (if first-parent (seq-take parents 1) parents))
               (parents (if shown (seq-filter (lambda (parent) (gethash parent shown)) parents) parents))
               ;; A commit that no lane leads to keeps off the slot of one just above whose lane ended, which would
               ;; pass for its child
               (pos (or (car (rassoc hash pipes))
                        (let ((free (if pipes (1+ (car (car (last pipes)))) 0)))
                          (if (eql free ended) (1+ free) free))))
               (ends (cl-loop for (slot . h) in pipes
                              when (and (equal h hash) (/= slot pos)) collect slot))
               (continuing (seq-remove (lambda (p) (equal (cdr p) hash)) pipes))
               (n (+ 2 (length parents) (max pos (if pipes (car (car (last pipes))) 0))))
               (bits (make-vector (* 2 n) 0))
               ;; Slots that a horizontal line crosses, or that a lane leaves the row on
               (blocked (make-bool-vector n nil))
               (taken (make-bool-vector n nil))
               ;; Lanes that a parent joins on this row, which stay put
               (pinned nil)
               next)
          (cl-labels ((add (slot b) (aset bits (* 2 slot) (logior (aref bits (* 2 slot)) b)))
                      (span (a b)
                        (let ((lo (min a b)) (hi (max a b)))
                          (add lo 8)
                          (cl-loop for col from (1+ (* 2 lo)) below (* 2 hi)
                                   do (aset bits col (logior (aref bits col) 12)))
                          (add hi 4)
                          (cl-loop for i from lo to hi do (aset blocked i t)))))
            (apply #'delete-region seg)
            (aset blocked pos t)
            (aset taken pos t)
            (dolist (slot ends)
              (add slot 1)
              (span slot pos))
            ;; A merge's other parent joins a lane that leads to it with no lane between, or takes the leftmost slot
            ;; that no lane holds, or an ending lane's slot
            (cl-loop
             for p in parents
             for first = t then nil
             for k = (and (not first)
                          (let ((k (car (rassoc p continuing))))
                            ;; Only where no other line of the row passes the join, which would hide it
                            (and k (not (cdr (member p parents)))
                                 (cl-loop for i from (1+ (min pos k)) below (max pos k)
                                          never (or (assq i continuing) (assq i next)))
                                 (cl-loop for e in (append ends (mapcar #'car next))
                                          never (< 0 (* (- k pos) (- e k))))
                                 k)))
             do (cond
                 (k (push k pinned)
                    (span pos k))
                 (first (push (cons pos p) next))
                 (t (let ((j 0))
                      (while (or (aref taken j) (assq j continuing)
                                 (and (aref blocked j) (not (memq j ends))))
                        (setq j (1+ j)))
                      (push (cons j p) next)
                      (aset taken j t)
                      (add j 2)
                      (span pos j)))))
            ;; Other lanes go on, shifting left over the slots that nothing crosses, and joining the lane on their left
            ;; when it leads to the same commit
            (pcase-dolist (`(,slot . ,h) continuing)
              (let ((s slot))
                (unless (memq slot pinned)
                  (while (and (> s 0) (not (aref blocked (1- s))) (not (aref taken (1- s))))
                    (setq s (1- s))))
                (let ((left (and (> s 0) (not (memq slot pinned))
                                 (not (aref blocked (1- s))) (assq (1- s) next))))
                  (cond
                   ((equal (cdr left) h)
                    (add slot 1)
                    (span (1- s) slot))
                   ((= s slot)
                    (push (cons s h) next)
                    (aset taken s t)
                    (add slot 3))
                   (t
                    (push (cons s h) next)
                    (aset taken s t)
                    (add slot 1)
                    (add s 2)
                    (span s slot))))))
            (setq pipes (sort next (lambda (a b) (< (car a) (car b))))
                  ended (and (null parents) pos))
            (setq lanes nil)
            (push (list bol len (magit-log-lanes--graph-string
                                 bits pos (cond (side)
                                                ((cdr parents) magit-log-lanes-merge)
                                                (t magit-log-lanes-node))))
                  rows))))
       ((and (looking-at "[|/\\_ ]*$")
             (string-match-p "[/\\_]" (buffer-substring (point) (min (pos-eol) (+ (point) width)))))
        (push (list (point)) rows))
       (t
        (looking-at (format ".\\{0,%d\\}" width))
        (unless lanes
          (let ((bits (make-vector (if pipes (+ 2 (* 2 (car (car (last pipes))))) 0) 0)))
            (pcase-dolist (`(,slot . ,_) pipes) (aset bits (* 2 slot) 3))
            (setq lanes (magit-log-lanes--graph-string bits))))
        (push (list (point) (- (match-end 0) (point)) lanes) rows)))
      (forward-line))
    (pcase-dolist (`(,bol ,len ,graph) rows)
      (goto-char bol)
      (if (not len)
          (delete-region bol (pos-bol 2))
        (delete-region bol (+ bol len))
        (unless (string-empty-p graph)
          (insert (propertize (make-string (1+ (length graph)) ?\s)
                              'magit-log-lanes (concat graph " "))))))))

(defun magit-log-lanes--wash-rev (&rest _)
  (when magit-log-lanes--graph
    (let ((how magit-log-lanes--graph))
      (setq magit-log-lanes--graph nil)
      (save-excursion (magit-log-lanes--draw-graph how)))))

(defun magit-log-lanes--wash-log (&rest _)
  (save-excursion
    (let ((pos (point-min)))
      (while (setq pos (text-property-not-all pos (point-max) 'magit-log-lanes nil))
        (let ((graph (get-text-property pos 'magit-log-lanes))
              (end (next-single-property-change pos 'magit-log-lanes nil (point-max)))
              (props (copy-sequence (text-properties-at pos))))
          (cl-remf props 'magit-log-lanes)
          (goto-char end)
          (insert (apply #'propertize graph props))
          (delete-region pos end)
          (setq pos (+ pos (length graph))))))))

;;;###autoload
(define-minor-mode magit-log-lanes-mode
  "Draw the graph of Magit's logs with Unicode, as lazygit does."
  :global t
  :group 'magit-log-lanes
  (if magit-log-lanes-mode
      (progn
        (advice-add 'magit--insert-log :around #'magit-log-lanes--insert-log)
        (advice-add 'magit-log-wash-rev :before #'magit-log-lanes--wash-rev)
        (advice-add 'magit-log-wash-log :after #'magit-log-lanes--wash-log))
    (advice-remove 'magit--insert-log #'magit-log-lanes--insert-log)
    (advice-remove 'magit-log-wash-rev #'magit-log-lanes--wash-rev)
    (advice-remove 'magit-log-wash-log #'magit-log-lanes--wash-log)))

(provide 'magit-log-lanes)

;;; magit-log-lanes.el ends here
