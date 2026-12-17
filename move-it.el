;;; move-it.el --- Text movement commands -*- lexical-binding: t; -*-
;;
;; Copyright (C) 2025-2026 Matthias Meijers

;; Author: Matthias Meijers <kernel@mmeijers.com>
;; Maintainer: Matthias Meijers <kernel@mmeijers.com>
;; Created: 03 August 2025
;; Version: 0.1.0
;; Package-Requires: ((emacs "27.1"))

;; Keywords: convenience, text
;; URL: https://github.com/mmctl/move-it

;; This file is not part of GNU Emacs.

;; This file is free software: you can redistribute it and/or modify it under
;; the terms of the GNU General Public License as published by the Free Software
;; Foundation, either version 3 of the License, or (at your option) any later
;; version. This file is distributed in the hope that it will be useful, but
;; WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY or
;; FITNESS FOR A PARTICULAR PURPOSE. See the GNU General Public License for more
;; details. You should have received a copy of the GNU General Public License
;; along with this program. If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:
;; Move the current line or region up, down, left, or right with a single
;; keystroke.  Vertical moves carry text between lines.  Horizontal moves
;; re-indent a line or a region spanning several, and shift a region within its
;; line by characters, stopping at either end.  The region stays selected, so
;; you can keep going.
;;
;; The main entry points are `move-it-up', `move-it-down', `move-it-left' and
;; `move-it-right', which act on the region when one is active and on the line
;; at point otherwise.  The `move-it-line-*' and `move-it-region-*' commands
;; provide the two behaviors separately.
;;
;; This package is inspired by `move-text'
;; (https://github.com/emacsfodder/move-text) and `drag-stuff'
;; (https://github.com/rejeep/drag-stuff.el) and covers much of the same
;; ground.  Where it puts its attention is multi-line regions: see
;; `move-it-multi-line-region-whole-lines', for whether they travel up and down
;; as whole lines or as a plain run of characters, and
;; `move-it-maintain-region-start-column', for whether a region finds its way
;; back to its original column after crossing lines too short to hold it.

;;; Code:

;; Customization
(defgroup move-it nil
  "Commands for conveniently moving text around."
  :group 'convenience
  :group 'text
  :prefix "move-it-")

(defcustom move-it-maintain-region-start-column t
  "Whether to keep a region's original column across consecutive vertical moves.
When non-nil, repeated calls to `move-it-up', `move-it-down',
`move-it-region-up' and `move-it-region-down' with a selected region
insert the region in the column it occupied before the first call in the
chain, so it returns to that column even after passing through lines
that are too short to hold it.  When nil, each call uses the column the
region currently sits in."
  :type 'boolean
  :package-version '(move-it . "0.1.0")
  :group 'move-it)

(defcustom move-it-multi-line-region-whole-lines t
  "Whether vertical movement acts on whole lines for a multi-line region.
When non-nil, a region spanning more than one line is moved up and down
as a block of whole lines.  When nil, it is moved as a plain run of
characters.  Left and right always indent a multi-line region as a
block of whole lines."
  :type 'boolean
  :package-version '(move-it . "0.1.0")
  :group 'move-it)


;; Internals
(defvar-local move-it--region-start-column 0
  "Column the region occupied at the start of a chain of vertical moves.
`move-it--region-vertically', which moves a region as characters,
recomputes this column unless `move-it-maintain-region-start-column' is
non-nil and the previous command is in `move-it--vertical-commands',
and then moves the region to it.  Moves of whole lines do not use it.")

(defconst move-it--vertical-commands
  '(move-it-up move-it-down move-it-region-up move-it-region-down)
  "Commands that continue a chain of vertical region movement.")

(defun move-it--line-above-p (pos)
  "Return non-nil if the line holding POS has a line above it."
  (save-excursion
    (goto-char pos)
    (forward-line 0)
    (not (bobp))))

(defun move-it--line-below-p (pos)
  "Return non-nil if the line holding POS has a line below it.
The empty line that a trailing newline leaves at the end of the buffer
does not count, since moving onto it only adds a blank line."
  (save-excursion
    (goto-char pos)
    (and (zerop (forward-line 1))
         (not (eobp)))))

(defun move-it--one-line-p (start end)
  "Return non-nil if START and END, in that order, are on the same line."
  ;; Unlike comparing `line-number-at-pos', this does not count lines from
  ;; the start of the buffer.
  (save-excursion
    (goto-char start)
    (not (search-forward "\n" end t))))

(defmacro move-it--with-final-newline (&rest body)
  "Evaluate BODY with the buffer temporarily ending in a newline.
Line and block moves assume every line is newline-terminated;
without that a moved final line is silently joined to its new neighbour.
Any newline added here is removed again once BODY returns."
  (declare (indent 0) (debug t))
  (let ((added (gensym "added")))
    `(let ((,added (and (/= (point-min) (point-max))
                        (not (eq (char-before (point-max)) ?\n))
                        (save-excursion (goto-char (point-max)) (insert "\n") t))))
       (unwind-protect (progn ,@body)
         (when (and ,added (eq (char-before (point-max)) ?\n))
           ;; Deleting sets `deactivate-mark', which would undo BODY keeping
           ;; the moved region active.
           (let (deactivate-mark)
             (save-excursion (goto-char (point-max)) (delete-char -1))))))))

(defun move-it--reselect (beg end point-at-end)
  "Select BEG to END, putting point at END when POINT-AT-END is non-nil.
Keeps the region active once the current command finishes."
  (goto-char (if point-at-end beg end))
  (set-mark (point))
  (goto-char (if point-at-end end beg))
  (setq deactivate-mark nil))

(defun move-it--region-vertically (start end arg)
  "Move the region between START and END by ARG lines.
Move |ARG| lines down, or up when ARG is negative.  Keep the relative
position of point and mark."
  (unless (zerop arg)
    (when (and (< arg 0) (not (move-it--line-above-p start)))
      (user-error "Start of region on first line of buffer, cannot move up"))
    (when (and (< 0 arg) (not (move-it--line-below-p end)))
      (user-error "End of region on last line of buffer, cannot move down"))
    (unless (and move-it-maintain-region-start-column
                 (memq last-command move-it--vertical-commands))
      (setq-local move-it--region-start-column (save-excursion
                                                 (goto-char start)
                                                 (current-column))))
    ;; The text is deleted before it is reinserted; if the insertion fails, roll
    ;; the deletion back rather than lose the text.
    (atomic-change-group
      (let ((point-at-end (= (point) end))
            (content (delete-and-extract-region start end)))
        (goto-char start)
        (forward-line arg)
        ;; Overshooting lands on the empty line after a final newline; inserting
        ;; there would add a line, so stay on the last real one.
        (when (and (< 0 arg) (eobp) (bolp) (not (bobp)))
          (forward-line -1))
        (move-to-column move-it--region-start-column)
        (let ((beg (point)))
          (save-excursion (insert content))
          (move-it--reselect beg (+ beg (length content)) point-at-end))))))

(defun move-it--region-horizontally (start end arg)
  "Move the region between START and END by ARG characters.
Move |ARG| characters right, or left when ARG is negative.  Keep the
relative position of point and mark.  START and END are on one line,
and the region stays on it: ARG is clamped to the room left before the
start or end of the line, so overshooting stops there rather than
signalling."
  (unless (zerop arg)
    (let ((bol (save-excursion (goto-char start) (line-beginning-position)))
          (eol (save-excursion (goto-char end) (line-end-position))))
      (when (and (< arg 0) (= start bol))
        (user-error "Start of region at beginning of line, cannot move left"))
      (when (and (< 0 arg) (= end eol))
        (user-error "End of region at end of line, cannot move right"))
      (atomic-change-group
        (let* ((arg (if (< arg 0)
                        (max arg (- bol start))
                      (min arg (- eol end))))
               (point-at-end (= (point) end))
               (content (delete-and-extract-region start end)))
          (goto-char start)
          (forward-char arg)
          (let ((beg (point)))
            (save-excursion (insert content))
            (move-it--reselect beg (+ beg (length content)) point-at-end)))))))

(defun move-it--wholeline-region-vertically (start end arg)
  "Move the lines spanned by START and END by ARG lines.
Move |ARG| lines down, or up when ARG is negative.  Keep the relative
position of point and mark within the moved block."
  (unless (zerop arg)
    ;; `forward-line' ignores fields, so line bounds must too, or a prompt is
    ;; cut off the line that carries it.
    (let* ((inhibit-field-text-motion t)
           (block-start (save-excursion
                          (goto-char start)
                          (line-beginning-position)))
           ;; A region ending at column 0 stops before that line, so do not pull
           ;; the line into the block just because END touches it.  The marker
           ;; advances over insertions at it, so a block running to the end of
           ;; the buffer takes in the newline `move-it--with-final-newline' adds.
           (block-end (copy-marker (save-excursion
                                     (goto-char end)
                                     (unless (and (bolp) (> end start))
                                       (forward-line 1))
                                     (point))
                                   t)))
      ;; Test the block's own bounds, not the raw region: END may sit on a line
      ;; the block does not contain.  Test before touching the buffer, so a
      ;; refused move leaves it unmodified.
      (when (and (< arg 0) (not (move-it--line-above-p block-start)))
        (user-error "Start of region on first line of buffer, cannot move up"))
      (when (and (< 0 arg) (not (move-it--line-below-p (1- block-end))))
        (user-error "End of region on last line of buffer, cannot move down"))
      ;; Outside the final-newline wrapper, so a failed move also takes back
      ;; the newline it added.
      (atomic-change-group
        (move-it--with-final-newline
          (let ((point-at-end (= (point) end))
                (start-offset (- start block-start))
                (end-offset (- block-end end))
                (content (delete-and-extract-region block-start block-end)))
            (set-marker block-end nil)
            (goto-char block-start)
            (forward-line arg)
            (let ((beg (point)))
              (save-excursion (insert content))
              (move-it--reselect (+ beg start-offset)
                                 (+ beg (length content) (- end-offset))
                                 point-at-end))))))))

(defun move-it--wholeline-region-horizontally (start end arg)
  "Indent the lines spanned by START and END by ARG columns.
Indent by |ARG| columns, or outdent when ARG is negative.  This is mostly
equivalent to `indent-rigidly', which see, but includes all lines with
content in the region, not only those that start in it."
  (let ((start (save-excursion
                 (goto-char start)
                 (line-beginning-position))))
    (unless (zerop arg)
      (indent-rigidly start end arg))
    (setq deactivate-mark nil)))

(defun move-it--line-vertically (arg)
  "Move the line at point by ARG lines.
Move |ARG| lines down, or up when ARG is negative."
  (unless (zerop arg)
    ;; As in `move-it--wholeline-region-vertically'.
    (let ((inhibit-field-text-motion t))
      ;; See `move-it--line-below-p': the empty line a final newline leaves is
      ;; not a line of the buffer.
      (when (and (eobp) (bolp) (not (bobp)))
        (user-error "After the last line of buffer, no line to move"))
      (when (and (< arg 0) (not (move-it--line-above-p (point))))
        (user-error "On first line of buffer, cannot move up"))
      (when (and (< 0 arg) (not (move-it--line-below-p (point))))
        (user-error "On last line of buffer, cannot move down"))
      (atomic-change-group
        (move-it--with-final-newline
          (let ((col (current-column))
                (line (delete-and-extract-region
                       (line-beginning-position)
                       (save-excursion (forward-line 1) (point)))))
            (forward-line arg)
            (save-excursion (insert line))
            (move-to-column col)))))))

(defun move-it--line-horizontally (arg)
  "Indent the line at point by ARG columns.
Indent by |ARG| columns, or outdent when ARG is negative, never past
column 0.  This uses `indent-rigidly' so that a single line and a block
of lines move the same way, except that a blank line is left unchanged.
Point stays on the same character of text; from inside the indentation
it moves to the start of the text, and at the beginning of the line it
stays put."
  ;; `indent-rigidly' clears blank lines, which suits a block but would make
  ;; indenting a single blank line delete its whitespace.
  (unless (or (zerop arg)
              (save-excursion (beginning-of-line) (looking-at-p "[ \t]*$")))
    (indent-rigidly (line-beginning-position) (line-end-position) arg)))


;; Region-based commands
;;;###autoload
(defun move-it-region-up (start end &optional arg)
  "Move the region between START and END ARG lines up, 1 line by default.
Move |ARG| lines up, or down when ARG is negative.  When
`move-it-multi-line-region-whole-lines' is non-nil, a region spanning
multiple lines moves as a block of whole lines."
  (interactive "r\np")
  (let ((start (min start end))
        (end (max start end))
        (arg (- (or arg 1))))
    (if (or (not move-it-multi-line-region-whole-lines)
            (move-it--one-line-p start end))
        (move-it--region-vertically start end arg)
      (move-it--wholeline-region-vertically start end arg))))

;;;###autoload
(defun move-it-region-down (start end &optional arg)
  "Move the region between START and END ARG lines down, 1 line by default.
Move |ARG| lines down, or up when ARG is negative.  When
`move-it-multi-line-region-whole-lines' is non-nil, a region spanning
multiple lines moves as a block of whole lines."
  (interactive "r\np")
  (let ((start (min start end))
        (end (max start end))
        (arg (or arg 1)))
    (if (or (not move-it-multi-line-region-whole-lines)
            (move-it--one-line-p start end))
        (move-it--region-vertically start end arg)
      (move-it--wholeline-region-vertically start end arg))))

;;;###autoload
(defun move-it-region-left (start end &optional arg)
  "Move the region between START and END ARG characters left, 1 by default.
Move |ARG| characters left, or right when ARG is negative, stopping at
the start or end of the line.  A region spanning multiple lines is
outdented by ARG columns as a block of whole lines instead."
  (interactive "r\np")
  (let ((start (min start end))
        (end (max start end))
        (arg (- (or arg 1))))
    (if (move-it--one-line-p start end)
        (move-it--region-horizontally start end arg)
      (move-it--wholeline-region-horizontally start end arg))))

;;;###autoload
(defun move-it-region-right (start end &optional arg)
  "Move the region between START and END ARG characters right, 1 by default.
Move |ARG| characters right, or left when ARG is negative, stopping at
the start or end of the line.  A region spanning multiple lines is
indented by ARG columns as a block of whole lines instead."
  (interactive "r\np")
  (let ((start (min start end))
        (end (max start end))
        (arg (or arg 1)))
    (if (move-it--one-line-p start end)
        (move-it--region-horizontally start end arg)
      (move-it--wholeline-region-horizontally start end arg))))

;; Line-based commands
;;;###autoload
(defun move-it-line-up (&optional arg)
  "Move the line at point ARG lines up, 1 line by default.
Move |ARG| lines up, or down when ARG is negative."
  (interactive "p")
  (move-it--line-vertically (- (or arg 1))))

;;;###autoload
(defun move-it-line-down (&optional arg)
  "Move the line at point ARG lines down, 1 line by default.
Move |ARG| lines down, or up when ARG is negative."
  (interactive "p")
  (move-it--line-vertically (or arg 1)))

;;;###autoload
(defun move-it-line-left (&optional arg)
  "Outdent the line at point by ARG columns, 1 column by default.
Outdent by |ARG| columns, or indent when ARG is negative."
  (interactive "p")
  (move-it--line-horizontally (- (or arg 1))))

;;;###autoload
(defun move-it-line-right (&optional arg)
  "Indent the line at point by ARG columns, 1 column by default.
Indent by |ARG| columns, or outdent when ARG is negative."
  (interactive "p")
  (move-it--line-horizontally (or arg 1)))


;; Main commands (region + line combined)
;;;###autoload
(defun move-it-up (&optional arg)
  "Move the active region, or else the line at point, ARG lines up.
Move |ARG| lines up, or down when ARG is negative.  Defaults to 1 line."
  (interactive "p")
  (if (use-region-p)
      (move-it-region-up (region-beginning) (region-end) arg)
    (move-it-line-up arg)))

;;;###autoload
(defun move-it-down (&optional arg)
  "Move the active region, or else the line at point, ARG lines down.
Move |ARG| lines down, or up when ARG is negative.  Defaults to 1 line."
  (interactive "p")
  (if (use-region-p)
      (move-it-region-down (region-beginning) (region-end) arg)
    (move-it-line-down arg)))

;;;###autoload
(defun move-it-left (&optional arg)
  "Move the active region, or else the line at point, ARG units left.
A unit is a character for a region on one line and a column of
indentation for a line or a region spanning multiple lines.  Move |ARG|
units left, or right when ARG is negative.  Defaults to 1 unit."
  (interactive "p")
  (if (use-region-p)
      (move-it-region-left (region-beginning) (region-end) arg)
    (move-it-line-left arg)))

;;;###autoload
(defun move-it-right (&optional arg)
  "Move the active region, or else the line at point, ARG units right.
A unit is a character for a region on one line and a column of
indentation for a line or a region spanning multiple lines.  Move |ARG|
units right, or left when ARG is negative.  Defaults to 1 unit."
  (interactive "p")
  (if (use-region-p)
      (move-it-region-right (region-beginning) (region-end) arg)
    (move-it-line-right arg)))


(provide 'move-it)

;;; move-it.el ends here
