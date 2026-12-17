;;; move-it-test.el --- Tests for move-it -*- lexical-binding: t; -*-

;;; Commentary:
;; ERT suite for `move-it'.  Run from the project root with:
;;
;;   make test
;;
;; or directly, invoking Emacs in batch mode with
;; "-Q -L . -l test/move-it-test.el -f ert-run-tests-batch-and-exit".

;;; Code:

(require 'ert)
(require 'move-it)

(defun move-it-test--contents ()
  "Return the whole buffer as a string, without text properties."
  (buffer-substring-no-properties (point-min) (point-max)))

(defun move-it-test--goto (line column)
  "Move point to COLUMN on LINE, both 1- and 0-based respectively."
  (goto-char (point-min))
  (forward-line (1- line))
  (move-to-column column))

(defun move-it-test--select (l1 c1 l2 c2)
  "Select from line L1 column C1 to line L2 column C2, point at the latter."
  (move-it-test--goto l1 c1)
  (set-mark (point))
  (move-it-test--goto l2 c2)
  (activate-mark))

(defmacro move-it-test--with-buffer (contents &rest body)
  "Evaluate BODY in a temp buffer holding CONTENTS, point at the start."
  (declare (indent 1) (debug (form body)))
  `(with-temp-buffer
     (setq-local transient-mark-mode t)
     (insert ,contents)
     (goto-char (point-min))
     ,@body))

(defmacro move-it-test--with-keys (contents &rest body)
  "Evaluate BODY in a displayed buffer holding CONTENTS, with keys bound.
<f5> to <f8> run `move-it-up', `move-it-down', `move-it-left' and
`move-it-right', <f9> runs `move-it-region-down' and <f12> runs
`ignore', so `move-it-test--press' drives them through the command
loop, which sets `last-command' and acts on the variable
`deactivate-mark'."
  (declare (indent 1) (debug (form body)))
  ;; The command loop sets these globally; bind them so a test's key presses
  ;; cannot leak into later tests, e.g. as a start-column chain.
  `(let ((last-command nil)
         (real-last-command nil)
         (last-repeatable-command nil)
         (this-command nil))
     (move-it-test--with-buffer ,contents
       (switch-to-buffer (current-buffer))
       (use-local-map (let ((map (make-sparse-keymap)))
                        (define-key map (kbd "<f5>") #'move-it-up)
                        (define-key map (kbd "<f6>") #'move-it-down)
                        (define-key map (kbd "<f7>") #'move-it-left)
                        (define-key map (kbd "<f8>") #'move-it-right)
                        (define-key map (kbd "<f9>") #'move-it-region-down)
                        (define-key map (kbd "<f12>") #'ignore)
                        map))
       ,@body)))

(defmacro move-it-test--with-read-only (before read-only after &rest body)
  "Evaluate BODY in a buffer holding BEFORE, READ-ONLY and AFTER.
READ-ONLY carries a `read-only' text property, so nothing can be
inserted right after it."
  (declare (indent 3) (debug (form form form body)))
  `(move-it-test--with-buffer ""
     (let ((inhibit-read-only t))
       (insert ,before (propertize ,read-only 'read-only t) ,after))
     (goto-char (point-min))
     ,@body))

(defun move-it-test--press (keys)
  "Run KEYS, a string in `kbd' syntax, through the command loop."
  (execute-kbd-macro (kbd keys)))


;;; Defaults

(ert-deftest move-it-test-commands-default-to-one-unit ()
  "Every command may be called from Lisp with no argument, moving 1 unit."
  (dolist (case '((move-it-line-up    . "  two\n  one\n  three\n")
                  (move-it-line-down  . "  one\n  three\n  two\n")
                  (move-it-line-left  . "  one\n two\n  three\n")
                  (move-it-line-right . "  one\n   two\n  three\n")
                  (move-it-up         . "  two\n  one\n  three\n")
                  (move-it-down       . "  one\n  three\n  two\n")
                  (move-it-left       . "  one\n two\n  three\n")
                  (move-it-right      . "  one\n   two\n  three\n")))
    (move-it-test--with-buffer "  one\n  two\n  three\n"
      (move-it-test--goto 2 2)
      (funcall (car case))
      (should (equal (move-it-test--contents) (cdr case))))))

(ert-deftest move-it-test-zero-arg-leaves-buffer-unmodified ()
  "Regression: ARG 0 moved nothing but still rewrote the text."
  (dolist (cmd '(move-it-line-up move-it-line-down
                 move-it-line-left move-it-line-right))
    (move-it-test--with-buffer "\tone\ntwo\n"
      (setq-local indent-tabs-mode nil)
      (set-buffer-modified-p nil)
      (funcall cmd 0)
      (should (equal (list cmd (move-it-test--contents) (buffer-modified-p))
                     (list cmd "\tone\ntwo\n" nil)))))
  (dolist (cmd '(move-it-region-up move-it-region-down
                 move-it-region-left move-it-region-right))
    (dolist (lines '((2 1 2 2) (1 8 2 1)))  ; within line 2, then lines 1-2
      (move-it-test--with-buffer "\tone\ntwo\nthree\n"
        (setq-local indent-tabs-mode nil)
        (apply #'move-it-test--select lines)
        (set-buffer-modified-p nil)
        (funcall cmd (region-beginning) (region-end) 0)
        (should (equal (list cmd lines (move-it-test--contents) (buffer-modified-p))
                       (list cmd lines "\tone\ntwo\nthree\n" nil)))))))

(ert-deftest move-it-test-line-left-defaults-to-one-character ()
  (move-it-test--with-buffer "    body\n"
    (move-it-test--goto 1 4)
    (move-it-line-left)
    (should (equal (move-it-test--contents) "   body\n"))))


;;; Line, vertical

(ert-deftest move-it-test-line-down ()
  (move-it-test--with-buffer "one\ntwo\nthree\n"
    (move-it-test--goto 2 0)
    (move-it-line-down)
    (should (equal (move-it-test--contents) "one\nthree\ntwo\n"))
    (should (equal (thing-at-point 'line t) "two\n"))))

(ert-deftest move-it-test-line-up ()
  (move-it-test--with-buffer "one\ntwo\nthree\n"
    (move-it-test--goto 2 0)
    (move-it-line-up)
    (should (equal (move-it-test--contents) "two\none\nthree\n"))
    (should (equal (thing-at-point 'line t) "two\n"))))

(ert-deftest move-it-test-line-vertical-keeps-column ()
  (move-it-test--with-buffer "aaaaa\nbbbbb\nccccc\n"
    (move-it-test--goto 2 3)
    (move-it-line-down)
    (should (equal (move-it-test--contents) "aaaaa\nccccc\nbbbbb\n"))
    (should (= (current-column) 3))))

(ert-deftest move-it-test-line-up-on-first-line-errors ()
  (move-it-test--with-buffer "one\ntwo\n"
    (move-it-test--goto 1 0)
    (should-error (move-it-line-up) :type 'user-error)))

(ert-deftest move-it-test-line-up-after-final-newline-errors ()
  "Regression: the empty line after a final newline is not a line to move."
  (move-it-test--with-buffer "a\nb\n"
    (goto-char (point-max))
    (set-buffer-modified-p nil)
    (should-error (move-it-line-up 1) :type 'user-error)
    (should (equal (move-it-test--contents) "a\nb\n"))
    (should (= (point) (point-max)))
    (should-not (buffer-modified-p))))

(ert-deftest move-it-test-line-down-on-last-line-errors ()
  (move-it-test--with-buffer "one\ntwo\n"
    (move-it-test--goto 2 0)
    (should-error (move-it-line-down) :type 'user-error)))

(ert-deftest move-it-test-line-down-on-last-line-errors-without-final-newline ()
  (move-it-test--with-buffer "one\ntwo"
    (move-it-test--goto 2 0)
    (should-error (move-it-line-down) :type 'user-error)))

(ert-deftest move-it-test-line-down-penultimate-without-final-newline ()
  "Regression: the last line is a valid destination even with no final newline."
  (move-it-test--with-buffer "one\ntwo\nthree"
    (move-it-test--goto 2 0)
    (move-it-line-down)
    (should (equal (move-it-test--contents) "one\nthree\ntwo"))))

(ert-deftest move-it-test-line-up-last-without-final-newline ()
  "Regression: moving the final line up must not join it to its neighbour."
  (move-it-test--with-buffer "one\ntwo\nthree"
    (move-it-test--goto 3 0)
    (move-it-line-up)
    (should (equal (move-it-test--contents) "one\nthree\ntwo"))))


;;; Line, horizontal

(ert-deftest move-it-test-line-right-indents ()
  (move-it-test--with-buffer "body\n"
    (move-it-test--goto 1 0)
    (move-it-line-right 3)
    (should (equal (move-it-test--contents) "   body\n"))))

(ert-deftest move-it-test-line-left-outdents ()
  (move-it-test--with-buffer "     body\n"
    (move-it-test--goto 1 5)
    (move-it-line-left 3)
    (should (equal (move-it-test--contents) "  body\n"))))

(ert-deftest move-it-test-line-left-clamps-at-column-zero ()
  (move-it-test--with-buffer "  body\n"
    (move-it-test--goto 1 2)
    (move-it-line-left 10)
    (should (equal (move-it-test--contents) "body\n"))))

(ert-deftest move-it-test-line-left-with-tab-indentation-keeps-content ()
  "Regression: outdenting a tab-indented line must not delete content."
  (move-it-test--with-buffer "\tcontent\n"
    (setq-local indent-tabs-mode t)
    (move-it-test--goto 1 8)
    (move-it-line-left 4)
    (should (equal (move-it-test--contents) "    content\n"))))

(ert-deftest move-it-test-line-and-block-outdent-by-same-columns ()
  "Regression: a single line and a block both outdent by ARG columns."
  (move-it-test--with-buffer "\tfoo\n"
    (setq-local indent-tabs-mode t)
    (move-it-line-left 1)
    (should (equal (move-it-test--contents) "       foo\n")))
  (move-it-test--with-buffer "\tfoo\n\tbar\n"
    (setq-local indent-tabs-mode t)
    (move-it-test--select 1 1 2 1)
    (move-it-region-left (region-beginning) (region-end) 1)
    (should (equal (move-it-test--contents) "       foo\n       bar\n"))))

(ert-deftest move-it-test-line-right-with-tab-indentation-moves-text ()
  "Regression: indenting a tab-indented line must move its text."
  (move-it-test--with-buffer "\tfoo\n"
    (setq-local indent-tabs-mode t)
    (move-it-line-right 1)
    (back-to-indentation)
    (should (= (current-column) 9))))

(ert-deftest move-it-test-line-right-with-negative-arg-outdents ()
  (move-it-test--with-buffer "    body\n"
    (move-it-line-right -3)
    (should (equal (move-it-test--contents) " body\n"))))

(ert-deftest move-it-test-line-horizontal-leaves-blank-line-unchanged ()
  "Left and right on a blank line neither indent nor clear it."
  (dolist (cmd '(move-it-line-right move-it-line-left))
    (dolist (blank '("" "   " "\t"))
      (let ((text (concat "a\n" blank "\nb\n")))
        (move-it-test--with-buffer text
          (move-it-test--goto 2 1)
          (funcall cmd 2)
          (should (equal (list cmd (move-it-test--contents))
                         (list cmd text))))))))

(ert-deftest move-it-test-line-horizontal-keeps-point-on-same-character ()
  (move-it-test--with-buffer "  body\n"
    (goto-char (point-min))
    (search-forward "d")
    (move-it-line-right 3)
    (should (equal (char-before) ?d))))


;;; Region, vertical, single line

(ert-deftest move-it-test-region-down-single-line-keeps-column ()
  (move-it-test--with-buffer "aaaaaaa\nbbbXXbbb\nccccccc\n"
    (move-it-test--select 2 3 2 5)
    (move-it-region-down (region-beginning) (region-end) 1)
    (should (equal (move-it-test--contents) "aaaaaaa\nbbbbbb\ncccXXcccc\n"))))

(ert-deftest move-it-test-region-vertical-keeps-region-active ()
  (move-it-test--with-buffer "aaaaaaa\nbbbXXbbb\nccccccc\n"
    (move-it-test--select 2 3 2 5)
    (move-it-region-down (region-beginning) (region-end) 1)
    (should (region-active-p))
    (should (equal (buffer-substring-no-properties (region-beginning) (region-end))
                   "XX"))))

(ert-deftest move-it-test-region-up-on-first-line-errors ()
  (dolist (whole-lines '(t nil))
    (let ((move-it-multi-line-region-whole-lines whole-lines))
      (dolist (lines '((1 1 1 2) (1 1 2 1)))  ; one line, then two lines
        (move-it-test--with-buffer "aXa\nbbb\nccc\n"
          (apply #'move-it-test--select lines)
          (set-buffer-modified-p nil)
          (should-error (move-it-region-up (region-beginning) (region-end) 1)
                        :type 'user-error)
          (should (equal (move-it-test--contents) "aXa\nbbb\nccc\n"))
          (should-not (buffer-modified-p)))))))

(ert-deftest move-it-test-region-vertical-preserves-point-mark-order ()
  (move-it-test--with-buffer "aaaaaaa\nbbbXXbbb\nccccccc\n"
    (move-it-test--select 2 5 2 3)          ; point before mark
    (move-it-region-down (region-beginning) (region-end) 1)
    (should (< (point) (mark)))))

(ert-deftest move-it-test-region-start-column-maintained ()
  "With the option on, the original column survives a short intermediate line."
  (let ((move-it-maintain-region-start-column t))
    (dolist (keys '("<f9> <f9>"             ; `move-it-region-down'
                    "<f6> <f6>"             ; `move-it-down'
                    "<f6> <f5> <f6> <f6>")) ; down, up, down, down
      (move-it-test--with-keys "aaaaaaaaa\nbbbXXbbbb\nc\nddddddddd\neeeeeeeee\n"
        (move-it-test--select 2 3 2 5)
        (move-it-test--press keys)
        (should (equal (list keys (move-it-test--contents))
                       (list keys "aaaaaaaaa\nbbbbbbb\nc\ndddXXdddddd\neeeeeeeee\n")))))))

(ert-deftest move-it-test-region-start-column-chain-ends-with-other-command ()
  "Any other command in between starts a new chain at the current column."
  (let ((move-it-maintain-region-start-column t))
    (move-it-test--with-keys "aaaaaaaaa\nbbbXXbbbb\nc\nddddddddd\n"
      (move-it-test--select 2 3 2 5)
      (move-it-test--press "<f6> <f12> <f6>")
      (should (equal (move-it-test--contents)
                     "aaaaaaaaa\nbbbbbbb\nc\ndXXdddddddd\n")))))

(ert-deftest move-it-test-region-down-with-negative-arg-moves-up ()
  (move-it-test--with-buffer "aaaa\nbbXb\ncccc\n"
    (move-it-test--select 2 2 2 3)
    (move-it-region-down (region-beginning) (region-end) -1)
    (should (equal (move-it-test--contents) "aaXaa\nbbb\ncccc\n"))))

(ert-deftest move-it-test-region-down-overshoot-stops-at-last-line ()
  "Regression: an ARG past the end lands on the last line, not a new one."
  (dolist (final '("" "\n"))
    (move-it-test--with-buffer (concat "aaa\nbXb\nccc" final)
      (move-it-test--select 2 1 2 2)
      (move-it-region-down (region-beginning) (region-end) 5)
      (should (equal (move-it-test--contents) (concat "aaa\nbb\ncXcc" final))))))

(ert-deftest move-it-test-region-commands-use-start-and-end-not-point ()
  "Regression: from Lisp, START and END decide the move, wherever point is."
  (move-it-test--with-buffer "L1\nL2\nL3\nL4\nL5\n"
    (move-it-test--goto 5 0)
    (move-it-region-down 4 9 1)             ; "L2\nL3"
    (should (equal (move-it-test--contents) "L1\nL4\nL2\nL3\nL5\n")))
  (move-it-test--with-buffer "aaXa\nbbbb\ncccc\ndddd\n"
    (move-it-test--goto 4 0)
    (move-it-region-down 3 4 1)             ; "X"
    (should (equal (move-it-test--contents) "aaa\nbbXbb\ncccc\ndddd\n")))
  (move-it-test--with-buffer "abXcdef\n"
    (goto-char (point-max))
    (move-it-region-right 3 4 2)            ; "X"
    (should (equal (move-it-test--contents) "abcdXef\n"))))

(ert-deftest move-it-test-region-commands-accept-start-after-end ()
  "Regression: from Lisp, START and END may come in either order."
  (move-it-test--with-buffer "abXYcdef"
    (move-it-region-right 5 3 1)            ; "XY"
    (should (equal (move-it-test--contents) "abcXYdef")))
  (move-it-test--with-buffer "abXYcdef\n12345678\n"
    (move-it-region-down 5 3 1)             ; "XY"
    (should (equal (move-it-test--contents) "abcdef\n12XY345678\n")))
  (move-it-test--with-buffer "L1\nL2\nL3\nL4\n"
    (move-it-region-down 9 4 1)             ; lines "L2" and "L3"
    (should (equal (move-it-test--contents) "L1\nL4\nL2\nL3\n"))))

(ert-deftest move-it-test-region-commands-orient-by-end-not-mark ()
  "Regression: point ends after the moved text only if it was at END."
  (move-it-test--with-buffer "aaXa\nbbbb\ncccc\ndddd\n"
    (set-mark (point-min))
    (move-it-test--goto 4 0)                ; point elsewhere, after the mark
    (move-it-region-down 3 4 1)             ; "X"
    (should (eq (char-after) ?X))
    (should (= (mark) (1+ (point)))))
  (move-it-test--with-buffer "aaXa\nbbbb\ncccc\ndddd\n"
    (set-mark (point-max))
    (goto-char 4)                           ; point at END, before the mark
    (move-it-region-down 3 4 1)             ; "X"
    (should (eq (char-before) ?X))
    (should (= (mark) (1- (point))))))

(ert-deftest move-it-test-region-start-column-not-maintained ()
  "With the option off, the region tracks the column it currently sits in."
  (let ((move-it-maintain-region-start-column nil))
    (move-it-test--with-keys "aaaaaaaaa\nbbbXXbbbb\nc\nddddddddd\n"
      (move-it-test--select 2 3 2 5)
      (move-it-test--press "<f6> <f6>")
      (should (equal (move-it-test--contents)
                     "aaaaaaaaa\nbbbbbbb\nc\ndXXdddddddd\n")))))

(ert-deftest move-it-test-region-down-onto-final-line-without-final-newline ()
  "Regression: a one-line region may move onto a final line with no newline."
  (move-it-test--with-buffer "aaa\nbXb\nccc"
    (move-it-test--select 2 1 2 2)
    (move-it-region-down (region-beginning) (region-end) 1)
    (should (equal (move-it-test--contents) "aaa\nbb\ncXcc"))
    (should (equal (buffer-substring-no-properties (region-beginning) (region-end))
                   "X"))))


;;; Region, vertical, whole lines

(ert-deftest move-it-test-region-whole-lines-down ()
  (move-it-test--with-buffer "L1\nL2\nL3\nL4\n"
    (move-it-test--select 2 1 3 1)
    (move-it-region-down (region-beginning) (region-end) 1)
    (should (equal (move-it-test--contents) "L1\nL4\nL2\nL3\n"))
    (should (equal (buffer-substring-no-properties (region-beginning) (region-end))
                   "2\nL"))))

(ert-deftest move-it-test-region-whole-lines-preserves-point-mark-order ()
  (move-it-test--with-buffer "L1\nL2\nL3\nL4\n"
    (move-it-test--select 3 1 2 1)          ; point before mark
    (move-it-region-down (region-beginning) (region-end) 1)
    (should (< (point) (mark)))
    (should (equal (buffer-substring-no-properties (point) (mark)) "2\nL"))))

(ert-deftest move-it-test-region-whole-lines-up-with-negative-arg-moves-down ()
  (move-it-test--with-buffer "L1\nL2\nL3\nL4\n"
    (move-it-test--select 1 1 2 1)
    (move-it-region-up (region-beginning) (region-end) -2)
    (should (equal (move-it-test--contents) "L3\nL4\nL1\nL2\n"))))

(ert-deftest move-it-test-region-whole-lines-up ()
  (move-it-test--with-buffer "L1\nL2\nL3\nL4\n"
    (move-it-test--select 3 1 4 1)
    (move-it-region-up (region-beginning) (region-end) 1)
    (should (equal (move-it-test--contents) "L1\nL3\nL4\nL2\n"))))

(ert-deftest move-it-test-region-whole-lines-excludes-line-after-trailing-newline ()
  "Regression: a region ending at column 0 does not drag that line along."
  (move-it-test--with-buffer "L1\nL2\nL3\nL4\nL5\n"
    (move-it-test--select 2 0 4 0)          ; selects "L2\nL3\n"
    (move-it-region-down (region-beginning) (region-end) 1)
    (should (equal (move-it-test--contents) "L1\nL4\nL2\nL3\nL5\n"))
    (should (equal (buffer-substring-no-properties (region-beginning) (region-end))
                   "L2\nL3\n"))))

(ert-deftest move-it-test-region-whole-lines-up-excludes-line-after-trailing-newline ()
  "Regression: moving up, a region ending at column 0 leaves that line behind."
  (move-it-test--with-buffer "L1\nL2\nL3\nL4\nL5\n"
    (move-it-test--select 2 0 4 0)          ; selects "L2\nL3\n"
    (move-it-region-up (region-beginning) (region-end) 1)
    (should (equal (move-it-test--contents) "L2\nL3\nL1\nL4\nL5\n"))
    (should (equal (buffer-substring-no-properties (region-beginning) (region-end))
                   "L2\nL3\n"))))

(ert-deftest move-it-test-region-whole-lines-down-when-end-touches-last-line ()
  "Regression: a block ending at column 0 of the last line can still move down."
  (dolist (final '("" "\n"))
    (move-it-test--with-buffer (concat "L1\nL2\nL3" final)
      (move-it-test--select 1 0 3 0)        ; selects "L1\nL2\n"
      (move-it-region-down (region-beginning) (region-end) 1)
      (should (equal (move-it-test--contents) (concat "L3\nL1\nL2" final)))
      (should (equal (buffer-substring-no-properties (region-beginning) (region-end))
                     (concat "L1\nL2" final))))))

(ert-deftest move-it-test-refused-move-leaves-buffer-untouched ()
  "Regression: a refused move must not modify the buffer, even temporarily."
  (dolist (contents '("L1\nL2\nL3" "L1\nL2\nL3\n"))
    (dolist (region '((3 0 3 2)             ; single-line region
                      (2 0 3 2)))           ; whole-line block
      (move-it-test--with-buffer contents
        (set-buffer-modified-p nil)
        (apply #'move-it-test--select region)
        (should-error (move-it-region-down (region-beginning) (region-end) 1)
                      :type 'user-error)
        (should (equal (move-it-test--contents) contents))
        (should-not (buffer-modified-p))))
    (move-it-test--with-buffer contents
      (set-buffer-modified-p nil)
      (move-it-test--goto 3 0)
      (should-error (move-it-line-down) :type 'user-error)
      (should (equal (move-it-test--contents) contents))
      (should-not (buffer-modified-p)))))

(ert-deftest move-it-test-region-whole-lines-up-without-final-newline ()
  "Regression: moving the final block up must not join it to its neighbour."
  (move-it-test--with-buffer "L1\nL2\nL3\nL4"
    (move-it-test--select 3 0 4 2)
    (move-it-region-up (region-beginning) (region-end) 1)
    (should (equal (move-it-test--contents) "L1\nL3\nL4\nL2"))))

(ert-deftest move-it-test-region-whole-lines-down-onto-final-line ()
  "Regression: moving a block onto a final line with no newline must not join."
  (move-it-test--with-buffer "L1\nL2\nL3"
    (move-it-test--select 1 0 2 2)
    (move-it-region-down (region-beginning) (region-end) 1)
    (should (equal (move-it-test--contents) "L3\nL1\nL2"))))

(ert-deftest move-it-test-region-multi-line-as-characters-when-option-off ()
  (let ((move-it-multi-line-region-whole-lines nil))
    (move-it-test--with-buffer "L1\nL2\nL3\nL4\n"
      (move-it-test--select 1 1 2 1)
      (move-it-region-down (region-beginning) (region-end) 1) ; "1\nL"
      (should (equal (move-it-test--contents) "L2\nL1\nL3\nL4\n")))))


;;; Region, horizontal

(ert-deftest move-it-test-region-right ()
  (move-it-test--with-buffer "abcXYdef\n"
    (move-it-test--select 1 3 1 5)
    (move-it-region-right (region-beginning) (region-end) 2)
    (should (equal (move-it-test--contents) "abcdeXYf\n"))))

(ert-deftest move-it-test-region-left ()
  (move-it-test--with-buffer "abcXYdef\n"
    (move-it-test--select 1 3 1 5)
    (move-it-region-left (region-beginning) (region-end) 2)
    (should (equal (move-it-test--contents) "aXYbcdef\n"))))

(ert-deftest move-it-test-region-right-clamps-instead-of-losing-text ()
  "Regression: overshooting the buffer end must not drop the region."
  (move-it-test--with-buffer "abcdefXY"
    (move-it-test--select 1 0 1 6)          ; selects "abcdef", 2 chars to spare
    (move-it-region-right (region-beginning) (region-end) 5)
    (should (equal (move-it-test--contents) "XYabcdef"))))

(ert-deftest move-it-test-region-left-clamps-instead-of-losing-text ()
  "Regression: overshooting the buffer start must not drop the region."
  (move-it-test--with-buffer "XYabcdef"
    (move-it-test--select 1 2 1 8)          ; selects "abcdef"
    (move-it-region-left (region-beginning) (region-end) 5)
    (should (equal (move-it-test--contents) "abcdefXY"))))

(ert-deftest move-it-test-region-horizontal-preserves-point-mark-order ()
  (move-it-test--with-buffer "abXYcd\n"
    (move-it-test--select 1 4 1 2)          ; point before mark
    (move-it-region-right (region-beginning) (region-end) 1)
    (should (equal (move-it-test--contents) "abcXYd\n"))
    (should (eq (char-after) ?X))
    (should (= (mark) (+ (point) 2))))
  (move-it-test--with-buffer "abXYcd\n"
    (move-it-test--select 1 2 1 4)          ; point after mark
    (move-it-region-left (region-beginning) (region-end) 1)
    (should (equal (move-it-test--contents) "aXYbcd\n"))
    (should (eq (char-before) ?Y))
    (should (= (mark) (- (point) 2)))))

(ert-deftest move-it-test-region-left-at-buffer-start-errors ()
  (move-it-test--with-buffer "abcdef\n"
    (move-it-test--select 1 0 1 3)
    (should-error (move-it-region-left (region-beginning) (region-end) 1)
                  :type 'user-error)))

(ert-deftest move-it-test-region-right-at-line-end-errors ()
  "A single-line region does not continue onto the next line."
  (move-it-test--with-buffer "abcX\ndef\n"
    (move-it-test--select 1 3 1 4)          ; "X"
    (should-error (move-it-region-right (region-beginning) (region-end) 1)
                  :type 'user-error)
    (should (equal (move-it-test--contents) "abcX\ndef\n"))))

(ert-deftest move-it-test-region-left-at-line-start-errors ()
  "A single-line region does not continue onto the previous line."
  (move-it-test--with-buffer "abc\nXdef\n"
    (move-it-test--select 2 0 2 1)          ; "X"
    (should-error (move-it-region-left (region-beginning) (region-end) 1)
                  :type 'user-error)
    (should (equal (move-it-test--contents) "abc\nXdef\n"))))

(ert-deftest move-it-test-region-right-clamps-at-line-end ()
  (move-it-test--with-buffer "aXbc\ndef\n"
    (move-it-test--select 1 1 1 2)          ; "X"
    (move-it-region-right (region-beginning) (region-end) 5)
    (should (equal (move-it-test--contents) "abcX\ndef\n"))
    (should (equal (buffer-substring-no-properties (region-beginning) (region-end))
                   "X"))))

(ert-deftest move-it-test-region-left-clamps-at-line-start ()
  (move-it-test--with-buffer "abc\ndeXf\n"
    (move-it-test--select 2 2 2 3)          ; "X"
    (move-it-region-left (region-beginning) (region-end) 5)
    (should (equal (move-it-test--contents) "abc\nXdef\n"))
    (should (equal (buffer-substring-no-properties (region-beginning) (region-end))
                   "X"))))

(ert-deftest move-it-test-failed-reinsert-loses-nothing ()
  "Regression: a move whose text cannot be reinserted leaves the buffer intact."
  (move-it-test--with-read-only "" "one\n" "two\nthrXXee\n"
    (move-it-test--select 3 3 3 5)          ; "XX", to land after "one"
    (should-error (move-it-region-up (region-beginning) (region-end) 2)
                  :type 'text-read-only)
    (should (equal (move-it-test--contents) "one\ntwo\nthrXXee\n")))
  (move-it-test--with-read-only "" "ab" "cXd\n"
    (move-it-test--select 1 3 1 4)          ; "X", to land inside "ab"
    (should-error (move-it-region-left (region-beginning) (region-end) 2)
                  :type 'text-read-only)
    (should (equal (move-it-test--contents) "abcXd\n")))
  (dolist (final '("" "\n"))
    (move-it-test--with-read-only "a\nb\n" "X\n" (concat "c" final)
      (move-it-test--select 1 0 2 1)        ; lines "a" and "b", to land after "X"
      (should-error (move-it-region-down (region-beginning) (region-end) 1)
                    :type 'text-read-only)
      (should (equal (move-it-test--contents) (concat "a\nb\nX\nc" final))))
    (move-it-test--with-read-only "one\n" "X\n" (concat "three" final)
      (should-error (move-it-line-down 1)   ; "one", to land after "X"
                    :type 'text-read-only)
      (should (equal (move-it-test--contents) (concat "one\nX\nthree" final))))))

(ert-deftest move-it-test-vertical-moves-take-whole-lines-despite-fields ()
  "Regression: a prompt field does not cut a line moving up or down."
  (move-it-test--with-buffer ""
    (insert "one\n" (propertize "$ " 'field 'prompt) "cmd\nthree\n")
    (move-it-test--goto 2 3)                ; in "cmd"
    (move-it-line-up 1)
    (should (equal (move-it-test--contents) "$ cmd\none\nthree\n")))
  (move-it-test--with-buffer ""
    (insert "one\n" (propertize "> " 'field 'prompt) "ab\nthree\nfour\n")
    (move-it-test--select 2 3 3 2)          ; lines "> ab" and "three"
    (move-it-region-down (region-beginning) (region-end) 1)
    (should (equal (move-it-test--contents) "one\nfour\n> ab\nthree\n"))))

(ert-deftest move-it-test-block-stays-active-without-final-newline ()
  "Regression: removing the temporary final newline deactivated the region."
  (move-it-test--with-keys "L1\nL2\nL3\nL4\nL5"
    (move-it-test--select 2 0 3 1)          ; lines "L2" and "L3"
    (move-it-test--press "<f6>")
    (should (region-active-p))
    (move-it-test--press "<f6>")
    (should (equal (move-it-test--contents) "L1\nL4\nL5\nL2\nL3"))))

(ert-deftest move-it-test-region-whole-lines-left-outdents-and-stays-active ()
  (move-it-test--with-buffer "    a\n    b\nc\n"
    (move-it-test--select 1 4 2 5)
    (move-it-region-left (region-beginning) (region-end) 2)
    (should (equal (move-it-test--contents) "  a\n  b\nc\n"))
    (should (region-active-p))))


;;; Combined commands

(ert-deftest move-it-test-combined-uses-line-without-region ()
  (move-it-test--with-buffer "one\ntwo\nthree\n"
    (move-it-test--goto 2 0)
    (move-it-down 1)
    (should (equal (move-it-test--contents) "one\nthree\ntwo\n"))))

(ert-deftest move-it-test-combined-uses-region-when-active ()
  (move-it-test--with-buffer "L1\nL2\nL3\nL4\n"
    (move-it-test--select 2 1 3 1)
    (move-it-down 1)
    (should (equal (move-it-test--contents) "L1\nL4\nL2\nL3\n"))))

(ert-deftest move-it-test-region-stays-active-through-command-loop ()
  "Every kind of region move leaves the region active for the next press."
  (dolist (case '(("aaaa\nbXXb\ncccc\n" (2 1 2 3) "<f6>" "XX")      ; one line, down
                  ("aXXbc\n" (1 1 1 3) "<f8>" "XX")                ; one line, right
                  ("L1\nL2\nL3\nL4\n" (1 0 2 2) "<f6>" "L1\nL2")   ; block, down
                  ("  a\n  b\n" (1 2 2 3) "<f7>" "a\n b")))        ; block, left
    (move-it-test--with-keys (nth 0 case)
      (apply #'move-it-test--select (nth 1 case))
      (move-it-test--press (nth 2 case))
      (should (equal (list case (region-active-p)
                           (buffer-substring-no-properties (region-beginning)
                                                           (region-end)))
                     (list case t (nth 3 case)))))))

(ert-deftest move-it-test-one-undo-restores-a-move ()
  (dolist (case '(("one\ntwo\nthree\n" nil "<f6>")
                  ("L1\nL2\nL3\nL4\n" (1 0 2 1) "<f6>")
                  ("aaXa\nbbbb\n" (1 2 1 3) "<f6>")
                  ("aXbc\n" (1 1 1 2) "<f8>")
                  ("one\ntwo\nthree" nil "<f6>")))
    (move-it-test--with-keys (nth 0 case)
      (buffer-enable-undo)
      (move-it-test--goto 1 0)
      (when (nth 1 case) (apply #'move-it-test--select (nth 1 case)))
      (move-it-test--press (nth 2 case))
      (should-not (equal (move-it-test--contents) (nth 0 case)))
      (deactivate-mark)                     ; else undo acts in the region
      (move-it-test--press "C-/")
      (should (equal (list case (move-it-test--contents))
                     (list case (nth 0 case)))))))

(ert-deftest move-it-test-combined-does-not-rewrite-this-command ()
  "`this-command' keeps naming the command actually invoked.
`move-it--vertical-commands' lists the combined commands, so the
start-column chain does not need them to pose as their region variants."
  (move-it-test--with-buffer "one\ntwo\nthree\n"
    (move-it-test--goto 2 0)
    (let ((this-command 'move-it-down))
      (move-it-down 1)
      (should (eq this-command 'move-it-down)))))

(provide 'move-it-test)
;;; move-it-test.el ends here
