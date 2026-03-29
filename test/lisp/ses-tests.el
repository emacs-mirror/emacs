;;; ses-tests.el --- Tests for ses.el              -*- lexical-binding: t; -*-

;; Copyright (C) 2015-2027 Free Software Foundation, Inc.

;; Author: Vincent Belaïche <vincentb1@users.sourceforge.net>

;; This file is part of GNU Emacs.

;; GNU Emacs is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; GNU Emacs is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with GNU Emacs.  If not, see <https://www.gnu.org/licenses/>.

;;; Code:

(require 'ert)
(eval-when-compile (require 'ert-x))
(require 'ses)

;; Silence byte-compiler.
(with-suppressed-warnings ((lexical ses--cells)
                           (lexical A2)
                           (lexical A3)
                           (lexical ses--foo)
                           (lexical ses--bar)
                           (lexical B2)
                           (lexical ses--toto)
                           (lexical ses-row)
                           (lexical ses-col))
  (defvar ses--cells)
  (defvar A2)
  (defvar A3)
  (defvar ses--foo)
  (defvar ses--bar)
  (defvar B2)
  (defvar ses--toto))

;; Inter-thread synchronisation to wait for after entry hook completion
;; ----------------------------------------------------------------------
(defvar ses-tests--mutex (make-mutex "ses-tests"))
(defvar ses-tests--condition (make-condition-variable ses-tests--mutex
                                                     (mutex-name ses-tests--mutex)))
(defvar ses-tests--done nil)


;; Check no border effects
;; ======================================================================
(defun ses-tests-check-no-border-effect ()
  (dolist (symb ses-localvars)
    (when (consp symb) (setq symb (car symb)))
    (when (string-match "\\`ses--" (symbol-name symb))
      (should (null (boundp symb))))))

(defun ses-tests-unbind-local-vars ()
  (dolist (symb ses-localvars)
    (when (consp symb) (setq symb (car symb)))
    (when (string-match "\\`ses--" (symbol-name symb)) (makunbound symb))))

;; PLAIN FORMULA TESTS
;; ======================================================================

(ert-deftest ses-tests-lowlevel-plain-formula ()
  "Check that setting A1 to 1 and A2 to (1+ A1), makes A2 value
equal to 2. This is done with low level functions calls, not like
interactively."
  (ses-tests-unbind-local-vars)
  (let ((ses-initial-size '(2 . 1)))
    (ert-with-test-buffer ()
      (ses-mode)
      (dolist (c '((0 0 1) (1 0 (1+ A1))))
        (apply 'ses-cell-set-formula c)
        (apply 'ses-calculate-cell (list (car c) (cadr c) nil)))
      (should (eq (bound-and-true-p A2) 2))))
  (ses-tests-check-no-border-effect))

(ert-deftest ses-tests-plain-formula ()
  "Check that setting A1 to 1 and A2 to (1+ A1), makes A2 value
equal to 2. This is done  using interactive calls."
  (ses-tests-unbind-local-vars)
  (let ((ses-initial-size '(2 . 1)))
    (ert-with-test-buffer ()
      (ses-mode)
      (dolist (c '((0 0 1) (1 0 (1+ A1))))
        (apply 'funcall-interactively 'ses-edit-cell c))
      (ses-command-hook)
      (should (eq (bound-and-true-p A2) 2))))
  (ses-tests-check-no-border-effect))

;; PLAIN CELL RENAMING TESTS
;; ======================================================================

(ert-deftest ses-tests-lowlevel-renamed-cell ()
  "Check that renaming A1 to `ses--foo' and setting `ses--foo' to 1 and A2 to (1+ ses--foo), makes A2 value equal to 2.
This is done using low level functions, `ses-rename-cell' is not
called but instead we use text replacement in the buffer
previously passed in text mode."
  (ses-tests-unbind-local-vars)
  (let ((ses-initial-size '(2 . 1))
        (trusted-content :all))
    (ert-with-test-buffer ()
      (ses-mode)
      (dolist (c '((0 0 1) (1 0 (1+ A1))))
        (apply 'ses-cell-set-formula c)
        (apply 'ses-calculate-cell (list (car c) (cadr c) nil)))
      (ses-write-cells)
      (text-mode)
      (goto-char (point-min))
      (while (re-search-forward "\\<A1\\>" nil t)
        (replace-match "ses--foo" t t))
      (ses-mode)
      (should-not  (local-variable-p 'A1))
      (should (eq ses--foo 1))
      (should (equal (ses-cell-formula 1 0) '(ses-safe-formula (1+ ses--foo))))
      (should (eq (bound-and-true-p A2) 2))))
  (ses-tests-check-no-border-effect))

(ert-deftest ses-tests-renamed-cell ()
  "Check that renaming A1 to `ses--foo' and setting `ses--foo' to 1 and A2
to (1+ ses--foo), makes A2 value equal to 2."
  (ses-tests-unbind-local-vars)
  (let ((ses-initial-size '(2 . 1)))
    (ert-with-test-buffer ()
      (ses-mode)
      (ses-rename-cell 'ses--foo (ses-get-cell 0 0))
      (dolist (c '((0 0 1) (1 0 (1+ ses--foo))))
        (apply 'funcall-interactively 'ses-edit-cell c))
      (ses-command-hook)
      (should-not  (local-variable-p 'A1))
      (should (eq ses--foo 1))
      (should (equal (ses-cell-formula 1 0) '(1+ ses--foo)))
      (should (eq (bound-and-true-p A2) 2))))
  (ses-tests-check-no-border-effect))

(ert-deftest ses-tests-renamed-cell-after-setting ()
  "Check that setting A1 to 1 and A2 to (1+ A1), and then
renaming A1 to `ses--foo' makes `ses--foo' value equal to 2."
  (ses-tests-unbind-local-vars)
  (let ((ses-initial-size '(2 . 1)))
    (ert-with-test-buffer ()
      (ses-mode)
      (dolist (c '((0 0 1) (1 0 (1+ A1))))
        (apply 'funcall-interactively 'ses-edit-cell c))
      (ses-command-hook); deferred recalc
      (ses-rename-cell 'ses--foo (ses-get-cell 0 0))
      (should-not  (local-variable-p 'A1))
      (should (eq ses--foo 1))
      (should (equal (ses-cell-formula 1 0) '(1+ ses--foo)))
      (should (eq (bound-and-true-p A2) 2))))
  (ses-tests-check-no-border-effect))

(ert-deftest ses-tests-renaming-cell-with-one-symbol-formula ()
  "Check that setting A1 to 1 and A2 to A1, and then renaming A1
to `ses--foo' makes `ses--foo' value equal to 1. Then set A1 to 2 and check
that `ses--foo' becomes 2."
  (ses-tests-unbind-local-vars)
  (let ((ses-initial-size '(3 . 1)))
    (ert-with-test-buffer ()
      (ses-mode)
      (dolist (c '((0 0 1) (1 0 A1)))
        (apply 'funcall-interactively 'ses-edit-cell c))
      (ses-command-hook); deferred recalc
      (ses-rename-cell 'ses--foo (ses-get-cell 0 0))
      (ses-command-hook); deferred recalc
      (should-not  (local-variable-p 'A1))
      (should (eq ses--foo 1))
      (should (equal (ses-cell-formula 1 0) 'ses--foo))
      (should (eq (bound-and-true-p A2) 1))
      (funcall-interactively 'ses-edit-cell 0 0 2)
      (ses-command-hook); deferred recalc
      (should (eq (bound-and-true-p A2) 2))
      (should (eq ses--foo 2))))
  (ses-tests-check-no-border-effect))


;; ROW INSERTION TESTS
;; ======================================================================

(ert-deftest ses-tests-plain-row-insertion ()
  "Check that setting A1 to 1 and A2 to (1+ A1), and then jumping
to A2 and inserting a row, makes A2 value empty, and A3 equal to
2."
  (ses-tests-unbind-local-vars)
  (let ((ses-initial-size '(2 . 1)))
    (ert-with-test-buffer ()
      (ses-mode)
      (dolist (c '((0 0 1) (1 0 (1+ A1))))
        (apply 'funcall-interactively 'ses-edit-cell c))
      (ses-command-hook)
      (ses-jump 'A2)
      (ses-insert-row 1)
      (ses-command-hook)
      (should-not (bound-and-true-p A2))
      (should (eq (bound-and-true-p A3) 2))))
  (ses-tests-check-no-border-effect))


(ert-deftest ses-tests-renamed-cells-row-insertion ()
  "Check that setting A1 to 1 and A2 to (1+ A1), and then renaming A1 to `ses--foo' and A2 to `ses--bar' jumping
to `ses--bar' and inserting a row, makes A2 value empty, and `ses--bar' equal to
2."
  (ses-tests-unbind-local-vars)
  (let ((ses-initial-size '(2 . 1)))
    (ert-with-test-buffer ()
      (ses-mode)
      (dolist (c '((0 0 1) (1 0 (1+ A1))))
        (apply 'funcall-interactively 'ses-edit-cell c))
      (ses-command-hook)
      (ses-rename-cell 'ses--foo (ses-get-cell 0 0))
      (ses-command-hook)
      (ses-rename-cell 'ses--bar (ses-get-cell 1 0))
      (ses-command-hook)
      (should (eq ses--bar 2))
      (ses-jump 'ses--bar)
      (ses-insert-row 1)
      (ses-command-hook)
      (should-not (bound-and-true-p A2))
      (should (eq ses--bar 2))))
  (ses-tests-check-no-border-effect))


;; JUMP tests
;; ======================================================================
(ert-deftest ses-tests-jump-B2-prefix-arg ()
  "Test jumping to cell B2 by use of prefix argument"
  (ses-tests-unbind-local-vars)
  (let ((ses-initial-size '(3 . 3))
        ses-after-entry-functions)
    (ert-with-test-buffer ()
      (ses-mode)
      ;; C-u 4 M-x ses-jump
      (let ((current-prefix-arg 4))
        (call-interactively 'ses-jump))
      (should (eq (ses--cell-at-pos (point)) 'B2))))
  (ses-tests-check-no-border-effect))


(ert-deftest ses-tests-jump-B2-lowcase ()
  "Test jumping to cell B2 by use of lowercase cell name string"
  (ses-tests-unbind-local-vars)
  (let ((ses-initial-size '(3 . 3))
        ses-after-entry-functions)
    (ert-with-test-buffer ()
      (ses-mode)
      (funcall-interactively 'ses-jump "b2")
      (ses-command-hook)
      (should (eq (ses--cell-at-pos (point)) 'B2))))
  (ses-tests-check-no-border-effect))

(ert-deftest ses-tests-jump-B2-lowcase-keys ()
  "Test jumping to cell B2 by use of lowercase cell name string with simulating keys"
  (ses-tests-unbind-local-vars)
  (let ((ses-initial-size '(3 . 3))
        ses-after-entry-functions)
    (ert-with-test-buffer ()
      (ses-mode)
      (ert-simulate-keys [ ?b ?2 return] (ses-jump))
      (ses-command-hook)
      (should (eq (ses--cell-at-pos (point)) 'B2))))
  (ses-tests-check-no-border-effect))

(ert-deftest ses-tests-jump-B2-symbol ()
  "Test jumping to cell B2 by use of cell name symbol"
  (ses-tests-unbind-local-vars)
  (let ((ses-initial-size '(3 . 3))
        ses-after-entry-functions)
    (ert-with-test-buffer ()
      (ses-mode)
      (funcall-interactively 'ses-jump 'B2)
      (ses-command-hook)
      (should (eq (ses--cell-at-pos (point)) 'B2))))
  (ses-tests-check-no-border-effect))

(ert-deftest ses-tests-jump-B2-renamed ()
  "Test jumping to cell B2 after renaming it `ses--toto'."
  (ses-tests-unbind-local-vars)
  (let ((ses-initial-size '(3 . 3))
        ses-after-entry-functions)
    (ert-with-test-buffer ()
      (ses-mode)
      (ses-rename-cell 'ses--toto (ses-get-cell 1 1))
      (ses-jump 'ses--toto)
      (ses-command-hook)
      (should (eq (ses--cell-at-pos (point)) 'ses--toto))))
  (ses-tests-check-no-border-effect))

(ert-deftest ses-tests-set-formula-write-cells-with-changed-references ()
  "Test fix of bug#5852.
When setting a formula has some cell with changed references, this
cell has to be rewritten to data area."
  (ses-tests-unbind-local-vars)
  (let ((ses-initial-size '(4 . 3))
        (ses-after-entry-functions nil))
    (ert-with-test-buffer ()
      (ses-mode)
      (dolist (c '((0 1 1); B1
                   (1 0 2) (1 1 (+ B1 A2)); A2 B2
                   (2 0 4); A3
                   (3 0 3) (3 1 (+ B2 A4))));A4 B4
        (apply 'ses-cell-set-formula c)
        (apply 'ses-calculate-cell (list (car c) (cadr c) nil)))
      (ses-cell-set-formula 2 1 '(+ B2 A3)); B3
      (ses-command-hook)
      (ses-cell-set-formula 3 1 '(+ B3 A4)); B4
      (ses-command-hook)
      (should (equal (ses-cell-references 1 1) '(B3)))
      (ses-mode)
      (should (equal (ses-cell-references 1 1) '(B3)))))
  (ses-tests-check-no-border-effect))

(defun ses-tests-snake-move (count)
  "Move like a snake.

left to right on even rows, and right to left on odd row. Go next row
assuming a four columns sheet."
  (if (evenp ses-row)
      (if (= ses-col 3)
          (next-line count)
        (forward-char count))
    (if (= ses-col 0)
        (next-line count)
      (backward-char count)))
  (with-mutex ses-tests--mutex
    (setq ses-tests--done t)
    (condition-notify ses-tests--condition)))

(ert-deftest ses-tests-snake-move-after-entry ()
  "\
Test `ses-after-entry-functions' hook.
Integers are input to a sheet with a snake pattern using the
`ses-tests-snake-move' as a `ses-after-entry-functions' hook. As the
input is made an expected text area content string is built. The test
verdict is that in the end the sheet text area actually contains what
has been built as expected.
"
  (ses-tests-unbind-local-vars)
  (let ((ses-initial-size '(4 . 4))
        (ses-after-entry-functions (list #'ses-tests-snake-move))
        keys ; to input integers interactively to the sES sheet
        rows cols ; to build reference test vector programmatically
        )
    (ert-with-test-buffer (:selected t)
      (ses-mode)
      (dotimes (i 16)
        ;; fill the SES sheet with snake move
        (setq keys (concat (mapconcat #'string (number-to-string i) " ") " RET"))
        (with-mutex ses-tests--mutex
          (setq ses-tests--done nil)
          (ert-play-keys keys)
          (while (not ses-tests--done)
            (condition-wait ses-tests--condition)))
        ;; build the snake move test vector
        (push i cols)
        (when (= (logand i 3) 3); when row is complete
          ;; even rows are left to right, so reverse cols in this case.
          (if (= (logand i 4) 0)
              (setq cols (nreverse cols)))
          ;; just store the row string
          (push
           ;; columns are 7 char wide, and there is one extra inter-column space
           (substring
            (mapconcat (lambda (i) (format "%8d" i)) cols "")
            1)
           rows)
          ;; start a new fresh row
          (setq cols nil)))
      (should (string=
               ;; actual sheet content
               (buffer-substring-no-properties (point-min)
                                               (- ses--data-marker 2))
               ;; expected sheet content
               (mapconcat #'identity (nreverse rows) "\n")))))
  (ses-tests-check-no-border-effect))


(provide 'ses-tests)

;;; ses-tests.el ends here
