;;; editorconfig-fnmatch-tests.el --- tests for editorconfig-fnmatch.el  -*- lexical-binding: t -*-

;; Copyright (C) 2026 Free Software Foundation, Inc.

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

(require 'editorconfig-fnmatch)

(ert-deftest editorconfig-fnmatch ()
  (pcase-dolist (`(,file ,re ,res)
                 '(("ab[c/]e" "ab[c/]e"  t)
                   ;; ("ab[c/d]e" "ab[c/d]e" t)
                   ("a\\d"    "a\\\\d"   t)
                   ;; ("a*d"     "a[*]d"    t)
                   ;; ("a*d"     "a\\*d"    t)
                   ("a\\d"    "a\\\\d"   t)
                   ("abcd"    "a[*]d"    nil)
                   ;; ("abcd"    "a\\*d"    nil)
                   ("abcd"    "abc[a-c]" nil)
                   ("abca"    "abc[a-c]" t)
                   ;; ("abc-" "abc[a-c]" FIXME: nil or t?
                   ;; ("abcb" "abc[a-c]" FIXME: nil or t?
                   ))
    (if res
        (should (editorconfig-fnmatch-p file re))
      (should-not (editorconfig-fnmatch-p file re)))))

;;; editorconfig-fnmatch-tests.el ends here
