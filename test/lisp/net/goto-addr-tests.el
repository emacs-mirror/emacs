;;; goto-addr-tests.el --- Tests for goto-addr.el  -*- lexical-binding: t; -*-

;; Copyright (C) 2026-2027 Free Software Foundation, Inc.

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
(require 'goto-addr)
(require 'browse-url)

(defun goto-addr-tests--go ()
  (let (result)
    (cl-letf (((symbol-function 'compose-mail)
               (lambda (address &rest _) (setq result (list 'mail address))))
              ((symbol-function 'browse-url-button-open-url)
               (lambda (url) (setq result (list 'url url)))))
      (goto-address-at-point))
    result))

(ert-deftest test-goto-addr-bug82388 ()
  (with-temp-buffer
    (insert "See ")
    (save-excursion (insert "https://example.org/list/foo.bar@example.com/"))
    (should (equal (goto-addr-tests--go)
                   '(url "https://example.org/list/foo.bar@example.com/")))
    (forward-char 10)
    (should (equal (goto-addr-tests--go)
                   '(url "https://example.org/list/foo.bar@example.com/")))
    (search-forward "@")
    (should (equal (goto-addr-tests--go)
                   '(url "https://example.org/list/foo.bar@example.com/")))
    (goto-char (point-max))
    (insert " or ")
    (save-excursion (insert "https://example.net/"))
    (should (equal (goto-addr-tests--go) '(url "https://example.net/")))
    (goto-char (point-max))
    (insert " or ")
    (save-excursion (insert "foo@example.com"))
    (should (equal (goto-addr-tests--go) '(mail "foo@example.com")))
    (search-forward "@")
    (forward-char 1)
    (should (equal (goto-addr-tests--go) '(mail "foo@example.com")))))

(provide 'goto-addr-tests)
;;; goto-addr-tests.el ends here
