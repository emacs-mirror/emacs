;;; sgml-mode-tests.el --- Tests for sgml-mode  -*- lexical-binding:t -*-

;; Copyright (C) 2015-2026 Free Software Foundation, Inc.

;; Author: Przemysław Wojnowski <esperanto@cumego.com>
;; Keywords: tests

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

;;; Commentary:

;;; Code:

(require 'sgml-mode)
(require 'ert)
(require 'ert-x)

(defmacro sgml-with-content (content &rest body)
  "Insert CONTENT into a temporary `sgml-mode' buffer and execute BODY on it.
The point is set to the beginning of the buffer.

CONTENT may be (MODE . CONTENT) cons in which case MODE is enabled
rather than `sgml-mode'."
  (declare (indent 1))
  (let ((mode (if (consp content) (list (car content)) '(sgml-mode)))
        (text (if (consp content) (cdr content) content))
        (text-var (make-symbol "text")))
    `(with-work-buffer
       (let ((,text-var ,text))
         (ert-info ((format "%S" ,text-var) :prefix "Start content: ")
           ;; Insert content before enabling the mode so `sgml-xml-guess' has
           ;; a chance to inspect it.
           (insert ,text-var)
           ,mode
           (goto-char (point-min))
           ,@body)))))

(defmacro sgml-check-buffer-content (want)
  "Shorthand for (should (string= WANT BUFFER-STRING)),
where BUFFER-STRING is contents of the buffer with properties removed."
  (declare (indent defun))
  `(should (string= ,want (buffer-substring-no-properties
                           (point-min) (point-max)))))

;;; sgml-delete-tag

(ert-deftest sgml-delete-tag-should-not-delete-tags-when-wrong-args ()
  "Don't delete tag, when number of tags to delete is not positive number."
  (let ((content "<p>Valar Morghulis</p>"))
    (sgml-with-content content
      (sgml-delete-tag -1)
      (sgml-check-buffer-content content)
      (sgml-delete-tag 0)
      (sgml-check-buffer-content content))))

(ert-deftest sgml-delete-tag-should-delete-tags-n-times ()
  ;; Delete only 1, when 1 available:
  (sgml-with-content "<br />"
    (sgml-delete-tag 1)
    (sgml-check-buffer-content ""))
  ;; Delete from position on whitespaces before tag:
  (sgml-with-content " \t\n<br />"
    (sgml-delete-tag 1)
    (sgml-check-buffer-content ""))
  ;; Delete from position on tag:
  (sgml-with-content "<br />"
    (goto-char 3)
    (sgml-delete-tag 1)
    (sgml-check-buffer-content ""))
  ;; Delete one by one:
  (sgml-with-content "<h1><p>You know nothing, Jon Snow.</p></h1>"
    (sgml-delete-tag 1)
    (sgml-check-buffer-content "<p>You know nothing, Jon Snow.</p>")
    (sgml-delete-tag 1)
    (sgml-check-buffer-content "You know nothing, Jon Snow."))
  ;; Delete 2 at a time, when 2 available:
  (sgml-with-content "<h1><p>You know nothing, Jon Snow.</p></h1>"
    (sgml-delete-tag 2)
    (sgml-check-buffer-content "You know nothing, Jon Snow.")))

(ert-deftest sgml-delete-tag-should-delete-unclosed-tag ()
  (sgml-with-content "<ul><li>Keep your stones connected.</ul>"
    (goto-char 5)                   ; position on "li" tag
    (sgml-delete-tag 1)
    (sgml-check-buffer-content "<ul>Keep your stones connected.</ul>")))

(ert-deftest sgml-delete-tag-should-signal-error-for-malformed-tags ()
  (let ((content "<h1><h2>Drakaris!</h1></h2>"))
    ;; Delete outside tag:
    (sgml-with-content content
      (sgml-delete-tag 1)
      (sgml-check-buffer-content "<h2>Drakaris!</h2>"))
    ;; Delete inner tag:
    (sgml-with-content content
      (goto-char 5)                   ; position the inner tag
      (sgml-delete-tag 1)
      (sgml-check-buffer-content "<h1>Drakaris!</h1>"))))

(ert-deftest sgml-delete-tag-should-signal-error-when-deleting-too-much ()
  (let ((content "<emph>Drakaris!</emph>"))
    ;; No tags to delete:
    (sgml-with-content "Drakaris!"
      (should-error (sgml-delete-tag 1) :type 'error)
      (sgml-check-buffer-content "Drakaris!"))
    ;; Trying to delete 2 tags, when only 1 available:
    (sgml-with-content content
      (should-error (sgml-delete-tag 2) :type 'error)
      (sgml-check-buffer-content "Drakaris!"))
    ;; Trying to delete a tag, but not on/before a tag:
    (sgml-with-content content
      (goto-char 7)                     ; D in Drakaris
      (should-error (sgml-delete-tag 1) :type 'error)
      (sgml-check-buffer-content content))
    ;; Trying to delete a tag from position outside tag:
    (sgml-with-content content
      (goto-char (point-max))
      (should-error (sgml-delete-tag 1) :type 'error)
      (sgml-check-buffer-content content))))

(ert-deftest sgml-delete-tag-bug-8203-should-not-delete-apostrophe ()
  (sgml-with-content "<title>Winter is comin'</title>"
    (sgml-delete-tag 1)
    (sgml-check-buffer-content "Winter is comin'")))

(ert-deftest sgml-quote-works ()
  (let ((text "Foo<Bar> \"Baz\" 'Qux'\n"))
    (sgml-with-content text
      ;; Back and forth transformation.
      (sgml-quote (point-min) (point-max))
      (sgml-check-buffer-content
        "Foo&lt;Bar&gt; &#34;Baz&#34; &#39;Qux&#39;\n")
      (sgml-quote (point-min) (point-max) t)
      (sgml-check-buffer-content text))

    (sgml-with-content "Foo&lt;Bar&gt; &#34;Baz&quot; &#x27;Qux&#X27;\n"
      ;; The same text escaped differently.
      (sgml-quote (point-min) (point-max) t)
      (sgml-check-buffer-content text))

    (sgml-with-content "&amp&amp"
      ;; Lack of semicolon.
      (sgml-quote (point-min) (point-max) t)
      (sgml-check-buffer-content "&&")

      ;; Double quoting
      (sgml-quote (point-min) (point-max))
      (sgml-quote (point-min) (point-max))
      (sgml-quote (point-min) (point-max) t)
      (sgml-quote (point-min) (point-max) t)
      (sgml-check-buffer-content "&&"))))

(ert-deftest sgml-tests--quotes-syntax ()
  (dolist (str '("a\"b <t>c'd</t>"
                 "a'b <t>c\"d</t>"
                 "<t>\"a'</t>"
                 "<t>'a\"</t>"
                 "<t>\"a'\"</t>"
                 "<t>'a\"'</t>"
                 "a\"b <tag>c'd</tag>"
                 "<tag>c>'d</tag>"
                 "<t><!-- \" --></t>"
                 "<t><!-- ' --></t>"
                 "<t>(')</t>"
                 "<t>(\")</t>"
                 ))
   (sgml-with-content str
     (ert-info ((format "%S" str) :prefix "Test case: ")
       ;; Check that last tag is parsed as a tag.
       (should (= 1 (car (syntax-ppss (1- (point-max))))))
       (should (= 0 (car (syntax-ppss (point-max)))))))))

(ert-deftest sgml-mode-quote-in-long-text ()
  (sgml-with-content ""
    (insert "<t>"
            ;; `syntax-propertize-wholelines' extends chunk size based
            ;; on line length, so newlines are significant!
            (make-string syntax-propertize-chunk-size ?a) "\n"
            "'"
            (make-string syntax-propertize-chunk-size ?a) "\n"
            "</t>")
    ;; If we just check (syntax-ppss (point-max)) immediately, then
    ;; we'll end up propertizing the whole buffer in one chunk (so the
    ;; test is useless).  Simulate something more like what happens
    ;; when the buffer is viewed normally.
    (cl-loop for pos from (point-min) to (point-max)
             by syntax-propertize-chunk-size
             do (syntax-ppss pos))
    (syntax-ppss (point-max))
    ;; Check that last tag is parsed as a tag.
    (should (= 1 (- (car (syntax-ppss (1- (point-max))))
                    (car (syntax-ppss (point-max))))))))

(ert-deftest sgml-test-brackets ()
  "Test fontification of apostrophe preceded by paired-bracket character."
  (let (brackets)
    (map-char-table
     (lambda (key value)
       (setq brackets (cons (list
			     (if (consp key)
				 (list (car key) (cdr key))
			       key)
			     value)
			    brackets)))
     (unicode-property-table-internal 'paired-bracket))
    (setq brackets (delete-dups (flatten-tree brackets)))
    (setq brackets (append brackets (list ?$ ?% ?& ?* ?+ ?/)))
    (sgml-with-content (html-mode . "")
      (while brackets
	(let ((char (string (pop brackets))))
	  (insert (concat "<p>" char "'s</p>\n"))))
      (font-lock-ensure (point-min) (point-max))
      (goto-char (point-min))
      (while (not (eobp))
	(goto-char (next-single-char-property-change (point) 'face))
	(let ((val (get-text-property (point) 'face)))
	  (when val
	    (should-not (eq val 'font-lock-string-face))))))))

;;; sgml-close-tag

(defun sgml-tests--test-close-tag (initial &rest want-list)
  (sgml-with-content (html-mode . initial)
    (goto-char (point-max))
    (dolist (want want-list)
      (let ((closed (sgml-close-tag)))
        (sgml-check-buffer-content want)
        (should closed)))
    ;; Once everything is closed, `sgml-close-tag' returns nil and
    ;; leaves buffer unchanged.
    (let ((want (buffer-string))
          (closed (sgml-close-tag)))
      (sgml-check-buffer-content want)
      (should-not closed))))

(ert-deftest sgml-close-tag--emit-optional-close-tags ()
  "Test `sgml-close-tag' closes all tags, even optional ones."
  (let ((sgml-omit-optional-close-tags ()))
    (sgml-tests--test-close-tag
     "<html>\n<ul>\n<li>\n<p>\n<i>\n"
     "<html>\n<ul>\n<li>\n<p>\n<i>\n</i>"
     "<html>\n<ul>\n<li>\n<p>\n<i>\n</i></p>"
     "<html>\n<ul>\n<li>\n<p>\n<i>\n</i></p></li>"
     "<html>\n<ul>\n<li>\n<p>\n<i>\n</i></p></li></ul>"
     "<html>\n<ul>\n<li>\n<p>\n<i>\n</i></p></li></ul></html>")))

(ert-deftest sgml-close-tag--omit-optional-close-tags ()
  "Test `sgml-close-tag' omits optional close tags if
`sgml-omit-optional-close-tags' is set."
  (let ((sgml-omit-optional-close-tags t))
    (sgml-tests--test-close-tag
     "<html>\n<ul>\n<li>\n<p>\n<i>\n"
     "<html>\n<ul>\n<li>\n<p>\n<i>\n</i>"
     "<html>\n<ul>\n<li>\n<p>\n<i>\n</i></ul>")))

(ert-deftest sgml-close-tag--omit-optional-ignored-in-xml ()
  "Test `sgml-close-tag' emits all close tags even if
`sgml-omit-optional-close-tags' is set."
  (let ((sgml-omit-optional-close-tags t))
    (sgml-tests--test-close-tag
     ;; <?xml?> prefix makes `sgml-xml-guess' guess XML mode.
     "<?xml?><html>\n<p>\n<i>\n"
     "<?xml?><html>\n<p>\n<i>\n</i>"
     "<?xml?><html>\n<p>\n<i>\n</i></p>"
     "<?xml?><html>\n<p>\n<i>\n</i></p></html>")))

;;; sgml-slash closing tags

(ert-deftest sgml-slash--close-closes-open-tag ()
  (pcase-dolist (`(,content . ,want)
                 '(("/etc" . "/etc/")
                   ("<b>x<" . "<b>x</b>")
                   ("<" . "")           ; TODO: Should not delete <
                   ("<b>x</b><" . "<b>x</b>"))) ; TODO: ditto
    (sgml-with-content content
      (goto-char (point-max))
      (let ((sgml-quick-keys 'close))
        (sgml-slash 1))
      (sgml-check-buffer-content want))))

(ert-deftest sgml-slash--non-text-context ()
  (pcase-dolist (`(,content . ,want)
                 '(("<!-- <" . "<!--  -->")
                   ("<![CDATA[ <" . "<![CDATA[ ]]>")
                   ("<a href=foo<" . "<a href=foo />")))
    (sgml-with-content content
      (goto-char (point-max))
      (let ((sgml-quick-keys 'close))
        (sgml-slash 1))
      (sgml-check-buffer-content want))))

(ert-deftest sgml-slash--close-with-electric-pair ()
  "Closing a tag must not leave a duplicate \">\" with `electric-pair-mode'."
  (sgml-with-content "<b>x"
    (goto-char (point-max))
    (electric-pair-local-mode 1)
    (self-insert-command 1 ?<)
    (should (equal "<b>x<>" (buffer-substring (point-min) (point-max))))
    (let ((sgml-quick-keys 'close))
      (sgml-slash 1))
    ;; TODO: Duplicate > should be removed.
    (sgml-check-buffer-content "<b>x</b>>")))

(ert-deftest sgml-slash--close-with-electric-pair-nothing-to-close ()
  "With `electric-pair-mode' and nothing to close, \"<\" is kept."
  (sgml-with-content ""
    (electric-pair-local-mode 1)
    (self-insert-command 1 ?<)
    (let ((sgml-quick-keys 'close))
      (sgml-slash 1))
    ;; TODO: Should not delete <.
    (sgml-check-buffer-content ">")))

;;; Indentation of unfinished close tags

(defun sgml-tests--indent (content)
  "Indent CONTENT in `html-mode' and return it."
  (sgml-with-content (html-mode . content)
    (setq-local sgml-basic-offset 2)

    ;; Strip leading spaces on each line.
    (while (not (eobp))
      (beginning-of-line)
      (delete-horizontal-space)
      (forward-line 1))

    ;; Re-indent.
    (indent-region (point-min) (point-max))
    (goto-char (point-max))
    (indent-according-to-mode)

    ;; Content should match initial state after re-indenting.
    (sgml-check-buffer-content content)))

(ert-deftest sgml-indent--html ()
  (mapc #'sgml-tests--indent
        '("<div>\n  "
          "<div>\n</div>"
          "<div>\n  <p>"
          "<div>\n  <p>\n    "
          "<div>\n  <p>x</p>\n</div>"
          "<div>\n  <p>\n    <b>x</b>\n</p></div>"
          "<div>\n  <p>\n    <b>x\n  </b></p>"
          ;; Partial tag
          "<div>\n  <"
          ;; Optional close tags
          "<div>\n  <p>\n  <p>"
          "<div>\n  <p>\n  <p>\n  </p>"
          "<div>\n  <p>\n  <p>\n  </p>\n  ")))

(ert-deftest sgml-indent--xhtml ()
  (mapc #'sgml-tests--indent
        '("<?xml?>\n<div>\n  "
          "<?xml?>\n<div>\n</div>"
          "<?xml?>\n<div>\n  <p>"
          "<?xml?>\n<div>\n  <p>\n    "
          "<?xml?>\n<div>\n  <p>x</p>\n</div>"
          "<?xml?>\n<div>\n  <p>\n    <b>x</b>\n</p></div>"
          "<?xml?>\n<div>\n  <p>\n    <b>x\n  </b></p>"
          ;; Partial tag
          "<?xml?>\n<div>\n  <"
          ;; Optional close tags.  TODO: In XML mode, optional close
          ;; tags should not be considered.
          "<?xml?>\n<div>\n  <p>\n  <p>"
          "<?xml?>\n<div>\n  <p>\n  <p>\n  </p>"
          "<?xml?>\n<div>\n  <p>\n  <p>\n  </p>\n  ")))

;; TODO: Those should not error out.
(ert-deftest sgml-indent--failures ()
  (dolist (content '("<div>\n</"
                     "<div>\n  <p>\n  </p>\n</"))
    (should-error (sgml-tests--indent content) :type 'scan-error)))

(provide 'sgml-mode-tests)
;;; sgml-mode-tests.el ends here
