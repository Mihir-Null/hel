;;; hel-test.el --- Tests for Hel core -*- lexical-binding: t; no-byte-compile: t -*-
;;
;; SPDX-License-Identifier: GPL-3.0-or-later
;;
;;; Commentary:
;;
;; Run with test/run.sh
;;
;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'hel)

(defmacro hel-test-with-buffer (content &rest body)
  "Run BODY in a temporary buffer holding CONTENT with `hel-local-mode' on.
The buffer is displayed in the selected window, since several Hel
functions only act on the buffer of the selected window."
  (declare (indent 1) (debug t))
  `(let ((hel-whitelist-file (make-temp-name
                              (expand-file-name "hel-test-whitelist-"
                                                temporary-file-directory)))
         (hel--whitelist-file-loaded t))
     (with-temp-buffer
       (save-window-excursion
         (switch-to-buffer (current-buffer))
         (insert ,content)
         (goto-char (point-min))
         (hel-local-mode 1)
         (unwind-protect (progn ,@body)
           (hel-local-mode -1)
           (when (file-exists-p hel-whitelist-file)
             (delete-file hel-whitelist-file)))))))

;;; Customization

(ert-deftest hel-test-defcustom-standard-values-match-types ()
  "The default value of every Hel user option matches its `:type'."
  (let (mismatched)
    (mapatoms
     (lambda (symbol)
       (when (and (string-prefix-p "hel-" (symbol-name symbol))
                  (custom-variable-p symbol)
                  (get symbol 'custom-type)
                  (boundp symbol))
         (unless (widget-apply (widget-convert (get symbol 'custom-type))
                               :match (default-value symbol))
           (push symbol mismatched)))))
    (should-not mismatched)))

(provide 'hel-test)
;;; hel-test.el ends here
