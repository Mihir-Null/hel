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

;; Keep `python-mode' quiet in the buffers that have no code to guess from.
(defvar python-indent-guess-indent-offset)
(setq python-indent-guess-indent-offset nil)

;; Batch Emacs starts with it off, and Hel selections need the active region.
(transient-mark-mode 1)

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

;;; Paste

(ert-deftest hel-test-paste-indent-default-predicate ()
  "Indentation-sensitive modes are not re-indented by default."
  (with-temp-buffer
    (emacs-lisp-mode)
    (should (hel-paste-indent-default-p)))
  (with-temp-buffer
    (python-mode)
    (should-not (hel-paste-indent-default-p)))
  (with-temp-buffer
    (makefile-gmake-mode)
    (should-not (hel-paste-indent-default-p)))
  (with-temp-buffer
    (text-mode)
    (should-not (hel-paste-indent-default-p)))
  (with-temp-buffer
    (emacs-lisp-mode)
    (let ((hel-paste-no-indent-modes '(lisp-data-mode)))
      (should-not (hel-paste-indent-default-p)))))

(defun hel-test--paste (mode text)
  "Paste TEXT into an empty buffer in major MODE and return the buffer string."
  (hel-test-with-buffer ""
    (funcall mode)
    (let ((kill-ring (list text))
          (kill-ring-yank-pointer nil)
          (interprogram-paste-function nil)
          (inhibit-message t))
      (hel-paste #'yank 1))
    (buffer-string)))

(ert-deftest hel-test-paste-keeps-python-indentation ()
  "Pasting must not move a Python statement into another block."
  (let ((code "def f(x):\n    if x:\n        a = 1\n    b = 2\n    return b"))
    (should (equal code (hel-test--paste #'python-mode code)))))

(ert-deftest hel-test-paste-indent-predicate ()
  "`hel-paste-indent-predicate' decides whether pasted code is re-indented."
  (let ((code "(progn\n(foo))"))
    (should (equal "(progn\n  (foo))"
                   (hel-test--paste #'emacs-lisp-mode code)))
    (let ((hel-paste-indent-predicate nil))
      (should (equal code (hel-test--paste #'emacs-lisp-mode code))))
    (let ((hel-paste-indent-predicate #'ignore))
      (should (equal code (hel-test--paste #'emacs-lisp-mode code))))
    (let ((hel-paste-indent-predicate t))
      (should (equal "(progn\n  (foo))"
                     (hel-test--paste #'emacs-lisp-mode code))))))

(ert-deftest hel-test-replace-with-kill-ring-indent-predicate ()
  "`R' re-indents the yanked text only when the predicate allows it."
  (cl-flet ((replace (mode text)
              (hel-test-with-buffer "x"
                (funcall mode)
                (let ((kill-ring (list text))
                      (kill-ring-yank-pointer nil)
                      (interprogram-paste-function nil)
                      (inhibit-message t))
                  (hel-set-region (point-min) (point-max))
                  (hel-replace-with-kill-ring 1))
                (buffer-string))))
    (let ((python "def f(x):\n    if x:\n        a = 1\n    b = 2\n    return b"))
      (should (equal python (replace #'python-mode python))))
    (let ((lisp "(progn\n(foo))"))
      (should (equal "(progn\n  (foo))" (replace #'emacs-lisp-mode lisp)))
      (let ((hel-paste-indent-predicate nil))
        (should (equal lisp (replace #'emacs-lisp-mode lisp)))))))

;;; Multiple cursors

(ert-deftest hel-test-max-cursors-abort-leaves-the-mode ()
  "Declining to exceed `hel-max-cursors-number' removes all fake cursors
and turns `hel-multiple-cursors-mode' off."
  (hel-test-with-buffer "one\ntwo\nthree\nfour\n"
    (let ((hel-max-cursors-number 2)
          (hel--max-cursors-original nil))
      (cl-letf (((symbol-function 'yes-or-no-p) #'ignore))
        (hel-create-fake-cursor 5)
        (should hel-multiple-cursors-mode)
        (should-error (hel-create-fake-cursor 9) :type 'user-error))
      (should-not (hel-any-fake-cursors-p))
      (should-not hel-multiple-cursors-mode)
      (should (eql 2 hel-max-cursors-number)))))

(ert-deftest hel-test-merge-overlapping-points-without-cursors ()
  "Merging does not fail when there are no fake cursors."
  (hel-test-with-buffer "one\ntwo\n"
    (hel--merge-overlapping-points)
    (should-not hel-multiple-cursors-mode)))

(ert-deftest hel-test-unknown-command-prompt ()
  "The answer to the unknown command prompt is remembered, quitting is not."
  (hel-test-with-buffer ""
    (let ((hel-commands-to-run-for-all-cursors nil)
          (hel-commands-to-run-once nil))
      (unwind-protect
          (progn
            ;; C-g
            (cl-letf (((symbol-function 'y-or-n-p)
                       (lambda (&rest _) (signal 'quit nil))))
              (should-not (hel--prompt-for-unknown-command 'hel-test--cmd)))
            (should-not (plist-member (symbol-plist 'hel-test--cmd)
                                      'multiple-cursors))
            (should-not hel-commands-to-run-once)
            (should-not (file-exists-p hel-whitelist-file))
            ;; no
            (cl-letf (((symbol-function 'y-or-n-p) #'ignore))
              (should-not (hel--prompt-for-unknown-command 'hel-test--cmd)))
            (should (equal '(multiple-cursors nil)
                           (plist-member (symbol-plist 'hel-test--cmd)
                                         'multiple-cursors)))
            (should (equal '(hel-test--cmd) hel-commands-to-run-once))
            (should (file-exists-p hel-whitelist-file))
            ;; forget
            (hel-forget-multiple-cursors-choice 'hel-test--cmd)
            (should-not (plist-member (symbol-plist 'hel-test--cmd)
                                      'multiple-cursors))
            (should-not hel-commands-to-run-once)
            ;; yes
            (cl-letf (((symbol-function 'y-or-n-p) #'always))
              (should (hel--prompt-for-unknown-command 'hel-test--cmd)))
            (should (get 'hel-test--cmd 'multiple-cursors))
            (should (equal '(hel-test--cmd)
                           hel-commands-to-run-for-all-cursors)))
        (cl-remprop 'hel-test--cmd 'multiple-cursors)))))

(defun hel-test--cmd ()
  "Insert \"x\" at point."
  (interactive)
  (insert "x"))

(ert-deftest hel-test-unknown-command-action ()
  "`hel-unknown-command-action' decides without asking nor remembering."
  (cl-flet ((run (action)
              (hel-test-with-buffer "a\nb\n"
                (let ((hel-unknown-command-action action))
                  (cl-letf (((symbol-function 'y-or-n-p)
                             (lambda (&rest _) (error "Must not ask"))))
                    (hel-create-fake-cursor 3)
                    (hel-execute-command-for-all-cursors 'hel-test--cmd)))
                (should-not (plist-member (symbol-plist 'hel-test--cmd)
                                          'multiple-cursors))
                (should-not (file-exists-p hel-whitelist-file))
                (buffer-string))))
    (should (equal "xa\nxb\n" (run 'all)))
    (should (equal "xa\nb\n" (run 'once)))
    (should (equal "xa\nxb\n" (run (lambda (cmd) (eq cmd 'hel-test--cmd)))))
    (should (equal "xa\nb\n" (run #'ignore)))))

(ert-deftest hel-test-whitelist-file-round-trip ()
  "The whitelist file is written without running mode hooks and loads back."
  (hel-test-with-buffer ""
    (let ((hel-commands-to-run-for-all-cursors (list 'forward-word 'backward-word))
          (hel-commands-to-run-once (list 'hel-test--cmd))
          (emacs-lisp-mode-hook (list (lambda () (error "Hook must not run"))))
          (indent-tabs-mode t))
      (hel-save-whitelists-into-file)
      (should (equal (with-temp-buffer
                       (insert-file-contents hel-whitelist-file)
                       (buffer-string))
                     "\
;; -*- mode: emacs-lisp; lexical-binding: t -*-
;; This file is automatically generated by Hel.
;; It keeps track of your preferences for running commands with multiple cursors.

(setq hel-commands-to-run-for-all-cursors
      '(
        backward-word
        forward-word
        ))

(setq hel-commands-to-run-once
      '(
        hel-test--cmd
        ))
"))
      (setq hel-commands-to-run-for-all-cursors nil
            hel-commands-to-run-once nil)
      (load hel-whitelist-file nil t)
      (should (equal '(backward-word forward-word)
                     hel-commands-to-run-for-all-cursors))
      (should (equal '(hel-test--cmd) hel-commands-to-run-once)))))

(ert-deftest hel-test-whitelist-file-unwritable ()
  "A whitelist file that cannot be written does not signal an error."
  (hel-test-with-buffer ""
    (let ((hel-whitelist-file (expand-file-name
                               "no/such/dir/hel-multiple-cursors"
                               temporary-file-directory))
          (inhibit-message t))
      (hel-save-whitelists-into-file)
      (should-not (file-exists-p hel-whitelist-file)))))

;;; Regexp

(ert-deftest hel-test-pcre-to-elisp ()
  "An invalid PCRE converts to nil, not to the error message."
  (let ((inhibit-message t))
    (let ((hel-use-pcre-regex t))
      (should (equal "a\\{2\\}" (hel-pcre-to-elisp "a{2}")))
      (should-not (hel-pcre-to-elisp "foo(bar"))
      (should (equal "" (hel-pcre-to-elisp ""))))
    (let ((hel-use-pcre-regex nil))
      (should (equal "foo(bar" (hel-pcre-to-elisp "foo(bar"))))))

;;; Keymaps

(define-derived-mode hel-test-mode fundamental-mode "Hel-Test")

(ert-deftest hel-test-first-state-binding-in-live-buffer ()
  "The first state binding added to a keymap works in existing buffers."
  (let ((hel-test-mode-map (make-sparse-keymap)))
    (hel-test-with-buffer ""
      (hel-test-mode)
      (hel-switch-state 'normal)
      (hel--post-command-hook)
      (should-not (eq 'hel-test--cmd (key-binding "Q")))
      (hel-keymap-set hel-test-mode-map :state 'normal "Q" #'hel-test--cmd)
      (hel--post-command-hook)
      (should (eq 'hel-test--cmd (key-binding "Q")))
      ;; A different state.
      (hel-keymap-set hel-test-mode-map :state 'insert "C-c q" #'hel-test--cmd)
      (hel-switch-state 'insert)
      (should (eq 'hel-test--cmd (key-binding (kbd "C-c q")))))))

;;; Initial state

(defmacro hel-test-with-state-properties (&rest body)
  "Run BODY and restore the `:modes' of every Hel state afterwards."
  (declare (indent 0) (debug t))
  `(let ((saved (mapcar (lambda (elt)
                          (cons (car elt)
                                (copy-sequence (plist-get (cdr elt) :modes))))
                        hel-state-properties)))
     (unwind-protect (progn ,@body)
       (setq hel-state-properties
             (cl-remove-if-not (lambda (elt) (assq (car elt) saved))
                               hel-state-properties))
       (pcase-dolist (`(,state . ,modes) saved)
         (setf (hel-state-property state :modes) modes)))))

(ert-deftest hel-test-set-initial-state ()
  "`hel-set-initial-state' accepts lists, removes with nil, rejects typos."
  (hel-test-with-state-properties
    (hel-set-initial-state 'hel-test-mode 'emacs)
    (should (eq 'emacs (hel-initial-state-for-mode 'hel-test-mode)))
    (hel-set-initial-state '(hel-test-mode hel-test-other-mode) 'insert)
    (should (eq 'insert (hel-initial-state-for-mode 'hel-test-mode)))
    (should (eq 'insert (hel-initial-state-for-mode 'hel-test-other-mode)))
    (should-not (memq 'hel-test-mode (hel-state-property 'emacs :modes)))
    (hel-set-initial-state 'hel-test-mode nil)
    (should-not (hel-initial-state-for-mode 'hel-test-mode))
    (should-error (hel-set-initial-state 'hel-test-mode 'motion)
                  :type 'user-error)
    (should-not (hel-state-p 'motion))))

(define-derived-mode hel-test-child-mode hel-test-mode "Hel-Test-Child")
(define-derived-mode hel-test-sibling-mode fundamental-mode "Hel-Test-Sibling")
(defalias 'hel-test-alias-mode #'hel-test-child-mode)

(ert-deftest hel-test-initial-state-follows-parents ()
  "The state of a mode applies to derived modes, extra parents and aliases."
  (hel-test-with-state-properties
    (hel-set-initial-state 'hel-test-mode 'emacs)
    (should-not (hel-initial-state-for-mode 'hel-test-child-mode))
    (should (eq 'emacs (hel-initial-state-for-mode 'hel-test-child-mode t)))
    (should (eq 'emacs (hel-initial-state-for-mode 'hel-test-alias-mode t)))
    (hel-set-initial-state 'hel-test-child-mode 'insert)
    (should (eq 'insert (hel-initial-state-for-mode 'hel-test-child-mode t)))
    (should (eq 'insert (hel-initial-state-for-mode 'hel-test-alias-mode)))
    (should (eq 'emacs (hel-initial-state-for-mode 'hel-test-mode t)))
    (should-not (hel-initial-state-for-mode 'hel-test-sibling-mode t))
    (when (fboundp 'derived-mode-add-parents)
      (unwind-protect
          (progn
            (derived-mode-add-parents 'hel-test-sibling-mode '(hel-test-mode))
            (should (eq 'emacs (hel-initial-state-for-mode
                                'hel-test-sibling-mode t))))
        (derived-mode-add-parents 'hel-test-sibling-mode nil)))))

(ert-deftest hel-test-define-state-keeps-registered-modes ()
  "Evaluating a state definition again keeps the modes registered for it."
  (hel-test-with-state-properties
    (let ((definition '(hel-define-state test
                         "Test state."
                         :modes '(hel-test-mode))))
      (eval definition t)
      (should (equal '(hel-test-mode) (hel-state-property 'test :modes)))
      (hel-set-initial-state 'hel-test-child-mode 'test)
      (eval definition t)
      (should (eq 'test (hel-initial-state-for-mode 'hel-test-mode)))
      (should (eq 'test (hel-initial-state-for-mode 'hel-test-child-mode))))))

;;; Cursor

(ert-deftest hel-test-cursor-type-options-are-live ()
  "Cursor type options take effect when changed after Hel is loaded."
  (let ((normal hel-normal-state-cursor-type)
        (insert hel-insert-state-cursor-type))
    (unwind-protect
        (hel-test-with-buffer ""
          (hel-switch-state 'normal)
          (should (equal cursor-type hel-normal-state-cursor-type))
          ;; Customize interface updates the cursor at once.
          (customize-set-variable 'hel-normal-state-cursor-type 'hollow)
          (should (eq 'hollow cursor-type))
          ;; Plain `setq' is picked up on the next cursor update.
          (setq hel-normal-state-cursor-type '(hbar . 3))
          (hel-update-cursor)
          (should (equal '(hbar . 3) cursor-type))
          (setq hel-insert-state-cursor-type nil)
          (hel-switch-state 'insert)
          (should-not cursor-type))
      (customize-set-variable 'hel-normal-state-cursor-type normal)
      (setq hel-insert-state-cursor-type insert))))

(defvar hel-test--cursor 'hollow)

(ert-deftest hel-test-set-cursor ()
  "`hel-set-cursor' accepts cursor types, variables and functions."
  (hel-test-with-buffer ""
    (hel-set-cursor 'bar)
    (should (eq 'bar cursor-type))
    (hel-set-cursor '(hbar . 2))
    (should (equal '(hbar . 2) cursor-type))
    (hel-set-cursor 'hel-test--cursor)
    (should (eq 'hollow cursor-type))
    (hel-set-cursor (lambda () 'box))
    (should (eq 'box cursor-type))
    ;; A function may return nil to leave the cursor as is,
    ;; and its errors must not escape.
    (hel-set-cursor #'ignore)
    (should (eq 'box cursor-type))
    (let ((inhibit-message t)
          (debug-on-error nil))
      (hel-set-cursor (lambda () (error "Boom"))))
    (should (eq 'box cursor-type))))

(ert-deftest hel-test-main-cursor-color ()
  "The main cursor color is refreshed on graphical frames, with real colors."
  (let ((original (face-attribute 'hel-normal-state-main-cursor :background)))
    (unwind-protect
        (cl-letf* ((background "#123456")
                   ((symbol-function 'face-background)
                    (lambda (&rest _) background))
                   (graphic nil)
                   ((symbol-function 'display-graphic-p)
                    (lambda (&rest _) graphic)))
          ;; Not on a text frame.
          (hel--refresh-main-cursor-color (selected-frame))
          (should (equal original
                         (face-attribute 'hel-normal-state-main-cursor
                                         :background)))
          (setq graphic t)
          (hel--refresh-main-cursor-color (selected-frame))
          (should (equal "#123456"
                         (face-attribute 'hel-normal-state-main-cursor
                                         :background)))
          ;; An unspecified background is ignored.
          (setq background nil)
          (hel--refresh-main-cursor-color (selected-frame))
          (hel--on-theme-change 'some-theme)
          (hel--set-cursor-color nil)
          (should (equal "#123456"
                         (face-attribute 'hel-normal-state-main-cursor
                                         :background))))
      (set-face-attribute 'hel-normal-state-main-cursor nil
                          :background original))))

;;; Mode line

(ert-deftest hel-test-state-mode-line-tags ()
  "State tags come from the user options."
  (should (equal " NORMAL" (hel-state-mode-line-tag 'normal)))
  (should (eq 'hel-normal-state-tag
              (get-text-property 0 'face (hel-state-mode-line-tag 'normal))))
  (should-not (hel-state-mode-line-tag 'emacs))
  (let ((hel-normal-state-tag " <N>")
        (hel-insert-state-tag nil)
        (hel-emacs-state-tag " <E>"))
    (should (equal " <N>" (hel-state-mode-line-tag 'normal)))
    (should-not (hel-state-mode-line-tag 'insert))
    (should (equal " <E>" (hel-state-mode-line-tag 'emacs)))
    (should (eq 'hel-emacs-state-tag
                (get-text-property 0 'face (hel-state-mode-line-tag 'emacs))))))

(ert-deftest hel-test-mode-line-show-state-tag ()
  "`hel-mode-line-show-state-tag' controls the section in `mode-line-format'."
  (let ((section '(hel-local-mode (:eval (hel-state-mode-line-tag))))
        (format (default-value 'mode-line-format))
        (misc mode-line-misc-info))
    (unwind-protect
        (progn
          (let ((hel-mode-line-show-state-tag t))
            (hel-setup-mode-line)
            (should (member section (default-value 'mode-line-format)))
            (hel-setup-mode-line)
            (should (= 1 (cl-count section (default-value 'mode-line-format)
                                   :test #'equal))))
          (let ((hel-mode-line-show-state-tag nil))
            (hel-setup-mode-line)
            (should-not (member section (default-value 'mode-line-format)))
            (should (member '(hel-local-mode hel-mode-line-info)
                            mode-line-misc-info)))
          (hel-setup-mode-line :remove)
          (should (equal format (default-value 'mode-line-format)))
          (should-not (member '(hel-local-mode hel-mode-line-info)
                              mode-line-misc-info)))
      (setq-default mode-line-format format)
      (setq mode-line-misc-info misc))))

;;; C-i and C-m keys

(defun hel-test--read-keys (&rest events)
  "Read a key sequence from EVENTS with the GUI `C-i'/`C-m' translation on."
  (let ((input-decode-map (make-sparse-keymap))
        (unread-command-events events))
    (keymap-set input-decode-map "C-i" #'hel--translate-C-i)
    (keymap-set input-decode-map "C-m" #'hel--translate-C-m)
    (prog1 (key-description (read-key-sequence-vector nil))
      (should-not unread-command-events))))

(ert-deftest hel-test-distinct-C-i-C-m ()
  "`C-i'/`C-m' become `C-<i>'/`C-<m>' only where these keys are bound."
  (let ((map (make-sparse-keymap))
        (hel-mode t))
    (keymap-set map "C-<m>" #'hel-test--cmd)
    (keymap-set map "C-c C-<i>" #'hel-test--cmd)
    (with-temp-buffer
      (save-window-excursion
        (switch-to-buffer (current-buffer))
        ;; Unbound: plain RET / TAB, also after a prefix key.
        (should (equal "RET" (hel-test--read-keys ?\C-m)))
        (should (equal "TAB" (hel-test--read-keys ?\C-i)))
        (should (equal "C-x RET f" (hel-test--read-keys ?\C-x ?\C-m ?f)))
        (use-local-map map)
        ;; Bound: the distinct key.
        (should (equal (key-description [C-m])
                       (hel-test--read-keys ?\C-m)))
        (should (equal (key-description [?\C-c C-i])
                       (hel-test--read-keys ?\C-c ?\C-i)))
        (should (equal "TAB" (hel-test--read-keys ?\C-i)))
        (should (equal "C-x RET f" (hel-test--read-keys ?\C-x ?\C-m ?f)))
        ;; Opt-out, and Hel disabled.
        (let ((hel-want-C-i-C-m-distinct nil))
          (should (equal "RET" (hel-test--read-keys ?\C-m))))
        (let ((hel-mode nil))
          (should (equal "RET" (hel-test--read-keys ?\C-m))))))))

;;; Hel mode

(defmacro hel-test-with-hel-mode (&rest body)
  "Run BODY, then turn `hel-mode' off and restore the global state it touches."
  (declare (indent 0) (debug t))
  `(let ((format (default-value 'mode-line-format))
         (misc mode-line-misc-info)
         (hel--whitelist-file-loaded t))
     (unwind-protect (progn ,@body)
       (hel-mode -1)
       (setq-default mode-line-format format)
       (setq mode-line-misc-info misc))))

(ert-deftest hel-test-mode-restores-scroll-settings ()
  "`hel-mode' restores the user's scroll settings when turned off."
  (let ((scroll-conservatively 7)
        (scroll-margin 3))
    (hel-test-with-hel-mode
      (hel-mode 1)
      (should (= 101 scroll-conservatively))
      (should (= 0 scroll-margin))
      (hel-mode 1)                      ; enabling twice must not lose them
      (hel-mode -1)
      (should (= 7 scroll-conservatively))
      (should (= 3 scroll-margin))
      (let ((hel-manage-scroll-settings nil))
        (hel-mode 1)
        (should (= 7 scroll-conservatively))
        (should (= 3 scroll-margin))
        (hel-mode -1)
        (should (= 7 scroll-conservatively))))))

(ert-deftest hel-test-mode-stops-setting-up-frames ()
  "Turning `hel-mode' off removes its frame hooks."
  (hel-test-with-hel-mode
    (hel-mode 1)
    (should (memq #'hel-setup-terminal-keys after-make-frame-functions))
    (hel-mode -1)
    (should-not (memq #'hel-setup-terminal-keys after-make-frame-functions))
    (should-not (memq #'hel--refresh-main-cursor-color
                      after-make-frame-functions))))

;;; Commands

(ert-deftest hel-test-indent-offset ()
  "`>' and `<' shift by `hel-indent-offset' columns."
  (hel-test-with-buffer "foo\nbar\n"
    (setq-local indent-tabs-mode nil)
    (let ((hel-indent-offset nil)
          (standard-indent 4))
      (hel-indent-right 1)
      (should (equal (buffer-string) "    foo\nbar\n"))
      (hel-indent-right 2)
      (should (equal (buffer-string) "            foo\nbar\n"))
      (hel-indent-left 3)
      (should (equal (buffer-string) "foo\nbar\n")))
    (let ((hel-indent-offset 1))
      (hel-indent-right 1)
      (should (equal (buffer-string) " foo\nbar\n"))
      (hel-indent-left 1))
    (let ((hel-indent-offset (lambda () 2)))
      (hel-set-region (point-min) (point-max))
      (hel-indent-right 1)
      (should (equal (buffer-string) "  foo\n  bar\n")))
    (let ((hel-indent-offset (lambda () 0)))
      (should-error (hel-indent-right 1) :type 'user-error))))

(ert-deftest hel-test-indent-offset-with-tabs ()
  "With `indent-tabs-mode' the default step is `tab-width'."
  (hel-test-with-buffer "foo\n"
    (setq-local indent-tabs-mode t
                tab-width 8)
    (let ((hel-indent-offset nil))
      (hel-indent-right 1)
      (should (equal (buffer-string) "\tfoo\n")))))

(defun hel-test--join-line (content line)
  "Call `hel-join-line' on LINE of a buffer with CONTENT; return the text."
  (hel-test-with-buffer content
    (forward-line (1- line))
    (hel-join-line)
    (buffer-string)))

(ert-deftest hel-test-join-line ()
  "`J' joins the next line and does nothing on the last line."
  (should (equal (hel-test--join-line "a\nb\nc" 1) "a b\nc"))
  (should (equal (hel-test--join-line "a\n  b\n" 1) "a b\n"))
  ;; The last line has nothing to join with.
  (should (equal (hel-test--join-line "a\nb" 2) "a\nb"))
  ;; The final newline is kept.
  (should (equal (hel-test--join-line "a\nb\n" 2) "a\nb\n"))
  (should (equal (hel-test--join-line "a\n" 1) "a\n"))
  ;; A selection of several lines is joined into one.
  (hel-test-with-buffer "a\nb\nc"
    (hel-set-region (point-min) (point-max))
    (hel-join-line)
    (should (equal (buffer-string) "a b c"))))

(ert-deftest hel-test-scroll-commands-multiple-cursors-property ()
  "Scroll commands are declared to run for the main cursor only.
An undeclared command makes Hel ask what to do with multiple cursors."
  (dolist (command '(hel-scroll-line-to-center hel-scroll-line-to-eye-level
                     hel-scroll-line-to-top hel-scroll-line-to-bottom))
    (should (fboundp command))
    (should (plist-member (symbol-plist command) 'multiple-cursors))
    (should-not (get command 'multiple-cursors))))

(ert-deftest hel-test-kill-current-buffer-and-window ()
  "`C-w q' kills the buffer and deletes the window when it can."
  (save-window-excursion
    (delete-other-windows)
    ;; The only window: the buffer is killed, the window stays.
    (let ((buffer (generate-new-buffer "hel-test")))
      (switch-to-buffer buffer)
      (hel-kill-current-buffer-and-window)
      (should-not (buffer-live-p buffer))
      (should (one-window-p)))
    ;; One of two windows is deleted.
    (let ((buffer (generate-new-buffer "hel-test")))
      (select-window (split-window))
      (switch-to-buffer buffer)
      (hel-kill-current-buffer-and-window)
      (should-not (buffer-live-p buffer))
      (should (one-window-p)))
    ;; The window stays when the kill is refused.
    (let ((buffer (generate-new-buffer "hel-test")))
      (unwind-protect
          (progn
            (select-window (split-window))
            (switch-to-buffer buffer)
            (add-hook 'kill-buffer-query-functions #'ignore nil t)
            (hel-kill-current-buffer-and-window)
            (should (buffer-live-p buffer))
            (should (eq (window-buffer) buffer))
            (should-not (one-window-p)))
        (with-current-buffer buffer
          (remove-hook 'kill-buffer-query-functions #'ignore t))
        (kill-buffer buffer)))))

(ert-deftest hel-test-zz-key-follows-the-option ()
  "`hel-want-zz-scroll-to-center' rebinds zz when it is set."
  (let ((value hel-want-zz-scroll-to-center))
    (unwind-protect
        (dolist (state '(normal emacs))
          (let ((map (hel-state-property state :keymap)))
            (setopt hel-want-zz-scroll-to-center t)
            (should (eq (keymap-lookup map "z z") 'hel-scroll-line-to-center))
            (setopt hel-want-zz-scroll-to-center nil)
            (should (eq (keymap-lookup map "z z")
                        'hel-scroll-line-to-eye-level))))
      (setopt hel-want-zz-scroll-to-center value))))

(ert-deftest hel-test-narrow-indirectly-and-widen ()
  "`zw' returns from a `zn' clone, also when the clone was widened."
  (dolist (widen-clone '(nil t))
    (hel-test-with-buffer "aaa\nbbb\nccc\n"
      (let ((base (current-buffer))
            clone)
        (hel-set-region 1 4)
        (hel-narrow-to-region-indirectly)
        (setq clone (current-buffer))
        (should-not (eq clone base))
        (should (equal (buffer-string) "aaa"))
        (when widen-clone (widen))
        (hel-widen-indirectly-narrowed)
        (should (eq (current-buffer) base))
        (should-not (buffer-live-p clone))
        ;; Not narrowed and not a clone: nothing to widen.
        (should-error (hel-widen-indirectly-narrowed) :type 'user-error)))))

(ert-deftest hel-test-narrow-indirectly-with-multiple-cursors ()
  "`zn' narrows to the main selection and removes the other cursors."
  (hel-test-with-buffer "aaa\nbbb\nccc\n"
    (let ((base (current-buffer)))
      (hel-set-region 1 4)
      (hel-create-fake-cursor 12 9)
      (hel-multiple-cursors-mode 1)
      (should-not (get 'hel-narrow-to-region-indirectly 'multiple-cursors))
      (hel-narrow-to-region-indirectly)
      (should (equal (buffer-string) "aaa"))
      (should-not hel-multiple-cursors-mode)
      (should-not (hel-all-fake-cursors))
      (hel-widen-indirectly-narrowed)
      (should (eq (current-buffer) base))
      (should-not hel-multiple-cursors-mode))))

(ert-deftest hel-test-case-commands-at-buffer-end ()
  "The case commands stop at the end of the buffer instead of failing."
  (hel-test-with-buffer "abc"
    (goto-char (point-max))
    (hel-invert-case)
    (should (equal (buffer-string) "abc"))
    (goto-char 2)
    (hel-upcase 5)
    (should (equal (buffer-string) "aBC"))
    (should (= (point) 2))
    (goto-char 1)
    (hel-upcase 1)
    (hel-downcase 9)
    (should (equal (buffer-string) "abc"))
    (hel-invert-case)
    (should (equal (buffer-string) "Abc"))))

(ert-deftest hel-test-editing-commands-check-read-only ()
  "Editing commands fail in a read-only buffer before they prompt."
  (hel-test-with-buffer "foo"
    (setq buffer-read-only t)
    (cl-letf (((symbol-function 'read-char)
               (lambda (&rest _) (error "Prompted in a read-only buffer"))))
      (dolist (command '(hel-surround hel-surround-delete hel-surround-change
                         hel-indent-left hel-indent-right
                         hel-add-blank-line-below hel-add-blank-line-above
                         hel-align-selections
                         hel-rotate-selections-content-forward
                         hel-rotate-selections-content-backward))
        (should-error (call-interactively command) :type 'buffer-read-only)))))

;;; Search

(ert-deftest hel-test-construct-search-pattern-at-buffer-boundaries ()
  "`*' works on a multi-line selection that touches a buffer boundary."
  (dolist (point-at-start '(t nil))
    (hel-test-with-buffer "foo bar\nbaz qux\n"
      (if point-at-start
          (hel-set-region (point-max) (point-min))
        (hel-set-region (point-min) (point-max)))
      (hel-construct-search-pattern)
      (should (equal (get-register ?/) "\\bfoo bar\nbaz qux\n")))))

(ert-deftest hel-test-construct-search-pattern-word-boundaries ()
  "`*' adds a word boundary only where the selection ends a word."
  (hel-test-with-buffer "foo foobar"
    (hel-set-region 1 4)
    (hel-construct-search-pattern)
    (should (equal (get-register ?/) "\\bfoo\\b"))
    (hel-set-region 5 8)
    (hel-construct-search-pattern)
    (should (equal (get-register ?/) "\\bfoo"))
    (hel-set-region 8 11)
    (hel-construct-search-pattern)
    (should (equal (get-register ?/) "bar\\b"))))

(ert-deftest hel-test-search-register-is-a-character ()
  "The search register is keyed by a character, like any other register.
Commands that sort `register-alist' fail on a non-character key."
  (let ((register-alist nil))
    (hel-test-with-buffer "foo bar foo"
      (hel-set-region 1 4)
      (hel-construct-search-pattern)
      (set-register ?a "bar")
      (should (equal (get-register ?/) "\\bfoo\\b"))
      (should (cl-every #'characterp (mapcar #'car register-alist)))
      (should (equal (hel-last-search-pattern)
                     (hel-pcre-to-elisp "\\bfoo\\b"))))))

(ert-deftest hel-test-search-next-invalid-pattern ()
  "`n' reports a pattern that is not a valid regexp."
  (let ((register-alist nil))
    (hel-test-with-buffer "foo( bar"
      (set-register ?/ "foo(")
      (let ((hel-use-pcre-regex t))
        (should (equal (cadr (should-error (hel-search-next 1)
                                           :type 'user-error))
                       "Invalid search pattern: foo(")))
      ;; A pattern that only Emacs rejects finds nothing.
      (let ((hel-use-pcre-regex nil))
        (set-register ?/ "foo\\(")
        (should-not (hel-search "foo\\("))
        (should-not (car (hel-matches-in-region "foo\\(" 1 (point-max))))))))

(defun hel-test--region ()
  "Return the bounds of the active region as a list (BEG END)."
  (and (use-region-p)
       (list (region-beginning) (region-end))))

(ert-deftest hel-test-search-next-feedback ()
  "`n' and `N' report a wrapped search and a pattern without matches."
  (let ((register-alist nil)
        (hel-search-wrap-message t)
        last-message)
    (cl-letf (((symbol-function 'message)
               (lambda (format-string &rest args)
                 (setq last-message
                       (and format-string
                            (apply #'format-message format-string args))))))
      (hel-test-with-buffer "foo bar foo"
        (cl-flet ((search (count)
                    (setq last-message nil)
                    (hel-search-next count)
                    (list (region-beginning) (region-end) last-message)))
          (set-register ?/ "foo")
          (should (equal (search 1) '(1 4 nil)))
          (should (equal (search 1) '(9 12 nil)))
          (should (equal (search 1)
                         '(1 4 "Search wrapped around the buffer")))
          (should (equal (search -1)
                         '(9 12 "Search wrapped around the buffer")))
          (should (equal (search -1) '(1 4 nil)))
          (let ((hel-search-wrap-message nil))
            (should (equal (search -1) '(9 12 nil))))
          (set-register ?/ "nomatch")
          (should (equal (cadr (should-error (search 1) :type 'user-error))
                         "No matches for: nomatch"))
          (should (equal (hel-test--region) '(9 12))))))))

(ert-deftest hel-test-search-case ()
  "`hel-search-case' controls the case sensitivity of the search."
  (let ((register-alist nil))
    (hel-test-with-buffer "foo Foo"
      (cl-flet ((next (pattern)
                  (goto-char (point-min))
                  (deactivate-mark)
                  (set-register ?/ pattern)
                  (hel-search-next 1)
                  (hel-test--region)))
        (let ((hel-search-case nil)
              (case-fold-search t))
          (should (equal (next "Foo") '(1 4))))
        (let ((hel-search-case nil)
              (case-fold-search nil))
          (should (equal (next "Foo") '(5 8))))
        (let ((hel-search-case 'smart))
          (should (equal (next "Foo") '(5 8)))
          (should (equal (next "foo") '(1 4)))
          ;; An escape sequence is not an uppercase letter.
          (should (equal (next "foo\\W") '(1 5))))
        (let ((hel-search-case 'sensitive)
              (case-fold-search t))
          (should (equal (next "Foo") '(5 8))))
        (let ((hel-search-case 'insensitive)
              (case-fold-search nil))
          (should (equal (next "FOO") '(1 4))))))))

(ert-deftest hel-test-search-case-in-strings ()
  "`K' and `M-K' match the selections according to `hel-search-case'."
  (let ((hel-search-case 'smart))
    (should (hel-search--string-match-p "foo" "a Foo"))
    (should-not (hel-search--string-match-p "Foo" "a foo")))
  (let ((hel-search-case 'sensitive))
    (should-not (hel-search--string-match-p "foo" "a Foo")))
  (should-not (hel-search--string-match-p "foo\\(" "foo(")))

(defun hel-test--find-char (command char count)
  "Call COMMAND with COUNT answering its prompt with CHAR; return point."
  (cl-letf (((symbol-function 'read-char) (lambda (&rest _) char))
            ((symbol-function 'set-transient-map) #'ignore))
    (let ((inhibit-message t))
      (funcall command count)))
  (prog1 (point)
    (remove-overlays)))

(ert-deftest hel-test-find-char-count ()
  "`f', `F', `t' and `T' move to the COUNT-th occurrence."
  (let ((hel-find-char-scope 'buffer))
    (hel-test-with-buffer "a.b.c.d"
      (should (= (hel-test--find-char #'hel-find-char-forward ?. 1) 3))
      (goto-char 1)
      (should (= (hel-test--find-char #'hel-find-char-forward ?. 3) 7))
      (goto-char 1)
      (should (= (hel-test--find-char #'hel-till-char-forward ?. 2) 4))
      (goto-char (point-max))
      (should (= (hel-test--find-char #'hel-find-char-backward ?. 2) 4))
      (goto-char (point-max))
      (should (= (hel-test--find-char #'hel-till-char-backward ?. 2) 5))
      ;; A count past the last occurrence stops on the last one.
      (goto-char 1)
      (should (= (hel-test--find-char #'hel-find-char-forward ?. 9) 7))
      ;; The same for `t' and `T', which step over a char before searching.
      (goto-char 1)
      (should (= (hel-test--find-char #'hel-till-char-forward ?. 9) 6))
      (goto-char (point-max))
      (should (= (hel-test--find-char #'hel-till-char-backward ?. 9) 3))
      ;; Nothing to find: point stays.
      (goto-char 1)
      (should (= (hel-test--find-char #'hel-find-char-forward ?z 1) 1))
      (goto-char 1)
      (should (= (hel-test--find-char #'hel-till-char-forward ?z 1) 1))
      (goto-char (point-max))
      (should (= (hel-test--find-char #'hel-till-char-backward ?z 1) 8))
      ;; No error at the ends of the buffer.
      (should (= (hel-test--find-char #'hel-till-char-forward ?. 1) 8))
      (goto-char 1)
      (should (= (hel-test--find-char #'hel-till-char-backward ?. 1) 1)))))

(ert-deftest hel-test-find-char-scope ()
  "`hel-find-char-scope' bounds the search of `f', `F', `t' and `T'."
  (hel-test-with-buffer "ab\ncd\n"
    (let ((hel-find-char-scope 'line))
      (should (= (hel-test--find-char #'hel-find-char-forward ?d 1) 1))
      (should (= (hel-test--find-char #'hel-find-char-forward ?b 1) 3))
      ;; `t' at the end of a line does not look into the next line,
      (should (= (hel-test--find-char #'hel-till-char-forward ?d 1) 3))
      ;; nor `T' at the start of a line into the previous one.
      (goto-char 4)
      (should (= (hel-test--find-char #'hel-till-char-backward ?a 1) 4))
      (should (= (hel-test--find-char #'hel-find-char-backward ?a 1) 4))
      (should (= (hel-test--find-char #'hel-till-char-forward ?d 1) 5)))
    (goto-char 1)
    (let ((hel-find-char-scope 'buffer))
      (should (= (hel-test--find-char #'hel-find-char-forward ?d 1) 6)))))

(ert-deftest hel-test-find-char-max-hints ()
  "`hel-find-char-max-hints' limits the number of hints."
  (hel-test-with-buffer "a.b.c.d.e"
    (let ((hel-find-char-scope 'line))
      (let ((hel-find-char-max-hints 2))
        (should (length= (hel-find-char--highlight "\\." 1) 2)))
      (let ((hel-find-char-max-hints 0))
        (should-not (hel-find-char--highlight "\\." 1)))
      (let ((hel-find-char-max-hints 16))
        (should (length= (hel-find-char--highlight "\\." 1) 4))))))

;;; Keybindings

(ert-deftest hel-test-jump-keys-for-terminals ()
  "The mark ring jumps have keys that every terminal can send."
  (let ((map (hel-state-property 'normal :keymap)))
    (should (eq (keymap-lookup map "[ j") 'hel-backward-mark-ring))
    (should (eq (keymap-lookup map "] j") 'hel-forward-mark-ring))
    (should (eq (keymap-lookup map "[ J") 'hel-backward-global-mark-ring))
    (should (eq (keymap-lookup map "] J") 'hel-forward-global-mark-ring))))

;;; Integration

(ert-deftest hel-test-wdired-arrow-keys ()
  "In `wdired-mode' <up> moves up and <down> moves down."
  (require 'wdired)
  (let ((map (hel-get-nested-hel-keymap wdired-mode-map 'normal)))
    (should (eq (keymap-lookup map "<up>") 'wdired-previous-line))
    (should (eq (keymap-lookup map "<down>") 'wdired-next-line))
    (should (eq (keymap-lookup map "k") 'wdired-previous-line))
    (should (eq (keymap-lookup map "j") 'wdired-next-line))))

(ert-deftest hel-test-comint-insert-without-process ()
  "The comint variants of i, a, I, A and c work once the process is gone."
  (require 'comint)
  (dolist (command '(hel-comint-insert hel-comint-append
                     hel-comint-insert-line hel-comint-append-line
                     hel-comint-change))
    (hel-test-with-buffer "$ ls\nfoo\n"
      (comint-mode)
      (hel-local-mode 1)
      (should-not (get-buffer-process (current-buffer)))
      (funcall command)
      (should (eq hel-state 'insert)))))

(ert-deftest hel-test-mode-restores-global-settings ()
  "Loading Hel changes no global setting; `hel-mode' restores what it changes."
  (defvar repeat-exit-key)
  (let ((exit-key (bound-and-true-p repeat-exit-key)))
    (unwind-protect
        (progn
          (setq repeat-exit-key nil)
          ;; Hel is loaded, and `hel-mode' is off.
          (should (eq (get 'undo 'repeat-map) 'undo-repeat-map))
          (should (eq (keymap-lookup (current-global-map) "M-<down-mouse-1>")
                      'mouse-drag-secondary))
          (hel-test-with-hel-mode
            (hel-mode 1)
            (hel-mode 1)                ; enabling twice must not lose them
            (should (equal repeat-exit-key "<escape>"))
            (should-not (get 'undo 'repeat-map))
            (should-not (keymap-lookup (current-global-map)
                                       "M-<down-mouse-1>"))
            (hel-mode -1)
            (should-not repeat-exit-key)
            (should (eq (get 'undo 'repeat-map) 'undo-repeat-map))
            (should (eq (keymap-lookup (current-global-map)
                                       "M-<down-mouse-1>")
                        'mouse-drag-secondary))
            ;; The user's own exit key is kept.
            (setq repeat-exit-key "RET")
            (hel-mode 1)
            (should (equal repeat-exit-key "RET"))
            (hel-mode -1)
            (should (equal repeat-exit-key "RET"))))
      (setq repeat-exit-key exit-key))))

(ert-deftest hel-test-magit-blame-restores-initial-state ()
  "Leaving `magit-blame-mode' restores the initial state of the buffer."
  (defvar magit-blame-mode)
  (dolist (mode '(text-mode special-mode))
    (hel-test-with-buffer "foo"
      (funcall mode)
      (hel-local-mode 1)
      (let ((initial hel-state)
            (magit-blame-mode t))
        (hel-magit-blame-h)
        (should (eq hel-state 'emacs))
        (setq magit-blame-mode nil)
        (hel-magit-blame-h)
        (should (eq hel-state initial))))))

;;; Documentation

(defconst hel-test--directory
  (file-name-directory (or load-file-name buffer-file-name))
  "Directory of this file.")

(ert-deftest hel-test-customization-doc-is-in-sync ()
  "docs/customization.org names only existing symbols and all user options."
  (let ((file (expand-file-name
               "../docs/customization.org"
               hel-test--directory))
        documented unknown missing)
    (with-temp-buffer
      (insert-file-contents file)
      (while (re-search-forward "~\\(hel-[^~ ]+\\)~" nil t)
        (cl-pushnew (intern (match-string 1)) documented)))
    (dolist (symbol documented)
      (unless (or (boundp symbol) (fboundp symbol) (facep symbol))
        (push symbol unknown)))
    (should-not unknown)
    (mapatoms
     (lambda (symbol)
       (when (and (string-prefix-p "hel-" (symbol-name symbol))
                  (custom-variable-p symbol)
                  (not (memq symbol documented))
                  ;; Hooks of the minor modes.
                  (not (string-suffix-p "-hook" (symbol-name symbol)))
                  ;; Obsolete options are not documented.
                  (not (get symbol 'byte-obsolete-variable)))
         (push symbol missing))))
    (should-not missing)))

(ert-deftest hel-test-C-hjkl-option-is-obsolete ()
  "`hel-want-C-hjkl-keys' is read nowhere, so it is marked obsolete."
  (should (get 'hel-want-C-hjkl-keys 'byte-obsolete-variable)))

(provide 'hel-test)
;;; hel-test.el ends here
