;; init-elisp.el --- Initialize Emacs Lisp configurations.	-*- lexical-binding: t -*-

;; Copyright (C) 2006-2026 Vincent Zhang

;; Author: Vincent Zhang <seagle0128@gmail.com>
;; URL: https://github.com/seagle0128/.emacs.d

;; This file is not part of GNU Emacs.
;;
;; This program is free software; you can redistribute it and/or
;; modify it under the terms of the GNU General Public License as
;; published by the Free Software Foundation; either version 3, or
;; (at your option) any later version.
;;
;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the GNU
;; General Public License for more details.
;;
;; You should have received a copy of the GNU General Public License
;; along with this program; see the file COPYING.  If not, write to
;; the Free Software Foundation, Inc., 51 Franklin Street, Fifth
;; Floor, Boston, MA 02110-1301, USA.
;;

;;; Commentary:
;;
;; Emacs Lisp configurations.
;;

;;; Code:

;; Emacs lisp mode
(use-package elisp-mode
  :ensure nil
  :defines elisp-scope-unsafe-macros
  :config
  ;; Syntax highlighting of known Elisp symbols
  (if (boundp 'elisp-fontify-semantically)
      ;; Built into Emacs 31+
      (progn
        (setq elisp-fontify-semantically t)
        (with-eval-after-load 'elisp-scope
          (add-to-list 'elisp-scope-unsafe-macros 'defhydra)))
    (use-package highlight-defined
      :hook (emacs-lisp-mode inferior-emacs-lisp-mode)))

  (with-no-warnings
    ;; Align indent keywords
    ;; @see https://emacs.stackexchange.com/questions/10230/how-to-indent-keywords-aligned
    (defun my/lisp-indent-function (indent-point state)
      "This function is the normal value of the variable `lisp-indent-function'.
The function `calculate-lisp-indent' calls this to determine
if the arguments of a Lisp function call should be indented specially.

INDENT-POINT is the position at which the line being indented begins.
Point is located at the point to indent under (for default indentation);
STATE is the `parse-partial-sexp' state for that position.

If the current line is in a call to a Lisp function that has a non-nil
property `lisp-indent-function' (or the deprecated `lisp-indent-hook'),
it specifies how to indent.  The property value can be:

* `defun', meaning indent `defun'-style
  \(this is also the case if there is no property and the function
  has a name that begins with \"def\", and three or more arguments);

* an integer N, meaning indent the first N arguments specially
  (like ordinary function arguments), and then indent any further
  arguments like a body;

* a function to call that returns the indentation (or nil).
  `lisp-indent-function' calls this function with the same two arguments
  that it itself received.

This function returns either the indentation to use, or nil if the
Lisp function does not specify a special indentation."
      (let ((normal-indent (current-column))
            (orig-point (point)))
        (goto-char (1+ (elt state 1)))
        (parse-partial-sexp (point) calculate-lisp-indent-last-sexp 0 t)
        (cond
         ;; car of form doesn't seem to be a symbol, or is a keyword
         ((and (elt state 2)
               (or (not (looking-at "\\sw\\|\\s_"))
                   (looking-at ":")))
          (if (not (> (save-excursion (forward-line 1) (point))
                      calculate-lisp-indent-last-sexp))
              (progn (goto-char calculate-lisp-indent-last-sexp)
                     (beginning-of-line)
                     (parse-partial-sexp (point)
                                         calculate-lisp-indent-last-sexp 0 t)))
          ;; Indent under the list or under the first sexp on the same
          ;; line as calculate-lisp-indent-last-sexp.  Note that first
          ;; thing on that line has to be complete sexp since we are
          ;; inside the innermost containing sexp.
          (backward-prefix-chars)
          (current-column))
         ((and (save-excursion
                 (goto-char indent-point)
                 (skip-syntax-forward " ")
                 (not (looking-at ":")))
               (save-excursion
                 (goto-char orig-point)
                 (looking-at ":")))
          (save-excursion
            (goto-char (+ 2 (elt state 1)))
            (current-column)))
         (t
          (let ((function (buffer-substring (point)
                                            (progn (forward-sexp 1) (point))))
                method)
            (setq method (or (function-get (intern-soft function)
                                           'lisp-indent-function)
                             (get (intern-soft function) 'lisp-indent-hook)))
            (cond ((or (eq method 'defun)
                       (and (null method)
                            (length> function 3)
                            (string-match "\\`def" function)))
                   (lisp-indent-defform state indent-point))
                  ((integerp method)
                   (lisp-indent-specform method state
                                         indent-point normal-indent))
                  (method
                   (funcall method indent-point state))))))))

    (setq lisp-indent-function #'my/lisp-indent-function)))

;; Interactive macro expander
(use-package macrostep
  :bind (:map emacs-lisp-mode-map
         ("C-c e" . macrostep-expand)
         :map lisp-interaction-mode-map
         ("C-c e" . macrostep-expand)))

(use-package help-mode
  :ensure nil
  :hook (help-mode . cursor-sensor-mode)
  :bind (:map help-mode-map
         ("r" . remove-hook-at-point))
  :config
  (with-no-warnings
    ;; Add remove buttons for advices
    (defun function-advices (function)
      "Return FUNCTION's advices in the order they appear in its docstring."
      (let* ((flist (if (symbolp function)
                        ;; `advice--symbol-function' also returns pending
                        ;; advices of autoloaded functions and strips the
                        ;; `macro' wrapper.
                        (advice--symbol-function function)
                      (let ((f (indirect-function function)))
                        (if (eq 'macro (car-safe f)) (cdr f) f))))
             ;; Emacs 29+ lists `:override' advices first, see
             ;; `advice--make-docstring'.  Call it indirectly because
             ;; `advice--how' doesn't exist on Emacs 28.
             (how-fn (and (fboundp 'advice--how)
                          (symbol-function 'advice--how)))
             advices overrides)
        (while (advice--p flist)
          (let ((advice (advice--car flist)))
            (if (and how-fn (eq (funcall how-fn flist) :override))
                (push advice overrides)
              (push advice advices)))
          (setq flist (advice--cdr flist)))
        (append (nreverse overrides) (nreverse advices))))

    (defun help--update ()
      "Update the help buffer."
      (if (eq major-mode 'helpful-mode)
          (helpful-update)
        (revert-buffer nil t)))

    (defun add-remove-advice-button (advice function)
      (when (and (functionp advice) (symbolp function))
        (let ((inhibit-read-only t)
              (msg (format "Remove advice `%s'" advice)))
          (insert "\t")
          (insert-button
           "Remove"
           'face 'custom-button
           'cursor-sensor-functions `((lambda (&rest _) ,msg))
           'help-echo msg
           'action (lambda (_)
                     (when (yes-or-no-p msg)
                       (message "%s from function `%s'" msg function)
                       (advice-remove function advice)
                       (help--update)))
           'follow-link t))))

    (defun add-button-to-remove-advice (buffer-or-name function)
      "Add a button to remove advice."
      (with-current-buffer buffer-or-name
        (save-excursion
          (goto-char (point-min))
          (let ((ad-list (function-advices function)))
            (while (re-search-forward
                    "^\\(?:This \\(?:function\\|macro\\) has \\)?:[-a-z]+ advice: \\(.*\\)$"
                    nil t)
              ;; `function-advices' returns the advices in the same order as
              ;; the docstring, so consume them one by one.
              (add-remove-advice-button (pop ad-list) function))))))

    (define-advice describe-function-1 (:after (function) advice-remove-button)
      (add-button-to-remove-advice (help-buffer) function))
    (with-eval-after-load 'helpful
      (define-advice helpful-update (:after () advice-remove-button)
        (when helpful--callable-p
          (add-button-to-remove-advice (current-buffer) helpful--sym))))

    ;; Remove hooks
    (defun my/help--variable-buffer (variable)
      "Return the buffer whose value VARIABLE's help page describes."
      (pcase help-xref-stack-item
        (`(describe-variable ,var ,buffer)
         (and (eq var variable) (buffer-live-p buffer) buffer))))

    (defun my/help--list-start (point)
      "Return the start of the outermost list containing POINT."
      (save-excursion
        (goto-char point)
        ;; Point may be inside a string; walk up from the string start.
        (let ((string-start (nth 8 (syntax-ppss))))
          (when string-start (goto-char string-start)))
        (let (start)
          (condition-case nil
              (while t
                (backward-up-list)
                (setq start (point)))
            (scan-error nil))
          start)))

    (defun my/help--printed-object-end (beg)
      "Return the end of the Lisp object printed at BEG."
      (save-excursion
        (goto-char beg)
        (if (looking-at "#<")
            ;; `#<subr ...>' and `#<bytecode ...>' are not readable Lisp.
            (if (search-forward ">" nil t) (point) (point-max))
          (let ((end (scan-sexps (point) 1)))
            ;; Two-char prefixes like `#f', `#[' and `#^[' are scanned as
            ;; their own object; include the following list or vector.
            (goto-char end)
            (while (looking-at "[({[]")
              (setq end (scan-sexps (point) 1))
              (goto-char end))
            end))))

    (defun my/help--normalize-whitespace (string)
      "Collapse whitespace runs in STRING."
      (let ((string (replace-regexp-in-string "\\\\[nrt]" " " string)))
        (replace-regexp-in-string
         "[ \t\n]+" " "
         (replace-regexp-in-string "\\`[ \t\n]+\\|[ \t\n]+\\'" "" string))))

    (defun my/help--help-mode-rep (object)
      "Return OBJECT printed like `help-fns' prints variable values."
      (let ((print-quoted t)
            (print-circle t))
        (let ((rep (cl-prin1-to-string object)))
          (condition-case nil
              (with-temp-buffer
                (insert rep)
                (lisp-data-mode)
                (pp-buffer)
                (buffer-string))
            (error rep)))))

    (defun my/help--helpful-rep (object)
      "Return OBJECT printed like helpful prints hook values."
      (condition-case nil
          (pp-to-string object)
        (error (prin1-to-string object))))

    (defun my/help--printed-like-p (object text)
      "Return non-nil if OBJECT prints like TEXT, ignoring whitespace."
      (let ((text (my/help--normalize-whitespace text)))
        (or (string= text (my/help--normalize-whitespace
                           (my/help--help-mode-rep object)))
            (string= text (my/help--normalize-whitespace
                           (my/help--helpful-rep object))))))

    (defun my/help--hook-function-at (start point value)
      "Return the element of VALUE printed at POINT in the list at START."
      (when (consp value)
        (condition-case nil
            (save-excursion
              (let ((end (1- (scan-sexps start 1)))
                    (index 0)
                    found)
                (goto-char (1+ start))
                (while (< (point) end)
                  (skip-chars-forward " \t\n" end)
                  (if (>= (point) end)
                      (goto-char end)
                    (let* ((item-start (point))
                           (item-end (my/help--printed-object-end item-start))
                           (item (and (<= item-start point)
                                      (<= point item-end)
                                      (buffer-substring-no-properties
                                       item-start item-end))))
                      (when (and item
                                 (my/help--printed-like-p (nth index value) item))
                        (setq found (nth index value)))
                      (setq index (1+ index))
                      (goto-char (max item-end (1+ item-start))))))
                ;; Accept only if the printed list matches VALUE element-wise.
                (when (and (= index (length value)) found)
                  found)))
          (scan-error nil))))

    (defun remove-hook-at-point ()
      "Remove the hook function at point from the hook in the *Help* buffer."
      (interactive)
      (unless (memq major-mode '(help-mode helpful-mode))
        (error "Only for help-mode or helpful-mode"))

      (let* ((position (point))
             (hook (if (eq major-mode 'helpful-mode)
                       (and (boundp 'helpful--sym) helpful--sym)
                     (pcase help-xref-stack-item
                       (`(describe-variable ,var ,_) var))))
             (start (and hook (my/help--list-start position))))
        (unless (and hook start)
          (user-error "No hook function at point"))
        (when (save-excursion
                (goto-char start)
                (re-search-backward (if (eq major-mode 'helpful-mode)
                                        "^Original Value$"
                                      "^Original value was")
                                    nil t))
          (user-error "Cannot remove a function from the original value"))
        (let* ((origin (if (eq major-mode 'helpful-mode)
                           (and (boundp 'helpful--associated-buffer)
                                helpful--associated-buffer)
                         (my/help--variable-buffer hook)))
               (local (and origin
                           (local-variable-p hook origin)
                           (not (and (eq major-mode 'help-mode)
                                     (save-excursion
                                       (goto-char start)
                                       (re-search-backward
                                        "global value is " nil t))))))
               (value (cond (local (buffer-local-value hook origin))
                            ((default-boundp hook) (default-value hook))))
               (func (my/help--hook-function-at start position value)))
          (unless func
            (user-error "No hook function at point"))
          (when (yes-or-no-p (format "Remove %s from %s? " func hook))
            (if local
                (with-current-buffer origin
                  (remove-hook hook func t))
              (remove-hook hook func))
            (help--update)))))))

;; A better *Help* buffer
(use-package helpful
  :bind (([remap describe-function] . helpful-callable)
         ([remap describe-command]  . helpful-command)
         ([remap describe-variable] . helpful-variable)
         ([remap describe-key]      . helpful-key)
         ([remap describe-symbol]   . helpful-symbol)
         :map emacs-lisp-mode-map
         ("C-c C-d"                 . helpful-at-point)
         :map lisp-interaction-mode-map
         ("C-c C-d"                 . helpful-at-point)
         :map helpful-mode-map
         ("C-x K"                   . helpful-kill-buffers)
         ("r"                       . remove-hook-at-point)
         ("b"                       . helpful-previous-helpful-buffer)
         ("f"                       . helpful-next-helpful-buffer))
  :hook (helpful-mode . cursor-sensor-mode)
  :init
  (with-no-warnings
    (defun helpful-previous-helpful-buffer ()
      "Switch to previous helpful buffer."
      (interactive)
      (let ((bufname (buffer-name)))
        (previous-buffer)
        (while (and (not (eq major-mode 'helpful-mode))
                    (not (string= (buffer-name) bufname)))
          (previous-buffer))))

    (defun helpful-next-helpful-buffer ()
      "Switch to next helpful buffer."
      (interactive)
      (let ((bufname (buffer-name)))
        (next-buffer)
        (while (and (not (eq major-mode 'helpful-mode))
                    (not (string= (buffer-name) bufname)))
          (next-buffer))))

    (defun my/helpful-update (fn)
      "Insert back/forward buttons."
      (funcall fn)
      (let ((inhibit-read-only t))
        (goto-char (point-min))
        (insert-text-button "Back" 'action #'helpful-previous-helpful-buffer)
        (insert " / ")
        (insert-text-button "Forward" 'action #'helpful-next-helpful-buffer)
        (insert "\n\n")))
    (advice-add #'helpful-update :around #'my/helpful-update))

  (with-eval-after-load 'apropos
    ;; patch apropos buttons to call helpful instead of help
    (dolist (fun-bt '(apropos-function apropos-macro apropos-command))
      (button-type-put
       fun-bt 'action
       (lambda (button)
         (helpful-callable (button-get button 'apropos-symbol)))))
    (dolist (var-bt '(apropos-variable apropos-user-option))
      (button-type-put
       var-bt 'action
       (lambda (button)
         (helpful-variable (button-get button 'apropos-symbol)))))))

(provide 'init-elisp)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; init-elisp.el ends here
