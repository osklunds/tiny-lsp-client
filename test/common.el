;;; -*- lexical-binding: t; -*-

;; Copyright (C) 2025-2026 Oskar Lundström

;; This file is part of tiny-lsp-client.

;; tiny-lsp-client is free software: you can redistribute it and/or modify it
;; under the terms of the GNU General Public License as published by the Free
;; Software Foundation, either version 3 of the License, or (at your option) any
;; later version.

;; tiny-lsp-client is distributed in the hope that it will be useful, but
;; WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY or
;; FITNESS FOR A PARTICULAR PURPOSE. See the GNU General Public License for more
;; details.

;; You should have received a copy of the GNU General Public License along with
;; tiny-lsp-client. If not, see <https:;;www.gnu.org/licenses/>.


;; -----------------------------------------------------------------------------
;; Helpers
;; -----------------------------------------------------------------------------

(require 'ert)

(setq load-prefer-newer t)

;; See https://wiki.nixos.org/wiki/C
(defconst clangd-cmd "clangd --query-driver=/nix/store/*/bin/clang++")

(defun assert-equal (exp act &optional label)
  (when (not (equal exp act))
    (message "")
    (message "")
    (message "")
    (message "-----------------------------------------------------------------------------")
    (message "Assert failed. label: '%s'" label)
    (message "Exp: '%S'" exp)
    (message "Act: '%S'" act)
    (message "-----------------------------------------------------------------------------")
    (message "")
    (message "")
    (message "")
    (sleep-for 1)
    )
  (should (equal exp act)))

(defun assert-not (act &optional label)
  (assert-equal nil act label))

(defun assert (act &optional label)
  (assert-equal t (not (not act)) label))

(cl-defmacro assert-error (exp-msg &rest expr)
  (declare (indent defun))
  `(assert-equal ,exp-msg
                 (cadr (should-error ,@expr :type 'error))))

(cl-defmacro assert-error-label (exp-msg label &rest expr)
  (declare (indent defun))
  `(assert-equal ,exp-msg
                 (cadr (should-error ,@expr :type 'error))
                 ,label))

(cl-defmacro run-until (times sleep &rest expr)
  (declare (indent defun))
  `(run-until-1 ,times ,sleep (lambda () ,@expr)))

(defun run-until-1 (times sleep fun)
  (message "run-until %s %s" times sleep)
  (if (= times 0)
      (funcall fun)
    (condition-case err
        (let* ((message-log-max nil)
               (inhibit-message t))
          (funcall fun))
      (error
       (message "%s" (error-message-string err))
       (sleep-for sleep)
       (run-until-1 (1- times) sleep fun)))))

(defun run-shell-command (command &rest components)
  (message "-----------------------------------------------------------------------------")
  (message "Running command '%s'" command)
  (let* ((default-directory (apply 'relative-repo-root components))
         (code (with-temp-buffer
                 (let ((code (call-process-shell-command command nil t)))
                   (message (string-replace "%" "%%" (buffer-string)))
                   code)))
         (label (format "Command %s" command)))
    (assert-equal 0 code label))
  (message "Finished command '%s'" command)
  (message "-----------------------------------------------------------------------------")
  )

(defun non-interactive-xref-find-definitions ()
  (let ((xref-prompt-for-identifier nil))
    (call-interactively 'xref-find-definitions)))

(defun get-tlc-collection-fun ()
  (pcase (funcall (car completion-at-point-functions))
    (`(,start ,end ,collection . ,props)
     ;; todo: add tests that check bounds
     collection
     )
    (_ (error "bad match"))
    ))

(defun enable-all-tlc-features ()
  (add-hook 'xref-backend-functions 'tlc-xref-backend nil t)
  (add-hook 'completion-at-point-functions 'tlc-completion-at-point nil t)
  (add-hook 'eldoc-documentation-functions #'tlc-eldoc-function nil t))

;; Since this should always be 0, it's hard to know if working properly
(defun number-of-too-big-id ()
  (count-in-log-file "too big id"))

(defun number-of-did-open ()
  (count-in-log-file "\"method\": \"textDocument/didOpen\","))

(defun number-of-did-close ()
  (count-in-log-file "\"method\": \"textDocument/didClose\","))

(defun number-of-did-change-both-types ()
  (count-in-log-file "\"method\": \"textDocument/didChange\","))

(defun number-of-did-change ()
  "In most cases, there should be no full type changes."
  (assert-equal (number-of-did-change-incremental) (number-of-did-change-both-types))
  (number-of-did-change-incremental))

(defun number-of-did-change-full ()
  (- (number-of-did-change-both-types) (number-of-did-change-incremental)))

(defun number-of-did-change-incremental ()
  ;; todo: make it more unique
  (count-in-log-file "\"range\": {"))

(defun number-of-completion-requests ()
  (count-in-log-file "\"method\": \"textDocument/completion\","))

(defun number-of-hover-requests ()
  (count-in-log-file "\"method\": \"textDocument/hover\","))

(defun number-of-null-results ()
  (count-in-log-file "\"result\": null"))

(defun number-of-top-level-fails ()
  (count-in-log-file "lisp_function_in_rust failed, error message:"))

(defun number-of-non-local-exit ()
  (count-in-log-file "non local exit:"))

(defun count-in-log-file (pattern)
  (string-to-number (shell-command-to-string
                     (concat "cat " log-file-name " | grep "
                             (shell-quote-argument pattern)" | wc -l"))))

(defun current-buffer-string ()
  (buffer-substring-no-properties (point-min) (point-max)))

(defun tlc-dev-find-root-function ()
  "Special root finder used for developing tiny-lsp-client itself. Finds the
nested projects inside the test directory as separate projects."
  (if (string-match "tiny-lsp-client/test/[^/]+/" default-directory)
      (let* ((match (match-string 0 default-directory))
             (prefix (car (split-string default-directory match))))
        (concat prefix match))
    (tlc-find-root-default-function)))

(defun get-eldoc-msg ()
  (cl-letf* ((eldoc-echo-area-use-multiline-p t)
             (max-mini-window-height 100)
             (msg nil)
             ((symbol-function 'eldoc--message) (lambda (string) (setq msg string)))
             ((symbol-function 'frame-height) (lambda () 100)))
    (eldoc-print-current-symbol-info t)
    msg)
  )

;; -----------------------------------------------------------------------------
;; Test case framework
;; -----------------------------------------------------------------------------

(defvar log-file-name 'not-set
  "Set before running a test case, because each test case has its own log file
  name.")

(defvar test-file-name 'not-set
  "Name of the .el file with test cases. Needs to be set when loading
this common file. Is used to differentiate log file names.")

(defun set-log-file-name (test-case-name)
  (assert-equal t (stringp test-file-name) "test-file-name")
  (setq log-file-name (relative-repo-root
                       "test"
                       "logs"
                       (format "%s-%s.log" test-file-name test-case-name)))
  (delete-file log-file-name)
  (customize-set-variable 'tlc-log-file log-file-name)
  )

(defun before-each-test (test-case-name)
  (setq create-lockfiles nil)
  (cleanup-previous-test)
  (message "Running test case: '%s'" test-case-name)
  (set-log-file-name test-case-name)
  (customize-set-variable 'tlc-find-root-function #'tlc-dev-find-root-function)
  
  (customize-set-variable 'tlc-before-start-server-hook nil)
  (customize-set-variable 'tlc-after-start-server-hook nil)
  )

(defun after-each-test (test-case-name)
  ;; run-until unfortunetly hides faults.
  ;; This fault happened for erlang-langauge-platform, so check for it like this.
  (assert-equal 0 (number-of-too-big-id) "too big id")
  )

(defun cleanup-previous-test ()
  ;; One drawback of running in the same emacs instance with ERT is that
  ;; this clean up in the end is needed.

  (customize-set-variable 'tlc-max-log-entry-len-bytes 2000)

  (while (tlc-info)
    (cl-letf (((symbol-function 'completing-read)
               (lambda (_ collection &rest _)
                 (nth 0 collection))))
      (tlc-stop-server)
      ;; Avoid race where tlc-info returns the stopping server but
      ;; then not found in collection
      ;; todo: fix in tiny-lsp-client
      (sleep-for 0.1)))

  (dolist (buffer (buffer-list))
    (tlc-mode -1)
    ;; If Messages is killed, "Marker not found error" happens
    (unless (string-match-p "Messages" (with-current-buffer buffer (buffer-name)))
      (kill-buffer buffer)))

  ;; Without this, jdtls fails to start. It is strange but the aim of this
  ;; project is not to have a proper jdtls setup, just need to test the bare
  ;; minimum.
  (dolist (file '(".classpath" ".project" ".settings" "target"))
    (let* ((path (relative-repo-root "test" "jdtls" "my-app" file)))
      (ignore-errors (delete-file path))
      (ignore-errors (delete-directory path))))
  )

(cl-defmacro tlc-deftest (name () &rest body)
  (declare (indent defun))
  `(progn
     (ert-deftest ,name ()
       (before-each-test ',name)
       ,@body
       (after-each-test ',name)
       )))

(defun cargo-target-dir ()
  (if-let* ((dir (getenv "CARGO_TARGET_DIR")))
      dir
    (relative-repo-root "target")))

(defun debug-rust-module ()
  (concat (cargo-target-dir) "/debug/libtiny_lsp_client.so"))

(defun release-rust-module ()
  (concat (cargo-target-dir) "/release/libtiny_lsp_client.so"))

(defun common-setup ()
  (setq debug-on-error t)
  (require 'tlc-rust (debug-rust-module))
  (require 'tiny-lsp-client (relative-repo-root "tiny-lsp-client"))

  (add-hook 'tlc-mode-hook 'enable-all-tlc-features)
  (customize-set-variable 'tlc-find-root-function 'tlc-dev-find-root-function)

  (customize-set-variable 'tlc-log-io t)
  (customize-set-variable 'tlc-log-stderr t)
  (customize-set-variable 'tlc-log-rust-debug t)
  (customize-set-variable 'tlc-log-emacs-debug t)
  (customize-set-variable 'tlc-log-to-stdio nil)
  (customize-set-variable 'tlc-debug-on-error t)

  (add-to-list 'tlc-server-cmds
               `(c++-mode . ,clangd-cmd))

  )
