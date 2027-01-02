;;; -*- lexical-binding: t -*-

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
;; Setup before running test cases
;; -----------------------------------------------------------------------------

(require 'cc-mode)

(add-hook 'java-mode-hook #'tlc-mode)

;; Especially when running tests in parallel, it can timeout with the default
;; value
(customize-set-variable 'tlc-server-start-timeout 10000)

(defvar test-case-root nil)

(defun prepare ()
  ;; Without own copies of the project, jdtls fails to start. It is strange but
  ;; the aim of this project is not to have a proper jdtls setup, just need to
  ;; test the bare minimum.
  (setq test-case-root (relative-repo-root "test" "jdtls" "test-temp-copies" test-case-name))

  (delete-directory test-case-root 'recursive)
  (copy-directory (relative-repo-root "test" "jdtls" "my-app")
                  (file-name-concat test-case-root "my-app") nil 'create-parents)

  (customize-set-variable 'tlc-find-root-function 'tlc-find-root-function-jdtls))

(defun find-src-file-jdtls (file-name)
  (find-file (file-name-concat test-case-root "my-app" "src" "main" "java"
                               "com" "mycompany" "app" file-name)))

(defun tlc-find-root-function-jdtls ()
  test-case-root)

;; -----------------------------------------------------------------------------
;; Test cases
;; -----------------------------------------------------------------------------

(ert-deftest open-a-file-test ()
  (prepare)

  ;; Arrange
  (assert-equal 0 (number-of-did-open))
  (assert-equal 0 (number-of-did-close))

  (assert-not tlc-mode)

  ;; Act
  (find-src-file-jdtls "App.java")

  ;; Assert
  (assert-equal 'java-mode major-mode "java-mode")
  (assert tlc-mode "tlc-mode")

  (assert-equal 1 (number-of-did-open) "open after")
  (assert-equal 0 (number-of-did-close) "close after")
  )

(ert-deftest find-definition-test ()
  (prepare)

  ;; Arrange
  (assert-equal 0 (number-of-did-open))
  (assert-equal 0 (number-of-did-close))

  (find-src-file-jdtls "App.java")

  (assert-equal 1 (number-of-did-open))
  (assert-equal 0 (number-of-did-close))

  (re-search-forward "other" nil nil 2)
  (assert-equal 13 (line-number-at-pos))
  (assert-equal 13 (current-column))

  ;; Act
  (run-until 100 0.1
             (non-interactive-xref-find-definitions))

  ;; Assert
  (assert-equal 7 (line-number-at-pos))
  (assert-equal 23 (current-column))

  (assert-equal 1 (number-of-did-open))
  (assert-equal 0 (number-of-did-close))
  )

(ert-deftest edit-test ()
  (prepare)

  (find-src-file-jdtls "App.java")

  (assert-equal "package com.mycompany.app;

/**
 * Hello world!
 */
public class App {
    public static void other() {
        System.out.println(\"Hello\");
    }

    public static void main(String[] args) {

        other();
    }

}
" (current-buffer-string))

  (beginning-of-buffer)
  (re-search-forward "other")
  (insert "_")
  (insert "h")
  (insert "e")
  (insert "j")
  (beginning-of-line)
  (insert "  ")

  (re-search-forward "other" nil nil 2)
  (insert "_hej")

  (beginning-of-buffer)
  (re-search-forward "class App")
  (end-of-line)
  (insert "\n")

  (re-search-forward "main")
  (end-of-line)
  (insert "\n")

  (assert-equal "package com.mycompany.app;

/**
 * Hello world!
 */
public class App {

      public static void other_hej() {
        System.out.println(\"Hello\");
    }

    public static void main(String[] args) {


        other_hej();
    }

}
" (current-buffer-string))

  (beginning-of-buffer)
  (re-search-forward "other_hej" nil nil 2)

  (assert-equal 15 (line-number-at-pos))
  (assert-equal 17 (current-column))

  (run-until 100 0.1
             (non-interactive-xref-find-definitions))

  (assert-equal 8 (line-number-at-pos))
  (assert-equal 25 (current-column))
  )

(ert-deftest capf-test ()
  (prepare)

  (find-src-file-jdtls "App.java")

  (re-search-forward "other" nil nil 2)
  (forward-line -1)
  (assert-equal 12 (line-number-at-pos))
  (assert-equal 0 (current-column))

  ;; todo: this needs to be in the loop to not cache
  (setq tlc-collection-fun (get-tlc-collection-fun))

  (run-until 100 0.1
             (let ((result (funcall tlc-collection-fun "" nil t)))
               (dolist (exp '("other" "main"))
                 (assert (cl-member exp result :test 'string-equal) exp))
               ))
  )

;; After update of jdtls from 1.46.0 to 1.56.0, jdtls uses different LSP JSON
;; for hover info, so this functionality is currently broken.
;; (ert-deftest eldoc-test ()
;;   (find-src-file-jdtls "App.java")

;;   (re-search-forward "other" nil nil 2)

;;   (run-until 10 0.1
;;     (assert-equal "void com.mycompany.app.App.other()" (get-eldoc-msg)))
;;   )
