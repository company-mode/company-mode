;;; dabbrev-code-tests.el --- company-mode tests  -*- lexical-binding: t -*-

;; Copyright (C) 2024-2026  Free Software Foundation, Inc.

;; Author: Denis Zubarev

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

(require 'company-tests)
(require 'company-dabbrev-code)

(ert-deftest company-dabbrev-code-with-flex-style-test ()
  (skip-unless (version<= "27.0" emacs-version))
  (with-temp-buffer
    (insert "scheduled_job
sa_enum
self

se")
    (company-mode)
    (let (company-frontends
          company-transformers
          (company-dabbrev-code-other-buffers nil)
          (company-dabbrev-code-modes t)
          (company-backends '(company-dabbrev-code))
          (company-dabbrev-code-completion-styles '(flex)))
      (company-manual-begin)
      (should (equal '("self" "sa_enum" "scheduled_job") company-candidates)))))

(ert-deftest company-dabbrev-code-with-basic-style-test ()
  (with-temp-buffer
    (insert "scheduled_job
sa_enum
self

se")
    (company-mode)
    (let (company-frontends
          company-transformers
          (company-dabbrev-code-other-buffers nil)
          (company-dabbrev-code-modes t)
          (company-backends '(company-dabbrev-code))
          (company-dabbrev-code-completion-styles '(basic)))
      (company-manual-begin)
      (should (equal '("self") company-candidates)))))

(ert-deftest company-dabbrev-code-with-substring-style ()
  (skip-unless (version<= "27.0" emacs-version))
  (with-temp-buffer
    (insert "scheduled_job
ssa_enum
_sa_e
self

sa")
    (company-mode)
    (let (company-frontends
          company-transformers
          (company-dabbrev-code-other-buffers nil)
          (company-dabbrev-code-modes t)
          (company-backends '(company-dabbrev-code))
          (company-dabbrev-code-completion-styles '(substring)))
      (company-manual-begin)
      (should (equal '("_sa_e" "ssa_enum") company-candidates)))))

(ert-deftest company-dabbrev-code-with-prefix-growing ()
  (with-temp-buffer
    (insert "scheduled_job
second
self
seller
se")
    (company-mode)
    (let (company-frontends
          company-transformers
          (company-dabbrev-code-other-buffers nil)
          (company-dabbrev-code-modes t)
          (company-backends '(company-dabbrev-code))
          (company-dabbrev-code-completion-styles nil))
      (company-manual-begin)
      (should (equal '("second" "self" "seller") company-candidates))
      (insert "l")
      (company--perform)
      (should (equal '("self" "seller") company-candidates)))))

(ert-deftest company-dabbrev-code-with-prefix-shrinking ()
  (with-temp-buffer
    (insert "scheduled_job
second
self
seller
sel")
    (company-mode)
    (let (company-frontends
          company-transformers
          (company-dabbrev-code-other-buffers nil)
          (company-dabbrev-code-modes t)
          (company-backends '(company-dabbrev-code))
          (company-dabbrev-code-completion-styles nil))
      (company-manual-begin)
      (should (equal '("self" "seller") company-candidates))
      (delete-char -1)
      (company--perform)
      (should (equal '("second" "self" "seller") company-candidates)))))

(ert-deftest company-dabbrev-code-skips-strings-and-comments ()
  (with-temp-buffer
    (insert "scheduled_job
// seldom selected
second
var s = \"segment seen\";
self
seller
sel")
    (js-mode)
    (company-mode)
    (let (company-frontends
          company-transformers
          (company-dabbrev-code-other-buffers nil)
          (company-dabbrev-code-modes t)
          (company-backends '(company-dabbrev-code))
          (company-dabbrev-code-completion-styles nil))
      (company-manual-begin)
      (should (equal '("self" "seller") company-candidates)))))

(ert-deftest company-dabbrev-code-everywhere ()
  (with-temp-buffer
    (insert "scheduled_job
// seldom selected
second
var s = \"segment seen\";
self
seller
sel")
    (js-mode)
    (company-mode)
    (let (company-frontends
          company-transformers
          (company-dabbrev-code-other-buffers nil)
          (company-dabbrev-code-modes t)
          (company-backends '(company-dabbrev-code))
          (company-dabbrev-code-completion-styles nil)
          (company-dabbrev-code-everywhere t))
      (company-manual-begin)
      (should (equal '("seldom" "selected" "self" "seller") company-candidates)))))

(ert-deftest company-dabbrev-code-inside-delimiters ()
  (with-temp-buffer
    (company-mode)
    (let ((company-dabbrev-code-other-buffers nil)
          (company-dabbrev-code-modes '(prog-mode))
          (company-dabbrev-code-inside-delimiters
           '((change-log-mode . "(\\|[^a-zA-Z']'\\|) <")
             (texinfo-mode . "@\\(?:code\\|var\\|samp\\){"))))
      (insert "\" @code{foo")
      (prog-mode)
      (should (null
               (company-dabbrev-code 'prefix)))
      (texinfo-mode)
      (should (equal
               '("foo" "")
               (company-dabbrev-code 'prefix)))
      (insert "\n(")
      (prog-mode)
      (should (null
               (company-dabbrev-code 'prefix)))
      (change-log-mode)
      (should (equal '("" "")
               (company-dabbrev-code 'prefix))))))

(ert-deftest company-dabbrev-code-prog-inside-delimiters ()
  (with-temp-buffer
    (company-mode)
    (let ((company-dabbrev-code-other-buffers nil)
          (company-dabbrev-code-modes '(prog-mode))
          (company-dabbrev-code-inside-delimiters
           '((prog-mode . "[^a-zA-Z`]`"))))
      (insert "foo bar\n")
      (insert "\" `x")
      (prog-mode)
      (should (equal
               '("x" "")
               (company-dabbrev-code 'prefix)))
      (insert "``")
      ;; We don't count pairs, at least not yet.
      (should (null
               (company-dabbrev-code 'prefix))))))
