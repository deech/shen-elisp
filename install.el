;; -*- lexical-binding: t -*-
;; [[file:shen-elisp.org::*Collecting KLambda files][Collecting KLambda files:1]]
(require 'shen-primitives)


;; ---------------------------------------------------------------------------
;; Code modifications:
;; - All global-level setq are now defvar
;; - Fix `shen/get-klambda-sexp-strings' unused var warning and improved.
;; - Fix `shen/change-back' unused var warning and bug related to comparing
;;   values in hash: they are string values and eql is used by default: it
;;   should be equal.
;; - Fix `shen/find-symbols' unused var warning for locally-scoped-symbols:
;;   removed it.
;; - Fix `compile-and-load': byte-compile-file takes only 1 argument.
;; - Fix: add declaration for shen/repl
;; - Fix: require subr-x
;; - Fix: `eval-klambda-files' string: double quotes are now escaped.
;;        Change generated code to support Emacs 29 where max-specpdl-size is deprecated.

;; ---------------------------------------------------------------------------
;;; Code

(require 'subr-x)   ; use `hash-table-keys'

(declare-function shen/repl "shen-repl" ())

(defvar *klambda-directory-name* "KLambda")
(defvar *klambda-directory* (file-name-as-directory (concat (file-name-directory load-file-name) *klambda-directory-name*)))
(defvar *klambda-files*
      (mapcar (lambda (klFile) (concat *klambda-directory* klFile))
              '("toplevel.kl" "core.kl" "sys.kl" "dict.kl" "sequent.kl"
                "yacc.kl" "reader.kl" "prolog.kl" "track.kl" "load.kl"
                "writer.kl" "macros.kl" "declarations.kl" "t-star.kl" "types.kl")))
;; Collecting KLambda files:1 ends here

;; [[file:shen-elisp.org::*Modifying The Elisp Reader For KLambda][Modifying The Elisp Reader For KLambda:1]]
(defvar shen/*klambda-syntax-table*
      (let ((table (make-syntax-table lisp-mode-syntax-table)))
        (modify-syntax-entry 59 "_" table) ;; semi-colon
        (modify-syntax-entry ?, "_" table)
        (modify-syntax-entry ?# "_" table)
        (modify-syntax-entry ?' "_" table)
        (modify-syntax-entry ?` "_" table)
        table))

(defun shen/get-klambda-sexp-strings (klambda-file)
  (with-temp-buffer
    (insert-file-contents klambda-file)
    (with-syntax-table shen/*klambda-syntax-table*
      (let ((current-sexp-end (scan-lists 0 1 0))
            (groups nil))
        (while current-sexp-end
          (let ((current-sexp-start (scan-lists current-sexp-end -1 0)))
            (push (buffer-substring current-sexp-start current-sexp-end) groups)
            (setq current-sexp-end (scan-lists current-sexp-end 1 0))))
        (nreverse groups)))))
;; Modifying The Elisp Reader For KLambda:1 ends here


;; [[file:shen-elisp.org::*Modifying The Elisp Reader For KLambda][Modifying The Elisp Reader For KLambda:2]]
(defvar shen/*illegal-character->spelling*
      '((59 "_sneomlioccoilmoens") ;; semicolon
        (?, "_caommmmoac")
        (35 "_hhassshh") ;; hash
        (?' "_tkiccikt")
        (?` "_beatcokuqqukoctaeb")))

(defvar shen/*spelling->illegal-character*
      (mapcar #'reverse shen/*illegal-character->spelling*))
;; Modifying The Elisp Reader For KLambda:2 ends here

;; [[file:shen-elisp.org::*Modifying The Elisp Reader For KLambda][Modifying The Elisp Reader For KLambda:3]]
(defun shen/remove-reserved-elisp-characters (klambda-sexp-string)
  (let ((InString nil)
        (illegal-characters
         (mapcar
          (lambda (char->spelling) (nth 0 char->spelling))
          shen/*illegal-character->spelling*))
        (res)
        (curr klambda-sexp-string))
    (cl-flet ((append-and-advance
                (&optional X)
                (progn
                  (if X (setq res (concat res X))
                    (setq res (concat res (substring curr 0 1))))
                  (setq curr (substring curr 1)))))
      (while (not (= 0 (length curr)))
        (cond
         ((char-equal (string-to-char curr) ?\")
          (if InString
              (progn
                (setq InString nil)
                (append-and-advance))
            (progn
              (setq InString 't)
              (append-and-advance))))
         ((memq (string-to-char curr) illegal-characters)
          (if InString
              (append-and-advance)
            (append-and-advance
             (car (assoc-default
                   (string-to-char curr)
                   shen/*illegal-character->spelling*)))))
         (t (append-and-advance))))
      res)))
;; Modifying The Elisp Reader For KLambda:3 ends here

;; [[file:shen-elisp.org::*Modifying The Elisp Reader For KLambda][Modifying The Elisp Reader For KLambda:4]]
(defun shen/put-reserved-elisp-chars-back (sexp)
  (let ((symbols (shen/find-symbols sexp)))
    (shen/internal/modify-ast sexp
                              symbols
                              (lambda (path ast)
                                (shen/change-back (shen/internal/get-element-at path ast))))))
;; Modifying The Elisp Reader For KLambda:4 ends here

;; [[file:shen-elisp.org::*Modifying The Elisp Reader For KLambda][Modifying The Elisp Reader For KLambda:5]]
(defun shen/change-back (symbol)
  (let* ((string-left (symbol-name symbol))
         (spelling->character
          (let ((hash (make-hash-table :test 'equal)))
            (mapc (lambda (spelling-character)
                    (puthash (nth 0 spelling-character) (nth 1 spelling-character) hash))
                  shen/*spelling->illegal-character*)
            hash))
         (spellings (hash-table-keys spelling->character))
         (get-character-and-remaining
          (lambda (S)
            (let ((found-at-index (shen/internal/index-of (lambda (spelling) (string-prefix-p spelling S)) spellings)))
              (if found-at-index
                  (let ((spelling (nth found-at-index spellings)))
                    (list (string (gethash spelling spelling->character))
                          (substring S (length spelling))))
                (list (string (aref S 0))
                      (substring S 1))))))
         (reversed-result))
    (while (> (length string-left) 0)
      (let ((character-and-remaining (funcall get-character-and-remaining string-left)))
        (push (nth 0 character-and-remaining) reversed-result)
        (setq string-left (nth 1 character-and-remaining))))
    (intern (apply #'concat (nreverse reversed-result)))))
;; Modifying The Elisp Reader For KLambda:5 ends here

;; [[file:shen-elisp.org::*Modifying The Elisp Reader For KLambda][Modifying The Elisp Reader For KLambda:6]]
(defun shen/find-symbols (sexp)
  (let ((symbols)
        (current-path)
        (current-list sexp)
        (current-list-length (length sexp))
        (current-index 0)
        (inner-lists))
    (while (or (< current-index current-list-length)
               inner-lists)
      (cond
       ((and (= current-index current-list-length) inner-lists)
        (progn
          (setq current-path (car inner-lists))
          (setq inner-lists (cdr inner-lists))
          (setq current-list (shen/internal/get-element-at current-path sexp))
          (setq current-index 0)
          (setq current-list-length (length current-list))))
       ((< current-index current-list-length)
        (let ((current-token (nth current-index current-list)))
          (cond
           ((symbolp current-token)
            (push (cons current-index current-path) symbols))
           ((consp current-token)
            (push (cons current-index current-path)
                  inner-lists))
           (t nil))
          (setq current-index (+ current-index 1))))
       (t nil)))
    symbols))
;; Modifying The Elisp Reader For KLambda:6 ends here

;; [[file:shen-elisp.org::*Iterating over KLambda Files][Iterating over KLambda Files:1]]
(defvar *temp-shen-buffer*
      (find-file-noselect
       (concat (file-name-as-directory default-directory)
               (file-relative-name "shen-elisp.el"))))
(defun eval-klambda-files (klambda-files)
  (with-current-buffer *temp-shen-buffer*
    (progn
      (erase-buffer)
      (insert "\
;;; shen-elisp.el --- An implementation of the Shen programming language  -*- lexical-binding: t -*-

;; Copyright (C) 2015-2026  Aditya Siram

;; Author: Aditya Siram <aditya.siram@gmail.com>
;; Homepage: https://github.com/deech/shen-elisp
;; License: BSD 3-Clause License
;;   http://opensource.org/licenses/BSD-3-Clause

;; Keywords: shen elisp
;; Package-Requires: ((emacs \"24.4\"))
;;; Commentary:

;; This is an implementation of the Shen programming language in
;; Elisp. The end goal is to provide:
;;
;; 1. An easy way to play with Shen with no other installation
;;    hassle (assuming you use Emacs).
;; 2. A first-class development experience when writing Shen.
;;    The idea is that an editor that understands the code can
;;    be much more helpful than one that does not. To this end
;;    the roadmap involves a full gamut of source code
;;    introspection and debugging tools.

;;; Code:

(require 'shen-primitives)
(setq max-lisp-eval-depth 60000)
(when (and (< emacs-major-version 29)
           (boundp 'max-specpdl-size))
  (with-no-warnings
    (setq max-specpdl-size 13000)))\n\n")
      (goto-char (point-max))
      (dolist (klambda-file klambda-files nil)
        (eval-klambda-file klambda-file))
      (goto-char (point-max))
      (insert (format "%s\n" "(provide 'shen-elisp)"))
      (save-buffer))))

(defun eval-klambda-sexp-string (klambda-sexp-string)
  (let ((ast (shen/put-reserved-elisp-chars-back
              (read
               (shen/remove-reserved-elisp-characters
                klambda-sexp-string)))))
    (shen/kl-to-buffer ast *temp-shen-buffer*)))

(defun eval-klambda-file (klambda-file)
  (dolist (klambda-sexp-string (shen/get-klambda-sexp-strings klambda-file) nil)
    (eval-klambda-sexp-string klambda-sexp-string)))
;; Iterating over KLambda Files:1 ends here

;; [[file:shen-elisp.org::*The Runner][The Runner:1]]
(defun compile-and-load (F)
  (byte-compile-file
   (concat (file-name-as-directory default-directory)
           (file-relative-name F))))

(defun load-klambda () (eval-klambda-files *klambda-files*))
(defun load-only ()
  (progn
    (compile-and-load "shen-primitives.el")
    (compile-and-load "install.el")))
(defun runner ()
  (progn
    (compile-and-load "shen-primitives.el")
    (compile-and-load "install.el")
    (eval-klambda-files *klambda-files*)
    (compile-and-load "shen-elisp.el")
    (compile-and-load "shen-overlays.el")
    (compile-and-load "shen-repl.el")
    (add-to-list 'load-path default-directory)
    (shen/repl)))
;; The Runner:1 ends here

;; ---------------------------------------------------------------------------
