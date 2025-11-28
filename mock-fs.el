;;; mock-fs.el --- Virtual filesystem for Emacs Lisp tests -*- lexical-binding: t; -*-

;; Copyright (C) 2024

;; Author: Your Name
;; Version: 0.1.0
;; Package-Requires: ((emacs "27.1"))
;; Keywords: testing, files
;; URL: https://codeberg.org/Trevoke/emacs-filesystem-mock

;;; Commentary:

;; A testing library that provides a virtual filesystem for Emacs Lisp tests.
;; Uses `file-name-handler-alist' to intercept file operations on `/mock:'
;; prefixed paths.
;;
;; Usage:
;;
;;   ;; Declarative
;;   (with-mock-fs '(("/path/file.txt" . "content")
;;                   ("/path/dir/" . nil))
;;     (file-exists-p "/mock:/path/file.txt"))  ; => t
;;
;;   ;; Builder
;;   (let ((fs (mock-fs-create)))
;;     (mock-fs-add-file fs "/file.txt" "content")
;;     (with-mock-fs fs
;;       (insert-file-contents "/mock:/file.txt")))

;;; Code:

(require 'cl-lib)

;;; Data structures

(cl-defstruct mock-fs-entry
  "Entry in a mock filesystem."
  content      ; string (file contents) or 'directory symbol
  mtime        ; modification time (current-time format)
  permissions) ; integer (e.g., #o644)

(defvar mock-fs--current nil
  "The currently active mock filesystem (hash-table).")

;;; Path utilities

(defconst mock-fs--prefix "/mock:"
  "Prefix for mock filesystem paths.")

(defun mock-fs--strip-prefix (path)
  "Remove the /mock: prefix from PATH."
  (if (string-prefix-p mock-fs--prefix path)
      (substring path (length mock-fs--prefix))
    path))

(defun mock-fs--normalize-path (path)
  "Normalize PATH by stripping prefix and trailing slashes (except root)."
  (let ((stripped (mock-fs--strip-prefix path)))
    (if (string= stripped "/")
        stripped
      (string-trim-right stripped "/"))))

(defun mock-fs--get-entry (path)
  "Get the filesystem entry for PATH from the current mock filesystem."
  (when mock-fs--current
    (gethash (mock-fs--normalize-path path) mock-fs--current)))

;;; File handler

(defun mock-fs-file-handler (operation &rest args)
  "Handle file OPERATION with ARGS for mock filesystem."
  (let ((handler (get operation 'mock-fs-handler)))
    (if handler
        (apply handler args)
      ;; Fallback: inhibit our handler and call the real operation
      (let ((inhibit-file-name-handlers
             (cons 'mock-fs-file-handler inhibit-file-name-handlers))
            (inhibit-file-name-operation operation))
        (apply operation args)))))

;; Register the handler
(add-to-list 'file-name-handler-alist
             (cons (concat "\\`" (regexp-quote mock-fs--prefix)) 'mock-fs-file-handler))

;;; Operation handlers

(defun mock-fs--file-exists-p (filename)
  "Return t if FILENAME exists in the mock filesystem."
  (not (null (mock-fs--get-entry filename))))

(put 'file-exists-p 'mock-fs-handler #'mock-fs--file-exists-p)

(defun mock-fs--file-directory-p (filename)
  "Return t if FILENAME is a directory in the mock filesystem."
  (let ((entry (mock-fs--get-entry filename)))
    (and entry (eq (mock-fs-entry-content entry) 'directory))))

(put 'file-directory-p 'mock-fs-handler #'mock-fs--file-directory-p)

(defun mock-fs--file-regular-p (filename)
  "Return t if FILENAME is a regular file in the mock filesystem."
  (let ((entry (mock-fs--get-entry filename)))
    (and entry (stringp (mock-fs-entry-content entry)))))

(put 'file-regular-p 'mock-fs-handler #'mock-fs--file-regular-p)

(defun mock-fs--insert-file-contents (filename &optional visit beg end replace)
  "Insert contents of FILENAME into current buffer.
VISIT, BEG, END, REPLACE are as in `insert-file-contents'."
  (let ((entry (mock-fs--get-entry filename)))
    (unless entry
      (signal 'file-missing (list "Opening input file" "No such file or directory" filename)))
    (let* ((content (mock-fs-entry-content entry))
           (len (length content)))
      (when (and beg end)
        (setq content (substring content beg end))
        (setq len (length content)))
      (when replace
        (erase-buffer))
      (insert content)
      (when visit
        (set-visited-file-name filename)
        (set-buffer-modified-p nil))
      (list filename len))))

(put 'insert-file-contents 'mock-fs-handler #'mock-fs--insert-file-contents)

(defun mock-fs--write-region (start end filename &optional append visit lockname mustbenew)
  "Write region from START to END to FILENAME in mock filesystem.
APPEND, VISIT, LOCKNAME, MUSTBENEW are as in `write-region'.
START can also be a string, in which case it is written directly."
  (let ((content (cond
                  ((stringp start) start)
                  ((and (null start) (null end)) "")
                  (t (buffer-substring-no-properties start end)))))
    (when append
      (let ((entry (mock-fs--get-entry filename)))
        (when entry
          (setq content (concat (mock-fs-entry-content entry) content)))))
    (puthash (mock-fs--normalize-path filename)
             (make-mock-fs-entry :content content
                                 :mtime (current-time)
                                 :permissions #o644)
             mock-fs--current)
    (when (and visit (not (eq visit t)))
      (set-visited-file-name filename))
    nil))

(put 'write-region 'mock-fs-handler #'mock-fs--write-region)

(defun mock-fs--delete-file (filename &optional trash)
  "Delete FILENAME from mock filesystem.
TRASH is ignored."
  (let ((path (mock-fs--normalize-path filename)))
    (unless (gethash path mock-fs--current)
      (signal 'file-missing (list "Deleting" "No such file or directory" filename)))
    (remhash path mock-fs--current)))

(put 'delete-file 'mock-fs-handler #'mock-fs--delete-file)

(defun mock-fs--directory-files (directory &optional full match nosort count)
  "List files in DIRECTORY from mock filesystem.
FULL, MATCH, NOSORT, COUNT are as in `directory-files'."
  (let* ((dir-path (mock-fs--normalize-path directory))
         (dir-prefix (if (string-suffix-p "/" dir-path)
                         dir-path
                       (concat dir-path "/")))
         (results '()))
    ;; Collect files that are direct children of directory
    (maphash (lambda (path _entry)
               (when (and (string-prefix-p dir-prefix path)
                          (not (string= path dir-path)))
                 (let ((relative (substring path (length dir-prefix))))
                   ;; Only include direct children (no further slashes)
                   (unless (string-match-p "/" relative)
                     (when (or (not match) (string-match-p match relative))
                       (push (if full
                                 (concat mock-fs--prefix path)
                               relative)
                             results))))))
             mock-fs--current)
    ;; Add . and .. unless MATCH excludes them
    (unless (and match (not (string-match-p match ".")))
      (push (if full (concat mock-fs--prefix dir-path) ".") results))
    (unless (and match (not (string-match-p match "..")))
      (push (if full (concat mock-fs--prefix (file-name-directory (directory-file-name dir-path))) "..") results))
    (if nosort results (sort results #'string<))))

(put 'directory-files 'mock-fs-handler #'mock-fs--directory-files)

(defun mock-fs--make-directory (dir &optional parents)
  "Create directory DIR in mock filesystem.
If PARENTS is non-nil, create parent directories as needed."
  (let ((path (mock-fs--normalize-path dir)))
    (if parents
        ;; Create all parent directories
        (let ((parts (split-string path "/" t))
              (current ""))
          (dolist (part parts)
            (setq current (concat current "/" part))
            (unless (gethash current mock-fs--current)
              (puthash current
                       (make-mock-fs-entry :content 'directory
                                           :mtime (current-time)
                                           :permissions #o755)
                       mock-fs--current))))
      ;; Just create the single directory
      (puthash path
               (make-mock-fs-entry :content 'directory
                                   :mtime (current-time)
                                   :permissions #o755)
               mock-fs--current))))

(put 'make-directory 'mock-fs-handler #'mock-fs--make-directory)

(defun mock-fs--delete-directory (directory &optional recursive trash)
  "Delete DIRECTORY from mock filesystem.
RECURSIVE and TRASH are as in `delete-directory'."
  (let ((path (mock-fs--normalize-path directory)))
    (unless (gethash path mock-fs--current)
      (signal 'file-missing (list "Removing directory" "No such file or directory" directory)))
    (remhash path mock-fs--current)))

(put 'delete-directory 'mock-fs-handler #'mock-fs--delete-directory)

(defun mock-fs--copy-file (file newname &optional ok-if-already-exists keep-time preserve-uid-gid preserve-extended-attributes)
  "Copy FILE to NEWNAME in mock filesystem."
  (let ((entry (mock-fs--get-entry file)))
    (unless entry
      (signal 'file-missing (list "Copying" "No such file or directory" file)))
    (puthash (mock-fs--normalize-path newname)
             (make-mock-fs-entry :content (mock-fs-entry-content entry)
                                 :mtime (if keep-time
                                            (mock-fs-entry-mtime entry)
                                          (current-time))
                                 :permissions (mock-fs-entry-permissions entry))
             mock-fs--current)))

(put 'copy-file 'mock-fs-handler #'mock-fs--copy-file)

(defun mock-fs--rename-file (file newname &optional ok-if-already-exists)
  "Rename FILE to NEWNAME in mock filesystem."
  (let ((entry (mock-fs--get-entry file)))
    (unless entry
      (signal 'file-missing (list "Renaming" "No such file or directory" file)))
    (puthash (mock-fs--normalize-path newname)
             entry
             mock-fs--current)
    (remhash (mock-fs--normalize-path file) mock-fs--current)))

(put 'rename-file 'mock-fs-handler #'mock-fs--rename-file)

;;; Public API

(defun mock-fs-create ()
  "Create a new empty mock filesystem."
  (make-hash-table :test 'equal))

(defun mock-fs-add-file (fs path content)
  "Add a file to FS at PATH with CONTENT."
  (puthash (mock-fs--normalize-path path)
           (make-mock-fs-entry :content content
                               :mtime (current-time)
                               :permissions #o644)
           fs))

(defun mock-fs-add-directory (fs path)
  "Add a directory to FS at PATH."
  (puthash (mock-fs--normalize-path path)
           (make-mock-fs-entry :content 'directory
                               :mtime (current-time)
                               :permissions #o755)
           fs))

(defmacro with-mock-fs (init &rest body)
  "Execute BODY with a mock filesystem initialized from INIT.
INIT can be either:
- An alist of (path . content) pairs where content is a string or nil for directories
- A hash-table (from `mock-fs-create')"
  (declare (indent 1))
  `(let ((mock-fs--current
          (if (hash-table-p ,init)
              ,init
            (let ((fs (mock-fs-create)))
              (dolist (entry ,init)
                (let ((path (car entry))
                      (content (cdr entry)))
                  (if (or (null content)
                          (string-suffix-p "/" path))
                      (mock-fs-add-directory fs path)
                    (mock-fs-add-file fs path content))))
              fs))))
     ,@body))

(provide 'mock-fs)
;;; mock-fs.el ends here
