;;; mock-fs-test.el --- Tests for mock-fs -*- lexical-binding: t; -*-

;;; Commentary:

;; e-unit tests for mock-fs virtual filesystem library.

;;; Code:

(require 'e-unit)
(require 'mock-fs)

;;; mock-fs-path tests

(deftest test-mock-fs-path-adds-prefix ()
  "mock-fs-path adds /mock: prefix to path."
  (assert-equal "/mock:/foo/bar" (mock-fs-path "/foo/bar")))

;;; symlink tests

(deftest test-mock-fs-add-symlink-creates-entry ()
  "mock-fs-add-symlink creates a symlink entry in the filesystem."
  (let ((fs (mock-fs-create)))
    (mock-fs-add-file fs "/target.txt" "content")
    (mock-fs-add-symlink fs "/link.txt" "/target.txt")
    (with-mock-fs fs
      (assert-true (file-exists-p "/mock:/link.txt")))))

(deftest test-file-symlink-p-returns-target-for-symlink ()
  "file-symlink-p returns target path for symlinks."
  (with-mock-fs '(("/target.txt" . "content"))
    (let ((fs mock-fs--current))
      (mock-fs-add-symlink fs "/link.txt" "/target.txt"))
    (assert-equal "/target.txt" (file-symlink-p "/mock:/link.txt"))))

(deftest test-file-symlink-p-returns-nil-for-regular-file ()
  "file-symlink-p returns nil for regular files."
  (with-mock-fs '(("/file.txt" . "content"))
    (assert-nil (file-symlink-p "/mock:/file.txt"))))

(deftest test-file-symlink-p-returns-nil-for-directory ()
  "file-symlink-p returns nil for directories."
  (with-mock-fs '(("/mydir/" . nil))
    (assert-nil (file-symlink-p "/mock:/mydir/"))))

(deftest test-with-mock-fs-declarative-symlink ()
  "with-mock-fs supports (:symlink . target) syntax."
  (with-mock-fs '(("/target.txt" . "content")
                  ("/link.txt" . (:symlink . "/target.txt")))
    (assert-equal "/target.txt" (file-symlink-p "/mock:/link.txt"))
    (with-temp-buffer
      (insert-file-contents "/mock:/link.txt")
      (assert-equal "content" (buffer-string)))))

(deftest test-symlink-resolution-follows-chain ()
  "Symlink chains are followed to the final target."
  (with-mock-fs '(("/target.txt" . "content"))
    (let ((fs mock-fs--current))
      (mock-fs-add-symlink fs "/link1.txt" "/link2.txt")
      (mock-fs-add-symlink fs "/link2.txt" "/target.txt"))
    (assert-equal "/mock:/target.txt"
                  (file-truename "/mock:/link1.txt"))))

(deftest test-symlink-resolution-detects-loop ()
  "Circular symlink chains signal an error."
  (with-mock-fs '()
    (let ((fs mock-fs--current))
      (mock-fs-add-symlink fs "/a" "/b")
      (mock-fs-add-symlink fs "/b" "/c")
      (mock-fs-add-symlink fs "/c" "/a"))
    (assert-raises 'file-error
      (file-truename "/mock:/a"))))

(deftest test-symlink-resolution-handles-relative-targets ()
  "Relative symlink targets are resolved from symlink's directory."
  (with-mock-fs '(("/dir/" . nil)
                  ("/dir/target.txt" . "content"))
    (let ((fs mock-fs--current))
      (mock-fs-add-symlink fs "/dir/link.txt" "target.txt"))
    (assert-equal "/mock:/dir/target.txt"
                  (file-truename "/mock:/dir/link.txt"))))

(deftest test-file-truename-resolves-symlink-in-parent-directory ()
  "file-truename resolves symlinks appearing as parent directory components."
  (with-mock-fs '(("/real-tmp/" . directory)
                  ("/real-tmp/subdir/" . directory)
                  ("/tmp" . (:symlink . "/real-tmp")))
    (assert-equal "/mock:/real-tmp/subdir"
                  (file-truename "/mock:/tmp/subdir"))))

(deftest test-file-truename-resolves-multiple-symlinks-in-path ()
  "file-truename resolves multiple symlinks at different path levels."
  (with-mock-fs '(("/d/" . nil)
                  ("/d/file.txt" . "content")
                  ("/b/" . nil)
                  ("/b/c" . (:symlink . "/d"))
                  ("/a" . (:symlink . "/b")))
    ;; /a -> /b, /b/c -> /d, so /a/c/file.txt -> /d/file.txt
    (assert-equal "/mock:/d/file.txt"
                  (file-truename "/mock:/a/c/file.txt"))))

(deftest test-file-truename-resolves-relative-symlink-in-parent ()
  "file-truename resolves relative symlinks in parent directory components."
  (with-mock-fs '(("/base/" . nil)
                  ("/base/real/" . nil)
                  ("/base/real/file.txt" . "content")
                  ("/base/link" . (:symlink . "real")))
    ;; /base/link -> real (relative), so /base/link/file.txt -> /base/real/file.txt
    (assert-equal "/mock:/base/real/file.txt"
                  (file-truename "/mock:/base/link/file.txt"))))

(deftest test-file-truename-detects-loop-in-parent-component ()
  "file-truename detects symlink loops in parent directory components."
  (with-mock-fs '(("/a" . (:symlink . "/b"))
                  ("/b" . (:symlink . "/a")))
    (assert-raises 'file-error
      (file-truename "/mock:/a/subdir/file.txt"))))

(deftest test-make-symbolic-link-creates-symlink ()
  "make-symbolic-link creates a symlink in mock filesystem."
  (with-mock-fs '(("/target.txt" . "content"))
    (make-symbolic-link "/target.txt" "/mock:/link.txt")
    (assert-equal "/target.txt" (file-symlink-p "/mock:/link.txt"))))

(deftest test-make-symbolic-link-errors-if-exists ()
  "make-symbolic-link signals error if link already exists."
  (with-mock-fs '(("/existing.txt" . "content"))
    (assert-raises 'file-already-exists
      (make-symbolic-link "/target" "/mock:/existing.txt"))))

(deftest test-make-symbolic-link-ok-if-already-exists-flag ()
  "make-symbolic-link with OK-IF-ALREADY-EXISTS replaces existing."
  (with-mock-fs '(("/existing.txt" . "content"))
    (make-symbolic-link "/new-target" "/mock:/existing.txt" t)
    (assert-equal "/new-target" (file-symlink-p "/mock:/existing.txt"))))

;;; symlink-following predicates tests

(deftest test-file-exists-p-follows-symlink-to-file ()
  "file-exists-p returns t for symlink pointing to existing file."
  (with-mock-fs '(("/target.txt" . "content"))
    (let ((fs mock-fs--current))
      (mock-fs-add-symlink fs "/link.txt" "/target.txt"))
    (assert-true (file-exists-p "/mock:/link.txt"))))

(deftest test-file-exists-p-returns-nil-for-broken-symlink ()
  "file-exists-p returns nil for symlink pointing to nonexistent target."
  (with-mock-fs '()
    (let ((fs mock-fs--current))
      (mock-fs-add-symlink fs "/broken-link" "/nonexistent"))
    (assert-nil (file-exists-p "/mock:/broken-link"))))

(deftest test-file-directory-p-follows-symlink-to-dir ()
  "file-directory-p returns t for symlink pointing to directory."
  (with-mock-fs '(("/mydir/" . nil))
    (let ((fs mock-fs--current))
      (mock-fs-add-symlink fs "/link-to-dir" "/mydir"))
    (assert-true (file-directory-p "/mock:/link-to-dir"))))

(deftest test-file-directory-p-returns-nil-for-symlink-to-file ()
  "file-directory-p returns nil for symlink pointing to file."
  (with-mock-fs '(("/file.txt" . "content"))
    (let ((fs mock-fs--current))
      (mock-fs-add-symlink fs "/link" "/file.txt"))
    (assert-nil (file-directory-p "/mock:/link"))))

(deftest test-file-regular-p-follows-symlink-to-file ()
  "file-regular-p returns t for symlink pointing to regular file."
  (with-mock-fs '(("/file.txt" . "content"))
    (let ((fs mock-fs--current))
      (mock-fs-add-symlink fs "/link" "/file.txt"))
    (assert-true (file-regular-p "/mock:/link"))))

(deftest test-file-regular-p-returns-nil-for-symlink-to-dir ()
  "file-regular-p returns nil for symlink pointing to directory."
  (with-mock-fs '(("/mydir/" . nil))
    (let ((fs mock-fs--current))
      (mock-fs-add-symlink fs "/link" "/mydir"))
    (assert-nil (file-regular-p "/mock:/link"))))

(deftest test-file-readable-p-follows-symlink ()
  "file-readable-p follows symlinks to check target."
  (with-mock-fs '(("/file.txt" . "content"))
    (let ((fs mock-fs--current))
      (mock-fs-add-symlink fs "/link" "/file.txt"))
    (assert-true (file-readable-p "/mock:/link"))))

(deftest test-file-readable-p-returns-nil-for-broken-symlink ()
  "file-readable-p returns nil for broken symlinks."
  (with-mock-fs '()
    (let ((fs mock-fs--current))
      (mock-fs-add-symlink fs "/broken" "/nonexistent"))
    (assert-nil (file-readable-p "/mock:/broken"))))

(deftest test-file-writable-p-follows-symlink ()
  "file-writable-p follows symlinks to check target."
  (with-mock-fs '(("/file.txt" . "content"))
    (let ((fs mock-fs--current))
      (mock-fs-add-symlink fs "/link" "/file.txt"))
    (assert-true (file-writable-p "/mock:/link"))))

;;; Task 9: file-attributes symlink tests

(deftest test-file-attributes-returns-target-for-symlink ()
  "file-attributes returns symlink target as element 0 for symlinks."
  (with-mock-fs '(("/target.txt" . "content"))
    (let ((fs mock-fs--current))
      (mock-fs-add-symlink fs "/link" "/target.txt"))
    (let ((attrs (file-attributes "/mock:/link")))
      (assert-equal "/target.txt" (nth 0 attrs)))))

(deftest test-file-attributes-symlink-mode-string ()
  "file-attributes mode string starts with 'l' for symlinks."
  (with-mock-fs '(("/target.txt" . "content"))
    (let ((fs mock-fs--current))
      (mock-fs-add-symlink fs "/link" "/target.txt"))
    (let ((attrs (file-attributes "/mock:/link")))
      (assert-true (string-prefix-p "l" (nth 8 attrs))))))

;;; Task 10: file-modes nofollow tests

(deftest test-file-modes-follows-symlink-by-default ()
  "file-modes follows symlinks by default."
  (with-mock-fs '(("/file.txt" . "content"))
    (set-file-modes "/mock:/file.txt" #o600)
    (let ((fs mock-fs--current))
      (mock-fs-add-symlink fs "/link" "/file.txt"))
    (assert-equal #o600 (file-modes "/mock:/link"))))

(deftest test-file-modes-nofollow-returns-symlink-modes ()
  "file-modes with nofollow flag returns symlink's own modes."
  (with-mock-fs '(("/file.txt" . "content"))
    (set-file-modes "/mock:/file.txt" #o600)
    (let ((fs mock-fs--current))
      (mock-fs-add-symlink fs "/link" "/file.txt"))
    (assert-equal #o777 (file-modes "/mock:/link" 'nofollow))))

;;; Task 11: set-file-modes nofollow tests

(deftest test-set-file-modes-follows-symlink-by-default ()
  "set-file-modes follows symlinks by default."
  (with-mock-fs '(("/file.txt" . "content"))
    (let ((fs mock-fs--current))
      (mock-fs-add-symlink fs "/link" "/file.txt"))
    (set-file-modes "/mock:/link" #o600)
    (assert-equal #o600 (file-modes "/mock:/file.txt"))
    (assert-equal #o777 (file-modes "/mock:/link" 'nofollow))))

(deftest test-set-file-modes-nofollow-modifies-symlink ()
  "set-file-modes with nofollow modifies symlink itself."
  (with-mock-fs '(("/file.txt" . "content"))
    (let ((fs mock-fs--current))
      (mock-fs-add-symlink fs "/link" "/file.txt"))
    (set-file-modes "/mock:/link" #o755 'nofollow)
    (assert-equal #o755 (file-modes "/mock:/link" 'nofollow))
    (assert-equal #o644 (file-modes "/mock:/file.txt"))))

;;; Task 12: insert-file-contents symlink tests

(deftest test-insert-file-contents-follows-symlink ()
  "insert-file-contents follows symlinks to read target content."
  (with-mock-fs '(("/target.txt" . "symlink content"))
    (let ((fs mock-fs--current))
      (mock-fs-add-symlink fs "/link.txt" "/target.txt"))
    (with-temp-buffer
      (insert-file-contents "/mock:/link.txt")
      (assert-equal "symlink content" (buffer-string)))))

(deftest test-insert-file-contents-errors-for-broken-symlink ()
  "insert-file-contents signals error for broken symlinks."
  (with-mock-fs '()
    (let ((fs mock-fs--current))
      (mock-fs-add-symlink fs "/broken" "/nonexistent"))
    (with-temp-buffer
      (assert-raises 'file-missing
        (insert-file-contents "/mock:/broken")))))

;;; file-exists-p tests

(deftest test-file-exists-p-returns-true-for-existing-file ()
  "file-exists-p returns t for a file that exists in the mock filesystem."
  (with-mock-fs '(("/home/user/test.txt" . "content"))
    (assert-true (file-exists-p "/mock:/home/user/test.txt"))))

(deftest test-file-exists-p-returns-nil-for-missing-file ()
  "file-exists-p returns nil for a file that does not exist."
  (with-mock-fs '()
    (assert-nil (file-exists-p "/mock:/nonexistent.txt"))))

(deftest test-file-exists-p-returns-true-for-directory ()
  "file-exists-p returns t for a directory."
  (with-mock-fs '(("/home/user/dir/" . nil))
    (assert-true (file-exists-p "/mock:/home/user/dir/"))))

;;; file-directory-p tests

(deftest test-file-directory-p-returns-true-for-directory ()
  "file-directory-p returns t for a directory."
  (with-mock-fs '(("/mydir/" . nil))
    (assert-true (file-directory-p "/mock:/mydir/"))))

(deftest test-file-directory-p-returns-nil-for-file ()
  "file-directory-p returns nil for a regular file."
  (with-mock-fs '(("/file.txt" . "content"))
    (assert-nil (file-directory-p "/mock:/file.txt"))))

(deftest test-file-directory-p-returns-nil-for-missing ()
  "file-directory-p returns nil for nonexistent path."
  (with-mock-fs '()
    (assert-nil (file-directory-p "/mock:/nonexistent"))))

;;; file-accessible-directory-p tests

(deftest test-file-accessible-directory-p-returns-true-for-directory ()
  "file-accessible-directory-p returns t for a directory."
  (with-mock-fs '(("/mydir/" . nil))
    (assert-true (file-accessible-directory-p "/mock:/mydir/"))))

(deftest test-file-accessible-directory-p-returns-nil-for-file ()
  "file-accessible-directory-p returns nil for a regular file."
  (with-mock-fs '(("/file.txt" . "content"))
    (assert-nil (file-accessible-directory-p "/mock:/file.txt"))))

(deftest test-file-accessible-directory-p-returns-nil-for-missing ()
  "file-accessible-directory-p returns nil for nonexistent path."
  (with-mock-fs '()
    (assert-nil (file-accessible-directory-p "/mock:/nonexistent"))))

;;; file-regular-p tests

(deftest test-file-regular-p-returns-true-for-file ()
  "file-regular-p returns t for a regular file."
  (with-mock-fs '(("/file.txt" . "content"))
    (assert-true (file-regular-p "/mock:/file.txt"))))

(deftest test-file-regular-p-returns-nil-for-directory ()
  "file-regular-p returns nil for a directory."
  (with-mock-fs '(("/mydir/" . nil))
    (assert-nil (file-regular-p "/mock:/mydir/"))))

(deftest test-file-regular-p-returns-nil-for-missing ()
  "file-regular-p returns nil for nonexistent path."
  (with-mock-fs '()
    (assert-nil (file-regular-p "/mock:/nonexistent"))))

;;; insert-file-contents tests

(deftest test-insert-file-contents-inserts-content ()
  "insert-file-contents inserts file content into current buffer."
  (with-mock-fs '(("/test.txt" . "hello world"))
    (with-temp-buffer
      (insert-file-contents "/mock:/test.txt")
      (assert-equal "hello world" (buffer-string)))))

(deftest test-insert-file-contents-returns-list ()
  "insert-file-contents returns (filename length) list."
  (with-mock-fs '(("/test.txt" . "hello"))
    (with-temp-buffer
      (let ((result (insert-file-contents "/mock:/test.txt")))
        (assert-equal "/mock:/test.txt" (car result))
        (assert-equal 5 (cadr result))))))

(deftest test-insert-file-contents-signals-error-for-missing ()
  "insert-file-contents signals file-missing for nonexistent file."
  (with-mock-fs '()
    (with-temp-buffer
      (assert-raises 'file-missing
        (insert-file-contents "/mock:/nonexistent.txt")))))

(deftest test-insert-file-contents-preserves-point ()
  "insert-file-contents leaves point at start of inserted text."
  (with-mock-fs '(("/test.txt" . "inserted"))
    (with-temp-buffer
      (insert "before")
      (let ((pt (point)))
        (insert-file-contents "/mock:/test.txt")
        ;; Point should be at same position (start of inserted text)
        (assert-equal pt (point))
        ;; Buffer should have both strings
        (assert-equal "beforeinserted" (buffer-string))))))

;;; write-region tests

(deftest test-write-region-creates-new-file ()
  "write-region creates a new file with buffer contents."
  (with-mock-fs '()
    (with-temp-buffer
      (insert "new content")
      (write-region (point-min) (point-max) "/mock:/newfile.txt"))
    (assert-true (file-exists-p "/mock:/newfile.txt"))
    (with-temp-buffer
      (insert-file-contents "/mock:/newfile.txt")
      (assert-equal "new content" (buffer-string)))))

(deftest test-write-region-overwrites-existing-file ()
  "write-region overwrites existing file content."
  (with-mock-fs '(("/existing.txt" . "old"))
    (with-temp-buffer
      (insert "new")
      (write-region (point-min) (point-max) "/mock:/existing.txt"))
    (with-temp-buffer
      (insert-file-contents "/mock:/existing.txt")
      (assert-equal "new" (buffer-string)))))

(deftest test-write-region-with-nil-nil-writes-whole-buffer ()
  "write-region with nil nil args writes entire buffer (save-buffer behavior)."
  (with-mock-fs '()
    (with-temp-buffer
      (insert "entire buffer content")
      (write-region nil nil "/mock:/whole.txt"))
    (with-temp-buffer
      (insert-file-contents "/mock:/whole.txt")
      (assert-equal "entire buffer content" (buffer-string)))))

(deftest test-write-region-with-silent-visit-does-not-set-visited-name ()
  "write-region with VISIT='silent should not set visited file name."
  (with-mock-fs '()
    (with-temp-buffer
      (insert "content")
      (let ((original-name buffer-file-name))
        (write-region nil nil "/mock:/file.txt" nil 'silent)
        ;; buffer-file-name should be unchanged (still nil for temp buffer)
        (assert-equal original-name buffer-file-name)))))

(deftest test-write-region-with-visit-t-sets-visited-name ()
  "write-region with VISIT=t should set visited file name."
  (with-mock-fs '()
    (with-temp-buffer
      (insert "content")
      (write-region nil nil "/mock:/file.txt" nil t)
      (assert-equal "/mock:/file.txt" buffer-file-name))))

;;; delete-file tests

(deftest test-delete-file-removes-file ()
  "delete-file removes a file from the mock filesystem."
  (with-mock-fs '(("/file.txt" . "content"))
    (assert-true (file-exists-p "/mock:/file.txt"))
    (delete-file "/mock:/file.txt")
    (assert-nil (file-exists-p "/mock:/file.txt"))))

(deftest test-delete-file-signals-error-for-missing ()
  "delete-file signals error for nonexistent file."
  (with-mock-fs '()
    (assert-raises 'file-missing
      (delete-file "/mock:/nonexistent.txt"))))

;;; directory-files tests

(deftest test-directory-files-lists-contents ()
  "directory-files lists directory contents."
  (with-mock-fs '(("/dir/" . nil)
                  ("/dir/a.txt" . "a")
                  ("/dir/b.txt" . "b"))
    (let ((files (directory-files "/mock:/dir")))
      (assert-true (member "a.txt" files))
      (assert-true (member "b.txt" files)))))

(deftest test-directory-files-with-full-names ()
  "directory-files with FULL returns absolute paths."
  (with-mock-fs '(("/dir/" . nil)
                  ("/dir/file.txt" . "content"))
    (let ((files (directory-files "/mock:/dir" t)))
      (assert-true (member "/mock:/dir/file.txt" files)))))

(deftest test-insert-directory-lists-files ()
  "insert-directory inserts directory listing into buffer."
  (with-mock-fs '(("/dir/" . nil)
                  ("/dir/a.txt" . "aaa")
                  ("/dir/b.txt" . "bbb"))
    (with-temp-buffer
      (insert-directory "/mock:/dir/" nil)
      (assert-true (string-match-p "a.txt" (buffer-string)))
      (assert-true (string-match-p "b.txt" (buffer-string))))))

;;; make-directory tests

(deftest test-make-directory-creates-directory ()
  "make-directory creates a new directory."
  (with-mock-fs '()
    (make-directory "/mock:/newdir")
    (assert-true (file-directory-p "/mock:/newdir"))))

(deftest test-make-directory-with-parents ()
  "make-directory with PARENTS creates parent directories."
  (with-mock-fs '()
    (make-directory "/mock:/a/b/c" t)
    (assert-true (file-directory-p "/mock:/a"))
    (assert-true (file-directory-p "/mock:/a/b"))
    (assert-true (file-directory-p "/mock:/a/b/c"))))

;;; delete-directory tests

(deftest test-delete-directory-removes-empty-dir ()
  "delete-directory removes an empty directory."
  (with-mock-fs '(("/emptydir/" . nil))
    (delete-directory "/mock:/emptydir")
    (assert-nil (file-exists-p "/mock:/emptydir"))))

;;; copy-file tests

(deftest test-copy-file-copies-content ()
  "copy-file copies file content to new location."
  (with-mock-fs '(("/source.txt" . "content"))
    (copy-file "/mock:/source.txt" "/mock:/dest.txt")
    (assert-true (file-exists-p "/mock:/dest.txt"))
    (with-temp-buffer
      (insert-file-contents "/mock:/dest.txt")
      (assert-equal "content" (buffer-string)))))

;;; rename-file tests

(deftest test-rename-file-moves-file ()
  "rename-file moves file to new location."
  (with-mock-fs '(("/old.txt" . "content"))
    (rename-file "/mock:/old.txt" "/mock:/new.txt")
    (assert-nil (file-exists-p "/mock:/old.txt"))
    (assert-true (file-exists-p "/mock:/new.txt"))
    (with-temp-buffer
      (insert-file-contents "/mock:/new.txt")
      (assert-equal "content" (buffer-string)))))

;;; Major mode activation tests

(deftest test-find-file-activates-emacs-lisp-mode-for-el-file ()
  "find-file activates emacs-lisp-mode for .el files in mock filesystem."
  (with-mock-fs '(("/test.el" . "(defun foo () 42)"))
    (let ((buf (find-file-noselect "/mock:/test.el")))
      (unwind-protect
          (with-current-buffer buf
            (assert-equal 'emacs-lisp-mode major-mode)
            (assert-equal "(defun foo () 42)" (buffer-string)))
        (kill-buffer buf)))))

(deftest test-find-file-activates-python-mode-for-py-file ()
  "find-file activates python-mode for .py files in mock filesystem."
  (with-mock-fs '(("/script.py" . "def hello():\n    print('hi')"))
    (let ((buf (find-file-noselect "/mock:/script.py")))
      (unwind-protect
          (with-current-buffer buf
            ;; python-mode or python-ts-mode depending on Emacs config
            (assert-true (memq major-mode '(python-mode python-ts-mode)))
            (assert-equal "def hello():\n    print('hi')" (buffer-string)))
        (kill-buffer buf)))))

(deftest test-find-file-noselect-on-nonexistent-file ()
  "find-file-noselect works for non-existent files (creating new file)."
  (with-mock-fs '(("/projects/" . nil))
    (let ((buf (find-file-noselect "/mock:/projects/new-file.el")))
      (unwind-protect
          (with-current-buffer buf
            ;; buffer-file-name should be set
            (assert-equal "/mock:/projects/new-file.el" buffer-file-name)
            ;; Major mode should be activated based on extension
            (assert-equal 'emacs-lisp-mode major-mode)
            ;; Buffer should be empty (file doesn't exist)
            (assert-equal "" (buffer-string)))
        (kill-buffer buf)))))

;;; file-truename tests

(deftest test-file-truename-returns-normalized-path ()
  "file-truename returns the normalized absolute path."
  (with-mock-fs '(("/home/user/file.txt" . "content"))
    (assert-equal "/mock:/home/user/file.txt"
                  (file-truename "/mock:/home/user/file.txt"))))

(deftest test-file-truename-resolves-dot-components ()
  "file-truename resolves . and .. in paths."
  (with-mock-fs '(("/home/user/file.txt" . "content"))
    (assert-equal "/mock:/home/user/file.txt"
                  (file-truename "/mock:/home/user/./file.txt"))
    (assert-equal "/mock:/home/file.txt"
                  (file-truename "/mock:/home/user/../file.txt"))))

;;; expand-file-name tests

(deftest test-expand-file-name-with-absolute-mock-path ()
  "expand-file-name returns normalized path for absolute /mock: paths."
  (with-mock-fs '(("/home/user/file.txt" . "content"))
    (assert-equal "/mock:/home/user/file.txt"
                  (expand-file-name "/mock:/home/user/file.txt"))))

(deftest test-expand-file-name-with-relative-path-and-mock-default ()
  "expand-file-name expands relative paths against /mock: default-directory."
  (with-mock-fs '(("/home/user/" . nil))
    (assert-equal "/mock:/home/user/file.txt"
                  (expand-file-name "file.txt" "/mock:/home/user/"))))

(deftest test-expand-file-name-resolves-dot-components ()
  "expand-file-name resolves . and .. components."
  (with-mock-fs '()
    (assert-equal "/mock:/home/file.txt"
                  (expand-file-name "/mock:/home/user/../file.txt"))
    (assert-equal "/mock:/home/user/file.txt"
                  (expand-file-name "/mock:/home/user/./file.txt"))))

(deftest test-expand-file-name-absolute-real-path-with-mock-default ()
  "expand-file-name does not add /mock: to absolute real paths."
  (with-mock-fs '()
    ;; An absolute real path should stay real even if default-directory is mock
    (assert-equal "/tmp/foo"
                  (expand-file-name "/tmp/foo" "/mock:/some/dir/"))))

(deftest test-expand-file-name-mock-root ()
  "expand-file-name handles /mock: (bare prefix) correctly."
  (with-mock-fs '()
    (assert-equal "/mock:/"
                  (expand-file-name "/mock:" nil))))

;;; file-readable-p tests

(deftest test-file-readable-p-returns-true-for-existing-file ()
  "file-readable-p returns t for files that exist."
  (with-mock-fs '(("/readable.txt" . "content"))
    (assert-true (file-readable-p "/mock:/readable.txt"))))

(deftest test-file-readable-p-returns-nil-for-missing-file ()
  "file-readable-p returns nil for nonexistent files."
  (with-mock-fs '()
    (assert-nil (file-readable-p "/mock:/nonexistent.txt"))))

(deftest test-file-readable-p-returns-true-for-directory ()
  "file-readable-p returns t for directories."
  (with-mock-fs '(("/mydir/" . nil))
    (assert-true (file-readable-p "/mock:/mydir/"))))

;;; file-writable-p tests

(deftest test-file-writable-p-returns-true-for-existing-file ()
  "file-writable-p returns t for files that exist."
  (with-mock-fs '(("/writable.txt" . "content"))
    (assert-true (file-writable-p "/mock:/writable.txt"))))

(deftest test-file-writable-p-returns-true-when-parent-exists ()
  "file-writable-p returns t for non-existent file if parent dir exists."
  (with-mock-fs '(("/mydir/" . nil))
    (assert-true (file-writable-p "/mock:/mydir/newfile.txt"))))

(deftest test-file-writable-p-returns-nil-when-parent-missing ()
  "file-writable-p returns nil if parent directory doesn't exist."
  (with-mock-fs '()
    (assert-nil (file-writable-p "/mock:/nonexistent/file.txt"))))

(deftest test-file-writable-p-returns-t-not-entry ()
  "file-writable-p returns exactly t, not the filesystem entry."
  (with-mock-fs '(("/file.txt" . "content"))
    (assert-equal t (file-writable-p "/mock:/file.txt"))))

;;; file-modes tests

(deftest test-file-modes-returns-default-for-file ()
  "file-modes returns default #o644 for files."
  (with-mock-fs '(("/file.txt" . "content"))
    (assert-equal #o644 (file-modes "/mock:/file.txt"))))

(deftest test-file-modes-returns-default-for-directory ()
  "file-modes returns default #o755 for directories."
  (with-mock-fs '(("/mydir/" . nil))
    (assert-equal #o755 (file-modes "/mock:/mydir/"))))

(deftest test-file-modes-returns-nil-for-missing ()
  "file-modes returns nil for nonexistent files."
  (with-mock-fs '()
    (assert-nil (file-modes "/mock:/nonexistent.txt"))))

(deftest test-set-file-modes-changes-permissions ()
  "set-file-modes changes file permissions."
  (with-mock-fs '(("/file.txt" . "content"))
    (set-file-modes "/mock:/file.txt" #o755)
    (assert-equal #o755 (file-modes "/mock:/file.txt"))))

;;; file-attributes tests

(deftest test-file-attributes-returns-nil-for-missing ()
  "file-attributes returns nil for nonexistent files."
  (with-mock-fs '()
    (assert-nil (file-attributes "/mock:/nonexistent.txt"))))

(deftest test-file-attributes-returns-list-for-file ()
  "file-attributes returns attribute list for existing file."
  (with-mock-fs '(("/file.txt" . "hello"))
    (let ((attrs (file-attributes "/mock:/file.txt")))
      (assert-true (listp attrs))
      (assert-equal 12 (length attrs))
      ;; Element 0: nil for regular file
      (assert-nil (nth 0 attrs))
      ;; Element 7: size
      (assert-equal 5 (nth 7 attrs))
      ;; Element 8: mode string starts with -
      (assert-true (string-prefix-p "-" (nth 8 attrs))))))

(deftest test-file-attributes-returns-t-for-directory ()
  "file-attributes returns t as first element for directories."
  (with-mock-fs '(("/mydir/" . nil))
    (let ((attrs (file-attributes "/mock:/mydir/")))
      (assert-true (nth 0 attrs))
      ;; Mode string starts with d
      (assert-true (string-prefix-p "d" (nth 8 attrs))))))

(deftest test-file-attributes-mode-string-format ()
  "file-attributes returns properly formatted mode string."
  (with-mock-fs '(("/file.txt" . "x"))
    (let* ((attrs (file-attributes "/mock:/file.txt"))
           (mode (nth 8 attrs)))
      ;; Default file permissions are #o644 = -rw-r--r--
      (assert-equal "-rw-r--r--" mode))))

;;; directory-file-name tests

(deftest test-directory-file-name-preserves-mock-root ()
  "directory-file-name preserves /mock:/ as root."
  (with-mock-fs '()
    (assert-equal "/mock:/" (directory-file-name "/mock:/"))))

(deftest test-directory-file-name-strips-trailing-slash ()
  "directory-file-name strips trailing slash from non-root paths."
  (with-mock-fs '(("/foo/" . nil))
    (assert-equal "/mock:/foo" (directory-file-name "/mock:/foo/"))))

;;; process handling tests

(deftest test-process-file-works-with-mock-default-directory ()
  "process-file works when default-directory is a mock path."
  (with-mock-fs '(("/project/" . nil))
    (let ((default-directory "/mock:/project/"))
      ;; Should not error - uses real directory internally
      (assert-equal 0 (process-file "true")))))

(deftest test-start-file-process-works-with-mock-default-directory ()
  "start-file-process works when default-directory is a mock path."
  (with-mock-fs '(("/project/" . nil))
    (let ((default-directory "/mock:/project/"))
      ;; Should not error - uses real directory internally
      (let ((proc (start-file-process "test" nil "true")))
        (assert-true (processp proc))
        (while (process-live-p proc)
          (sleep-for 0.01))))))

(deftest test-shell-command-to-string-works-with-mock-default-directory ()
  "shell-command-to-string works when default-directory is a mock path."
  (with-mock-fs '(("/project/" . nil))
    (let ((default-directory "/mock:/project/"))
      ;; Should execute without error via call-process advice
      (let ((output (shell-command-to-string "echo hello")))
        (assert-true (string-match-p "hello" output))))))

;;; make-temp-file integration tests

(deftest test-make-temp-file-works-with-mock-temp-dir ()
  "make-temp-file creates files in mock filesystem when temporary-file-directory is set."
  (with-mock-fs '(("/tmp/" . nil))
    (let ((temporary-file-directory "/mock:/tmp/"))
      (let ((temp-path (make-temp-file "test-")))
        ;; make-temp-file returns the full path
        (assert-true (string-prefix-p "/mock:/tmp/test-" temp-path))
        ;; File should exist in mock filesystem
        (assert-true (file-exists-p temp-path))
        ;; Should be a regular file
        (assert-true (file-regular-p temp-path))))))

(deftest test-make-temp-file-creates-directory-with-dir-flag ()
  "make-temp-file with DIR-FLAG creates directory in mock filesystem."
  (with-mock-fs '(("/tmp/" . nil))
    (let ((temporary-file-directory "/mock:/tmp/"))
      (let ((temp-dir (make-temp-file "testdir-" t)))
        (assert-true (string-prefix-p "/mock:/tmp/testdir-" temp-dir))
        (assert-true (file-directory-p temp-dir))))))

;;; Graceful degradation outside with-mock-fs tests

;; When a /mock: path is operated on with no active mock filesystem
;; (`mock-fs--current' is nil), operations must degrade gracefully - the
;; path behaves like an ordinary non-existent path - rather than crash
;; with an opaque `(wrong-type-argument hash-table-p nil)'.

(deftest test-file-truename-outside-with-mock-fs-does-not-crash ()
  "file-truename on a /mock: path outside with-mock-fs returns a string, no crash."
  (let ((mock-fs--current nil))
    (let ((result (file-truename "/mock:/nope")))
      (assert-true (stringp result)))))

(deftest test-file-exists-p-outside-with-mock-fs-returns-nil ()
  "file-exists-p on a /mock: path outside with-mock-fs returns nil."
  (let ((mock-fs--current nil))
    (assert-nil (file-exists-p "/mock:/nope"))))

(deftest test-file-directory-p-outside-with-mock-fs-returns-nil ()
  "file-directory-p on a /mock: path outside with-mock-fs returns nil."
  (let ((mock-fs--current nil))
    (assert-nil (file-directory-p "/mock:/nope"))))

(provide 'mock-fs-test)
;;; mock-fs-test.el ends here
