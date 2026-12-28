;;; passages-test.el --- Editing reading notes -*- lexical-binding: t; -*-

(require 'ert)
(require 'passages)

(defconst passages-test-book
  (expand-file-name "Three.epub" (file-name-directory load-file-name)))

(ert-deftest passages-backfill-delete-and-undo-in-epub-notes ()
  (let* ((dir (make-temp-file "passages-" t))
         (book (expand-file-name "Three.epub" dir))
         (notes (concat book ".notes.org"))
         (auto-mode-alist (cons '("\\.epub\\'" . nov-mode) auto-mode-alist))
         (nov-save-place-file nil)
         (transient-mark-mode t)
         (passages-directory nil)
         (passages-use-citar nil)
         (passages-use-denote nil))
    (unwind-protect
        (save-window-excursion
          (delete-other-windows)
          (copy-file passages-test-book book)
          (find-file book)
          (passages-doc-mode 1)
          ;; Read chapters 1 and 3, then go back for the missed passage.
          (execute-kbd-macro (kbd "n C-SPC M-> e First SPC note. C-x C-s"))
          (execute-kbd-macro (kbd "C-x o n n C-SPC M-> e Last SPC note. C-x C-s"))
          (let ((original (buffer-string)))
            (execute-kbd-macro (kbd "C-x o p C-SPC M-> e Middle RET RET Thoughts C-x C-s"))
            (save-excursion
              (goto-char (point-min))
              (dolist (text '("Morning light" "First note." "Noon sky" "Middle"
                              "Thoughts" "Evening glow" "Last note."))
                (should (search-forward text nil t))
                (should-not (invisible-p (1- (point))))))
            (let ((complete (buffer-string)))
              (execute-kbd-macro (kbd "C-c e k y"))
              (execute-kbd-macro (kbd "C-x C-s"))
              (should (equal (buffer-string) original))
              (execute-kbd-macro (kbd "C-_ C-x C-s"))
              (kill-buffer)
              (find-file notes)
              (should (equal (buffer-string) complete)))))
      (dolist (file (list book notes))
        (when-let* ((buffer (find-buffer-visiting file)))
          (kill-buffer buffer)))
      (delete-directory dir t))))
