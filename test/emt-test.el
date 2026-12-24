;;; emt-test.el --- ERT tests for EMT  -*- lexical-binding: t; -*-

(require 'ert)
(require 'cl-lib)
(require 'subword)

(add-to-list 'load-path
             (file-name-directory
              (directory-file-name
               (file-name-directory (or load-file-name buffer-file-name)))))
(require 'emt)

(declare-function emt--segment nil (str &optional use-hmm))

(defconst emt-test--module-path
  (expand-file-name (concat "module/target/release/"
                            (unless (eq system-type 'windows-nt) "lib")
                            "emt_module" module-file-suffix)
                    (file-name-directory
                     (directory-file-name
                      (file-name-directory (or load-file-name buffer-file-name)))))
  "Path to the locally built EMT test module.")

(defmacro emt-test--with-module (&rest body)
  "Run BODY with the local EMT module loaded."
  `(let ((emt-lib-path emt-test--module-path)
         (emt--native-version nil))
     (emt-ensure)
     ,@body))

(ert-deftest emt-test-native-module-reports-release-tag ()
  (let ((emt--native-version nil))
    (module-load emt-test--module-path)
    (should (equal emt--native-version emt--module-version))))

(ert-deftest emt-test-segment-vector ()
  (emt-test--with-module
   (should (equal (append (emt-segment "测试封装功能") nil)
                  '((0 . 2) (2 . 4) (4 . 6))))))

(ert-deftest emt-test-hmm-default-and-opt-out ()
  (emt-test--with-module
   (should emt-use-hmm)
   (should (equal (emt-segment "小红书") [(0 . 3)]))
   (let ((emt-use-hmm nil))
     (should (equal (emt-split "小红书") '((0 . 1) (1 . 2) (2 . 3)))))
   (should (equal (emt--segment "小红书") [(0 . 1) (1 . 2) (2 . 3)]))))

(ert-deftest emt-test-hmm-toggle-updates-word-boundaries ()
  (emt-test--with-module
   (dolist (emt-use-cache '(t nil))
     (with-temp-buffer
       (insert "小红书")
       (emt-mode 1)
       (dolist (hmm '(t nil t))
         (setq-local emt-use-hmm hmm)
         (goto-char (point-min))
         (should (equal (emt-word-at-point-or-forward) (if hmm "小红书" "小")))
         (forward-word 1)
         (should (= (point) (if hmm 4 2))))))))

(ert-deftest emt-test-hmm-legacy-module-falls-back ()
  (let ((emt-lib-path (locate-library "emt"))
        (emt--native-version nil)
        (emt-use-hmm t)
        warnings)
    (cl-letf (((symbol-function 'module-load) #'ignore)
              ((symbol-function 'emt--segment) (lambda (_str) [(0 . 1) (1 . 2)]))
              ((symbol-function 'yes-or-no-p) (lambda (_) (ert-fail "Unexpected prompt")))
              ((symbol-function 'display-warning)
               (lambda (_type text) (push text warnings))))
      (should (equal (emt-segment "杭研") [(0 . 1) (1 . 2)]))
      (should (equal (emt-split "杭研") '((0 . 1) (1 . 2))))
      (should (= (length warnings) 1))
      (should (string-match-p "M-x emt-ensure" (car warnings))))))

(ert-deftest emt-test-mode-adjusts-forward-word ()
  (emt-test--with-module
   (with-temp-buffer
     (insert "测试封装功能")
     (goto-char (point-min))
     (let ((plain (progn (forward-word 1) (point))))
       (goto-char (point-min))
       (emt-mode 1)
       (forward-word 1)
       (should (= plain 7))
       (should (= (point) 3))))))

(ert-deftest emt-test-transpose-words-with-mode ()
  (emt-test--with-module
   (with-temp-buffer
     (insert "测试封装功能")
     (goto-char (point-min))
     (emt-mode 1)
     (transpose-words 1)
     (should (equal (buffer-string) "封装测试功能")))))

(ert-deftest emt-test-wrapper-motion-works-without-mode ()
  (emt-test--with-module
   (with-temp-buffer
     (insert "测试封装功能")
     (goto-char (point-min))
     (emt-forward-word 1)
     (should (= (point) 3)))))

(ert-deftest emt-test-cache-reuses-run-until-edit-or-narrowing ()
  (emt-test--with-module
   (with-temp-buffer
     (dotimes (_ 200) (insert "测试"))
     (goto-char 1)
     (emt-mode 1)
     (let ((scan (symbol-function 'emt--cjk-run-at)) (scans 0))
       (cl-letf (((symbol-function 'emt--cjk-run-at)
                  (lambda (pos) (cl-incf scans) (funcall scan pos))))
         (dotimes (_ 200) (forward-word 1))
         (should (= (point) (point-max)))
         (should (= scans 1))))
     (goto-char 2)
     (save-restriction
       (narrow-to-region 2 3)
       (should (equal (emt-bounds-at-point) '(2 . 3))))
     (should (equal (emt-bounds-at-point) '(1 . 3)))
     (delete-char 1)
     (insert " ")
     (goto-char 1)
     (should (equal (emt-bounds-at-point) '(1 . 2))))))

(ert-deftest emt-test-mode-restores-boundaries-once ()
  (dolist (use-subword '(nil t))
    (with-temp-buffer
      (when use-subword (subword-mode 1))
      (let ((original find-word-boundary-function-table)
            (local (local-variable-p 'find-word-boundary-function-table)))
        (emt-mode 0)
        (emt-mode 1)
        (emt-mode 1)
        (emt-mode 0)
        (should (eq original find-word-boundary-function-table))
        (emt-mode 0)
        (should (eq local (local-variable-p 'find-word-boundary-function-table)))
        (should (eq original find-word-boundary-function-table))))))

(ert-deftest emt-test-mode-preserves-a-later-boundary-table ()
  (with-temp-buffer
    (emt-mode 1)
    (subword-mode 1)
    (let ((table find-word-boundary-function-table))
      (emt-mode 0)
      (should (eq table find-word-boundary-function-table)))))

(ert-deftest emt-test-mode-enable-does-not-require-module ()
  (let ((emt-lib-path (make-temp-name "emt-missing-module-"))
        (emt--native-version nil))
    (with-temp-buffer
      (emt-mode 1)
      (should emt-mode))))

(ert-deftest emt-test-non-han-bounds-return-nil ()
  (emt-test--with-module
   (with-temp-buffer
     (insert "plain ascii")
     (goto-char (point-min))
     (should-not (emt-bounds-at-point)))))

(ert-deftest emt-test-public-directional-bounds ()
  (emt-test--with-module
   (with-temp-buffer
     (insert "测试封装功能")
     (goto-char (point-min))
     (should (equal (emt-bounds-at-point-or-forward) '(1 . 3)))
     (emt-forward-word)
     (should (equal (emt-bounds-at-point-or-forward) '(3 . 5)))
     (should (equal (emt-bounds-at-point-or-backward) '(1 . 3))))))

(ert-deftest emt-test-ensure-missing-module-signals-user-error ()
  (let ((emt-lib-path (make-temp-name "emt-missing-module-"))
        (emt--native-version nil))
    (should-error (emt-ensure) :type 'user-error)))

(ert-deftest emt-test-ensure-compares-release-versions ()
  (let ((emt-lib-path emt-test--module-path)
        (emt--module-version "v0.12.2") (emt--native-version nil) prompt)
    (cl-letf (((symbol-function 'module-load) #'ignore)
              ((symbol-function 'emt--segment) (lambda (_str &optional _hmm) []))
              ((symbol-function 'yes-or-no-p) (lambda (text) (setq prompt text) nil)))
      (call-interactively #'emt-ensure)
      (should (equal emt--native-version "v0.12.2"))
      (emt--check-module-version "v0.12.10" t)
      (should-not prompt)
      (setq emt--module-version "v0.12.10")
      (emt--check-module-version "v0.12.3" t)
      (should (string-match-p (regexp-quote "v0.12.3") prompt))
      (should (string-match-p (regexp-quote "v0.12.10") prompt)))))

(ert-deftest emt-test-no-unpublished-arm-builds ()
  (dolist (os '(gnu/linux windows-nt))
    (should-error (emt--module-asset os "aarch64") :type 'user-error)))

(defmacro emt-test--with-install-dir (&rest body)
  "Run BODY with a temporary install location and a real module payload."
  `(let* ((dir (make-temp-file "emt-install-" t))
          (emt-lib-path (expand-file-name (file-name-nondirectory emt-test--module-path) dir))
          (emt--native-version nil))
     (unwind-protect
         (cl-letf (((symbol-function 'url-copy-file)
                    (lambda (_url path &rest _) (copy-file emt-test--module-path path t))))
           ,@body)
       (delete-directory dir t))))

(ert-deftest emt-test-download-loads-real-module ()
  (emt-test--with-install-dir
   (cl-letf (((symbol-function 'yes-or-no-p) (lambda (_) t)))
     (call-interactively #'emt-ensure)
     (should (equal emt--native-version emt--module-version))
     (should (equal (emt-segment "小红书") [(0 . 3)])))))

(ert-deftest emt-test-update-checks-current-path-without-reloading ()
  (emt-test--with-install-dir
   (setq emt--native-version 'legacy)
   (let ((prompts 0))
     (cl-letf (((symbol-function 'yes-or-no-p) (lambda (_) (cl-incf prompts) t)))
       (call-interactively #'emt-ensure)
       (call-interactively #'emt-ensure)
       (should (= prompts 1))
       (should (eq emt--native-version 'legacy))
       (let ((emt-lib-path (expand-file-name "other" dir)))
         (with-temp-file emt-lib-path (insert "invalid"))
         (should-error (call-interactively #'emt-ensure) :type 'user-error))))))

(ert-deftest emt-test-download-failure-preserves-installed-module ()
  (emt-test--with-install-dir
   (copy-file emt-test--module-path emt-lib-path)
   (dolist (response '("partial" "Not Found" "emacs_module_init"))
     (cl-letf (((symbol-function 'url-copy-file)
                (lambda (_url path &rest _)
                  (with-temp-file path (insert response))
                  (when (equal response "partial") (error "Interrupted")))))
       (should-error (emt-download-module))))
   (let ((emt--module-version "v999.0.0"))
     (should-error (emt-download-module) :type 'user-error))
   (should (= 3 (length (directory-files dir))))
   (should (equal (emt--probe-module emt-lib-path) emt--module-version))))

(provide 'emt-test)

;;; emt-test.el ends here
