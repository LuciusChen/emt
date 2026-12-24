;;; emt.el --- Han word boundaries via jieba-rs  -*- lexical-binding: t; -*-

;; Copyright (C) 2023 Roife Wu

;; Author: Roife Wu <roifewu@gmail.com>
;; Maintainer: LuciusChen
;; URL: https://github.com/LuciusChen/emt
;; Version: 0.12.3
;; Package-Requires: ((emacs "26.1"))
;; Keywords: chinese, cjk, tokenizer, natural language, segmentation

;; This file is NOT a part of GNU Emacs.

;; This file is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation; either version 3, or (at your option)
;; any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; For a full copy of the GNU General Public License
;; see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; EMT provides Han word boundaries backed by jieba-rs.  It keeps the `emt'
;; package name and compatibility surface for existing users.  In `emt-mode',
;; it integrates with `find-word-boundary-function-table' so built-in word
;; motion commands like `forward-word' and `kill-word' become segmentation
;; aware for Chinese text.  Compatibility wrappers are retained for callers
;; that want EMT behavior without enabling the minor mode.

;;; Code:

(require 'thingatpt)

(declare-function emt--segment nil (str &optional use-hmm))

;;; Customize

(defgroup emt ()
  "Han word boundaries backed by jieba-rs."
  :group 'chinese
  :prefix "emt-")

(defcustom emt-use-hmm t
  "Use jieba's hidden Markov model to recognize words outside the dictionary.
The model runs locally.  Set this to nil for dictionary-only segmentation."
  :type 'boolean
  :group 'emt)

(defcustom emt-use-cache t
  "Cache segmentation results for contiguous Han runs if non-nil."
  :type 'boolean
  :group 'emt)

(defcustom emt-lib-path
  (expand-file-name (concat "modules/libemt_module" module-file-suffix)
                    user-emacs-directory)
  "The path to the dynamic library for emt."
  :type 'string
  :group 'emt)

;;; Internal variables

(defconst emt--module-version "v0.12.3"
  "Release tag of the dynamic module shipped with this EMT package.")

(defconst emt--han-ranges
  '((#x3400 . #x4DBF)
    (#x4E00 . #x9FFF)
    (#xF900 . #xFAFF)
    (#x20000 . #x2A6DF)
    (#x2A700 . #x2B73F)
    (#x2B740 . #x2B81F)
    (#x2B820 . #x2CEAF)
    (#x2CEB0 . #x2EBEF)
    (#x2EBF0 . #x2EE5F)
    (#x2F800 . #x2FA1F)
    (#x30000 . #x3134F)
    (#x31350 . #x323AF))
  "Unicode ranges treated as Han by EMT.")

(defconst emt--empty-char-table
  (make-char-table nil)
  "Used to disable EMT's boundary hook while EMT is already searching.")

(defconst emt--han-chars
  (mapconcat (lambda (range) (format "%c-%c" (car range) (cdr range))) emt--han-ranges "")
  "Han ranges for `skip-chars-forward' and `skip-chars-backward'.")

(defvar emt--native-version nil
  "Loaded module tag, `legacy' for dictionary-only builds, or nil before load.")

(defvar-local emt--cache nil
  "Buffer-local cache for Han run segmentation results.")

(defvar-local emt--cache-context nil
  "Modification tick and accessible region for `emt--cache'.")

(defvar-local emt--last-run nil
  "Most recent Han run, so adjacent word motions need no rescan.")

(defvar-local emt--saved-boundaries nil
  "Boundary tables owned by EMT as (INSTALLED WAS-LOCAL ORIGINAL).")

;;; Helpers

(defun emt--boundary-table ()
  "Reuse EMT's current table or add Han handlers to a copy of the active one."
  (unless (boundp 'find-word-boundary-function-table)
    (user-error "EMT requires Emacs with find-word-boundary-function-table support"))
  (let ((base find-word-boundary-function-table))
    (if (and emt--saved-boundaries (eq base (car emt--saved-boundaries)))
        base
      (let ((table (if (char-table-p base) (copy-sequence base) (make-char-table nil))))
        (dolist (range emt--han-ranges table)
          (set-char-table-range table range #'emt--find-word-boundary))))))

(defun emt--cjk-run-at (pos)
  "Find the contiguous Han run containing POS, or nil."
  (save-excursion
    (goto-char pos)
    (when (> (skip-chars-forward emt--han-chars) 0)
      (let ((end (point)))
        (skip-chars-backward emt--han-chars)
        (cons (point) end)))))

(defun emt--run-at (pos)
  "Reuse the last Han run at POS until the text or narrowing changes."
  (if (not emt-use-cache)
      (emt--cjk-run-at pos)
    (let ((context (list (buffer-chars-modified-tick) (point-min) (point-max))))
      (unless (equal context emt--cache-context)
        (setq emt--cache-context context
              emt--last-run nil
              emt--cache (make-hash-table :test #'equal))))
    (if (and emt--last-run (<= (car emt--last-run) pos) (< pos (cdr emt--last-run)))
        emt--last-run
      (setq emt--last-run (emt--cjk-run-at pos)))))

(defun emt--segment-index-at (segments offset)
  "Return the index in SEGMENTS whose half-open range contains OFFSET."
  (let ((low 0)
        (high (1- (length segments)))
        found)
    (while (and (not found) (<= low high))
      (let* ((mid (+ low (ash (- high low) -1)))
             (segment (aref segments mid))
             (beg (car segment))
             (end (cdr segment)))
        (cond
         ((< offset beg)
          (setq high (1- mid)))
         ((>= offset end)
          (setq low (1+ mid)))
         (t
          (setq found mid)))))
    found))

(defun emt--segment-run (run)
  "Return the segment vector for RUN under the current HMM setting."
  (let ((key (cons (and emt-use-hmm t) run)))
    (or (and emt-use-cache (gethash key emt--cache))
        (let ((segments (emt-segment (buffer-substring-no-properties (car run) (cdr run)))))
          (when emt-use-cache (puthash key segments emt--cache))
          segments))))

(defun emt--bounds-at-buffer-position (pos)
  "Return the Han word bounds containing POS, or nil."
  (when-let* ((run (emt--run-at pos))
              (segments (emt--segment-run run))
              (index (emt--segment-index-at segments (- pos (car run)))))
    (let ((segment (aref segments index)))
      (cons (+ (car run) (car segment)) (+ (car run) (cdr segment))))))

(defun emt--bounds-at-point-internal (direction)
  "Return Han word bounds around point.

If DIRECTION is `forward', prefer the word after point when point is on a
boundary.  If DIRECTION is `backward', prefer the word before point."
  (let ((pos (point)))
    (or (and (eq direction 'backward)
             (> pos (point-min))
             (emt--bounds-at-buffer-position (1- pos)))
        (and (< pos (point-max))
             (emt--bounds-at-buffer-position pos))
        (and (> pos (point-min))
             (emt--bounds-at-buffer-position (1- pos))))))

(defun emt--word-at-point (direction)
  "Return the word at point, preferring DIRECTION when on a boundary."
  (if-let* ((bounds (emt--bounds-at-point-internal direction)))
      (buffer-substring-no-properties (car bounds) (cdr bounds))
    (word-at-point t)))

(defun emt--load-module (file)
  "Load FILE and return its version, inferring unversioned releases by arity."
  (module-load (expand-file-name file))
  (unless (fboundp 'emt--segment)
    (setq emt--native-version nil)
    (user-error "Missing emt--segment in %s" file))
  ;; v0.12.2 was the only unversioned release with HMM.
  (setq emt--native-version
        (or emt--native-version
            (if (eq (cdr (func-arity #'emt--segment)) 1) 'legacy "v0.12.2"))))

(defun emt--probe-module (file)
  "Test FILE in a fresh Emacs and return its version without reloading EMT."
  (with-temp-buffer
    (unless (eq 0 (call-process
                   (expand-file-name invocation-name invocation-directory)
                   nil '(t nil) nil "-Q" "--batch" "-l" (symbol-file 'emt--load-module 'defun)
                   "--eval" (prin1-to-string
                             `(progn
                                (emt--load-module ,(expand-file-name file))
                                (unless (equal (emt-split "测试") '((0 . 2))) (kill-emacs 1))
                                (prin1 emt--native-version)))))
      (user-error "Cannot load or segment with EMT module %s" file))
    (goto-char (point-min))
    (read (current-buffer))))

(defun emt--restart-message (version)
  "Tell the user how to activate VERSION."
  (message "EMT module %s installed.  Restart Emacs to use it." version))

(defun emt--check-module-version (version prompt)
  "Offer an update for VERSION when PROMPT is non-nil, otherwise warn once."
  (let ((notice (cond ((eq version 'legacy) "This EMT module cannot use HMM.")
                      ((version< (substring version 1) (substring emt--module-version 1))
                       (format "EMT module %s is outdated." version)))))
    (cond
     ((and prompt notice)
      (when (yes-or-no-p (format "%s  Download %s from GitHub (requires restart)? "
                                 notice emt--module-version))
        (emt-download-module)))
     (notice (display-warning 'emt (concat notice "  Run M-x emt-ensure to update.")))
     ((not (equal version emt--native-version)) (emt--restart-message version)))))

(defun emt--install-module-file (url path)
  "Verify the download from URL before replacing PATH."
  (let* ((target (file-truename path))
         (temp (make-temp-file (expand-file-name ".emt-" (file-name-directory target))
                               nil module-file-suffix)))
    (unwind-protect
        (progn
          (url-copy-file url temp t)
          (unless (equal (emt--probe-module temp) emt--module-version)
            (user-error "Downloaded EMT module does not match %s" emt--module-version))
          (rename-file temp target t))
      (when (file-exists-p temp) (delete-file temp)))))

(defun emt--find-word-boundary (pos limit)
  "Move from POS to the nearest Han word boundary without crossing LIMIT."
  (let* ((find-word-boundary-function-table emt--empty-char-table)
         (bounds (emt--bounds-at-buffer-position pos)))
    (cond ((not bounds) (if (< pos limit) limit pos))
          ((< pos limit) (min (cdr bounds) limit))
          (t (max (car bounds) limit)))))

;;; Public API

(defun emt-segment (str)
  "Split STR into a vector of word bounds (BEG . END).
Use `emt-use-hmm' to control recognition of unknown words."
  (emt-ensure)
  (let ((segments (if (eq emt--native-version 'legacy)
                      (emt--segment str)
                    (emt--segment str emt-use-hmm))))
    (if (vectorp segments)
        segments
      (vconcat segments))))

(defun emt-split (str)
  "Split STR into a list of word bounds (BEG . END)."
  (append (emt-segment str) nil))

(defun emt-get-arch ()
  "Return the CPU architecture string for the current system."
  (cond
   ((string-match-p "aarch64\\|arm64" system-configuration) "aarch64")
   ((string-match-p "x86_64" system-configuration) "x86_64")
   (t (user-error "Unsupported architecture: %s" system-configuration))))

(defun emt--module-asset (os arch)
  "Return the published module filename for OS and ARCH."
  (pcase (cons os arch)
    ('(darwin . "aarch64")    "libEMT-aarch64-apple-darwin.dylib")
    ('(darwin . "x86_64")     "libEMT-x86_64-apple-darwin.dylib")
    ('(gnu/linux . "x86_64")  "libEMT-x86_64-unknown-linux-gnu.so")
    ('(windows-nt . "x86_64") "libEMT-x86_64-pc-windows-msvc.dll")
    (_ (user-error "No pre-built EMT module for %s/%s.  Build from source" os arch))))

;;;###autoload
(defun emt-bounds-at-point ()
  "Return the Han word bounds at point as (BEG . END), or nil."
  (interactive)
  (emt--bounds-at-point-internal 'forward))

(defun emt-bounds-at-point-or-forward ()
  "Return the Han word bounds at point, preferring the word forward."
  (emt-bounds-at-point))

(defun emt-bounds-at-point-or-backward ()
  "Return the Han word bounds at point, preferring the word backward."
  (emt--bounds-at-point-internal 'backward))

;;;###autoload
(defun emt-word-at-point-or-forward ()
  "Return the Han word at point, or the one forward if at a boundary."
  (interactive)
  (emt--word-at-point 'forward))

;;;###autoload
(defun emt-word-at-point-or-backward ()
  "Return the Han word at point, or the one backward if at a boundary."
  (interactive)
  (emt--word-at-point 'backward))

;;;###autoload
(defun emt-download-module (&optional path)
  "Download the pre-built emt dynamic module from GitHub releases.

The module is placed at PATH, defaulting to `emt-lib-path'.
When installing to `emt-lib-path', load the module if none is loaded.
If a module is already loaded, restart Emacs to use the new one.
Supports macOS (aarch64/x86_64), Linux (x86_64), and Windows (x86_64)."
  (interactive)
  (setq path (expand-file-name (or path emt-lib-path)))
  (let ((url (format "https://github.com/LuciusChen/emt/releases/download/%s/%s"
                     emt--module-version (emt--module-asset system-type (emt-get-arch)))))
    (make-directory (file-name-directory path) t)
    (message "Downloading emt module from %s ..." url)
    (emt--install-module-file url path)
    (cond
     ((not (equal path (expand-file-name emt-lib-path)))
      (message "EMT module installed to %s" path))
     (emt--native-version (emt--restart-message emt--module-version))
     (t
      (emt--load-module path)
      (message "EMT module installed and loaded from %s" path)))))

;;;###autoload
(defun emt-forward-word (&optional arg)
  "Move forward by ARG words using EMT's Han boundary rules."
  (interactive "^p")
  (let ((find-word-boundary-function-table (emt--boundary-table)))
    (forward-word (or arg 1))))

;;;###autoload
(defun emt-backward-word (&optional arg)
  "Move backward by ARG words using EMT's Han boundary rules."
  (interactive "^p")
  (emt-forward-word (- (or arg 1))))

;;;###autoload
(defun emt-kill-word (arg)
  "Kill ARG words forward using EMT's Han boundary rules."
  (interactive "p")
  (kill-region (point) (progn (emt-forward-word arg) (point))))

;;;###autoload
(defun emt-backward-kill-word (arg)
  "Kill ARG words backward using EMT's Han boundary rules."
  (interactive "p")
  (emt-kill-word (- arg)))

;;;###autoload
(defun emt-mark-word (&optional arg)
  "Mark ARG words using EMT's Han boundary rules."
  (interactive "p")
  (set-mark (point))
  (emt-forward-word arg))

;;;###autoload
(defun emt-ensure ()
  "Load the dynamic module and check its version.
Interactively, offer to download a missing or outdated module.
During segmentation, warn once on loading an outdated module."
  (interactive)
  (let ((prompt (called-interactively-p 'any)))
    (when (or prompt (not emt--native-version))
      (cond
       ((not (file-exists-p emt-lib-path))
        (if (and prompt (yes-or-no-p "EMT module missing.  Download from GitHub? "))
            (emt-download-module)
          (unless emt--native-version
            (user-error "EMT module not found at %s.  Run M-x emt-ensure" emt-lib-path))))
       (t (emt--check-module-version
           (if emt--native-version
               (emt--probe-module emt-lib-path)
             (emt--load-module emt-lib-path))
           prompt))))))

;;; Minor mode

;;;###autoload
(define-minor-mode emt-mode
  "Buffer-local minor mode for Han word boundaries via jieba-rs."
  :lighter " emt"
  (cond
   ((and emt-mode (not emt--saved-boundaries))
    (let ((table (emt--boundary-table)))
      (setq emt--saved-boundaries
            (list table (local-variable-p 'find-word-boundary-function-table)
                  find-word-boundary-function-table))
      (setq-local find-word-boundary-function-table table)))
   ((and (not emt-mode) emt--saved-boundaries)
    (pcase-let ((`(,table ,local ,original) emt--saved-boundaries))
      (when (eq table find-word-boundary-function-table)
        (if local
            (setq-local find-word-boundary-function-table original)
          (kill-local-variable 'find-word-boundary-function-table))))
    (setq emt--saved-boundaries nil))))

;;;###autoload
(define-globalized-minor-mode global-emt-mode emt-mode
  (lambda ()
    (unless (minibufferp)
      (emt-mode 1))))

(provide 'emt)

;;; emt.el ends here
