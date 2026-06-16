;;; bloop-test.el --- Interface to Bloop CLI  -*- lexical-binding: t; -*-

;; Author: Aki Suzuki <suzuki11109@gmail.com>
;; Version: 0.1.0
;; Package-Requires: ((emacs "30.1"))
;; URL: https://github.com/suzuki11109/bloop
;; Keywords: tools, scala, bloop

;;; Commentary:

;; Minimal commands to run Scala tests, compile via the Bloop CLI.

;;; Code:

;; TODO:
;; - run previous test
;; - select and remember project
;; - test with other project structures
;; - customize bloop cli path
;; - support other commands https://scalacenter.github.io/bloop/docs/cli/tutorial

(require 'compile)

(defgroup bloop nil
  "Interface to Bloop CLI."
  :group 'compilation
  :prefix "bloop-")

(defun bloop--detect-root ()
  "Find the project root directory containing `.bloop/'."
  (unless buffer-file-name
    (error "Buffer is not visiting a file"))
  (or (locate-dominating-file buffer-file-name ".bloop")
      (error "No `.bloop/' directory found")))

(defun bloop--auto-project (root projects)
  "Pick a project from PROJECTS based on the current file's path under ROOT.
If the file is under a `test/' directory, prefer the `-test' suffixed project.
Otherwise prefer a non-`-test' project.  Returns nil if ambiguous."
  (when buffer-file-name
    (let ((rel (file-relative-name buffer-file-name root))
          (test-p (seq-find (lambda (p) (string-suffix-p "-test" p)) projects))
          (main-p (seq-find (lambda (p) (not (string-suffix-p "-test" p))) projects)))
      (cond
       ((and test-p main-p)
        (if (string-match-p "/test/" rel) test-p main-p))
       ((= 1 (length projects)) (car projects))))))

(defun bloop--detect-project ()
  "Find the Bloop project name from the current buffer's file path.
Auto-detects by path; prompts only when ambiguous."
  (let* ((root (bloop--detect-root))
         (bloop-dir (expand-file-name ".bloop" root))
         (projects (mapcar #'file-name-sans-extension
                           (directory-files bloop-dir nil "\\.json\\'"))))
    (or (bloop--auto-project root projects)
        (completing-read "Choose project: " projects nil t))))

(defconst bloop--test-class-regexp
  (rx bol (* space) (or "class" "object") (+ space) (group (+ (or alnum ?_))))
  "Regexp to find a Scala class or object name.")

(defconst bloop--test-method-regexp
  (rx (or "test" "it" "property") "(" (or "'" "\"") (group (+ (not (any "'" "\"")))) (or "'" "\""))
  "Regexp to find a ScalaTest method name.")

(defun bloop--test-class-at-point ()
  "Return the name of the enclosing class or object at point."
  (save-excursion
    (end-of-line)
    (unless (re-search-backward bloop--test-class-regexp nil t)
      (error "No class or object found"))
    (match-string 1)))

(defun bloop--test-method-at-point ()
  "Return the name of the test method at point."
  (save-excursion
    (end-of-line)
    (unless (re-search-backward bloop--test-method-regexp nil t)
      (error "No test method found"))
    (match-string 1)))

(defun bloop--run-test (command)
  "Run COMMAND in a Bloop Test compilation buffer."
  (let ((compilation-buffer-name-function (lambda (_) "*Bloop Test*"))
        (default-directory (bloop--detect-root)))
    (compilation-start command)))

;;;###autoload
(defun bloop-test-project ()
  "Run all tests in the detected Bloop project."
  (interactive)
  (let ((project (bloop--detect-project)))
    (bloop--run-test (format "bloop test %s"
                             (shell-quote-argument project)))))

;;;###autoload
(defun bloop-test-class ()
  "Run the test suite class at point."
  (interactive)
  (let* ((project (bloop--detect-project))
         (class (bloop--test-class-at-point)))
    (bloop--run-test (format "bloop test %s -o %s"
                             (shell-quote-argument project)
                             (shell-quote-argument class)))))

;;;###autoload
(defun bloop-test-method ()
  "Run the test method at point."
  (interactive)
  (let* ((project (bloop--detect-project))
         (class (bloop--test-class-at-point))
         (method (bloop--test-method-at-point)))
    (bloop--run-test (format "bloop test %s -o %s -- --tests=\"%s\""
                             (shell-quote-argument project)
                             (shell-quote-argument class)
                             (shell-quote-argument method)))))

(provide 'bloop)
;;; bloop.el ends here
