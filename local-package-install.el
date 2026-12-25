;;; -*- lexical-binding: t; -*-
(require 'cl-lib)
(require 'subr-x)

(defun install-local-package--files (root)
  "Find Emacs Lisp files recursively under ROOT."
  (let ((seen (make-hash-table :test #'equal))
        files)
    (cl-labels
        ((walk (dir)
           (let ((true-dir (file-truename dir)))
             (unless (gethash true-dir seen)
               (puthash true-dir t seen)
               (dolist (name (directory-files dir nil "^[^.]" t))
                 (let ((path (expand-file-name name dir)))
                   (cond
                    ((and (file-directory-p path)
                          (not (member name
                                       '(".git" ".hg" ".svn"
                                         "node_modules"
                                         "test" "tests" "spec"))))
                     (walk path))
                    ((and (file-regular-p path)
                          (string-suffix-p ".el" name))
                     (push path files)))))))))
      (walk root))
    (nreverse files)))

(defun install-local-package--candidate-p (file)
  "Exclude package metadata, autoloads and test files."
  (not
   (string-match-p
    "\\(?:-pkg\\|-autoloads\\|-tests?\\|-ert-tests\\)\\.el\\'"
    (file-name-nondirectory file))))

(defun install-local-package--main-file (root files)
  "Find or interactively select the main library."
  (let* ((dirname
          (file-name-nondirectory (directory-file-name root)))
         (matching
          (cl-remove-if-not
           (lambda (file)
             (equal (file-name-base file) dirname))
           files))
         (root-match
          (cl-find-if
           (lambda (file)
             (equal (file-name-directory file) root))
           matching)))
    (cond
     (root-match root-match)
     ((= (length matching) 1) (car matching))
     ((= (length files) 1) (car files))
     (t
      (unless files
        (user-error "No Emacs Lisp package files found"))
      (completing-read "Select main library: " files nil t)))))

(defun install-local-package--base (file)
  "Extract library basename from FILE."
  (replace-regexp-in-string
   "\\(?:\\.elc?\\|\\.elc?\\.gz\\)\\'"
   ""
   (file-name-nondirectory file)))

(defun install-local-package--matches-p (name bases stems)
  "Test whether NAME looks like a library belonging to the package."
  (or
   (member name bases)
   (cl-some
    (lambda (stem)
      (or (equal name stem)
          (string-prefix-p (concat stem "-") name)))
    stems)))

(defun install-local-package--old-features (files stems)
  "Find previously loaded features belonging to the package."
  (let ((bases (mapcar #'install-local-package--base files))
        result)

    ;; Find features associated with previously loaded library files.
    (dolist (entry load-history)
      (let ((file (car entry)))
        (when
            (and (stringp file)
                 (install-local-package--matches-p
                  (install-local-package--base file) bases stems))
          (dolist (record (cdr entry))
            (when
                (and (consp record)
                     (eq (car record) 'provide)
                     (symbolp (cdr record)))
              (cl-pushnew (cdr record) result))))))

    ;; Also find matching features without a useful file association.
    (dolist (feature features)
      (when
          (install-local-package--matches-p
           (symbol-name feature) bases stems)
        (cl-pushnew feature result)))

    (nreverse result)))

(defun install-local-package--true-file (file)
  "Return canonical FILE if it exists."
  (when (and (stringp file) (file-exists-p file))
    (file-truename file)))

(defun install-local-package--inside-p (file root)
  "Check whether FILE belongs to ROOT."
  (let ((true (install-local-package--true-file file)))
    (and true (string-prefix-p root true))))

(defun install-local-package--history-entry (file)
  "Find FILE in `load-history'."
  (let ((wanted (file-truename file)))
    (cl-find-if
     (lambda (entry)
       (let ((loaded (car entry)))
         (and (stringp loaded)
              (equal
               wanted
               (install-local-package--true-file loaded)))))
     load-history)))

(defun install-local-package--active-definitions (root)
  "Find currently active definitions originating inside ROOT."
  (let (functions provided variables)
    (dolist (entry load-history)
      (let ((file (car entry)))
        (when
            (and (stringp file)
                 (install-local-package--inside-p file root))
          (dolist (item (cdr entry))
            (cond
             ;; Currently active functions and macros.
             ((and (consp item)
                   (eq (car item) 'defun)
                   (symbolp (cdr item)))
              (when
                  (install-local-package--inside-p
                   (symbol-file (cdr item) 'defun) root)
                (cl-pushnew (cdr item) functions)))

             ;; Currently provided features.
             ((and (consp item)
                   (eq (car item) 'provide)
                   (symbolp (cdr item)))
              (when
                  (and (featurep (cdr item))
                       (install-local-package--inside-p
                        (symbol-file (cdr item) 'provide) root))
                (cl-pushnew (cdr item) provided)))

             ;; Variables.
             ((and (symbolp item) (boundp item))
              (when
                  (install-local-package--inside-p
                   (symbol-file item 'defvar) root)
                (cl-pushnew item variables))))))))
    (list functions provided variables)))

(defun install-local-package (directory)
  "Load and override a package from DIRECTORY in the current session.

Works with packages previously loaded by straight.el, package.el,
or manually. Does not modify package-manager recipes or files."
  (interactive
   (list
    (read-directory-name
     "Local package directory: "
     default-directory nil t)))

  (let ((expanded (expand-file-name directory)))
    (unless (file-directory-p expanded)
      (user-error "Not a directory: %s" expanded))

    (let* ((root
            (file-name-as-directory (file-truename expanded)))
           (all-files
            (install-local-package--files root))
           (source-files
            (cl-remove-if-not
             #'install-local-package--candidate-p all-files))
           (main
            (install-local-package--main-file root source-files))
           (main-real (file-truename main))
           (main-base (file-name-base main))
           (directory-base
            (file-name-nondirectory (directory-file-name root)))
           (stems (delete-dups (list main-base directory-base)))
           (old-features
            (install-local-package--old-features all-files stems))
           (source-dirs
            (delete-dups
             (cons
              (file-name-directory main)
              (cons root
                    (mapcar #'file-name-directory all-files))))))

      ;; Canonicalize local source directories.
      (setq source-dirs
            (delete-dups
             (mapcar
              (lambda (dir)
                (file-name-as-directory (file-truename dir)))
              source-dirs)))

      ;; Confirm which old features will be unloaded.
      (when old-features
        (unless
            (yes-or-no-p
             (format "Unload previous package features: %s? "
                     (mapconcat #'symbol-name old-features ", ")))
          (user-error "Cancelled")))

      ;; Unload previous package features.
      (dolist (feature old-features)
        (when (featurep feature)
          (condition-case err
              (unload-feature feature t)
            (error
             (display-warning
              'install-local-package
              (format "Unloading %S: %s"
                      feature (error-message-string err)))))

          ;; Handle custom unloaders that leave the feature provided.
          (when (featurep feature)
            (setq features (delq feature features))
            (display-warning
             'install-local-package
             (format
              "Stale feature marker removed for %S; some old definitions may remain"
              feature)))))

      ;; Put local source directories before package-manager directories.
      (setq load-path
            (append source-dirs load-path))

      ;; Prefer source over stale compiled files.
      (setq load-prefer-newer t)

      ;; Verify that the local entry library wins library lookup.
      (let ((resolved
             (locate-file main-base load-path '(".el"))))
        (unless
            (and resolved
                 (equal (file-truename resolved) main-real))
          (error
           "Library lookup failed. Expected %s, got %s"
           main-real resolved)))

      ;; Load the exact local source file.
      (load-file main-real)

      ;; Verify that the actual local file was evaluated.
      (unless (install-local-package--history-entry main-real)
        (error "Local entry file not recorded in load-history: %s"
               main-real))

      ;; Verify the locations of currently active definitions.
      (let* ((active
              (install-local-package--active-definitions root))
             (functions (nth 0 active))
             (provided (nth 1 active))
             (variables (nth 2 active)))

        (message
         (concat
          "LOCAL PACKAGE INSTALLED\n"
          "Entry: %s\n"
          "Current definitions attributed to local source: "
          "%d functions, %d features, %d variables\n"
          "Features: %s")
         main-real
         (length functions)
         (length provided)
         (length variables)
         (mapconcat #'symbol-name provided ", "))

        ;; Return a machine-readable verification result.
        (list
         :directory root
         :entry-file main-real
         :functions functions
         :features provided
         :variables variables)))))
