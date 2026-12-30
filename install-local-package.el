;;; -*- lexical-binding: t; -*-
(require 'cl-lib)
(require 'subr-x)

(defun install-local-package--archive-type (archive)
  "Identify supported archive type from ARCHIVE filename."
  (let ((name (downcase (file-name-nondirectory archive))))
    (cond
     ((string-match-p "\\.zip\\'" name) 'zip)
     ((string-match-p "\\.\\(?:tar\\.zst\\|tzst\\)\\'" name)
      'tar-zstd)
     ((string-match-p "\\.\\(?:tar\\.xz\\|txz\\)\\'" name)
      'tar-xz)
     ((string-match-p "\\.\\(?:tar\\.bz2\\|tbz2\\)\\'" name)
      'tar-bzip2)
     ((string-match-p "\\.\\(?:tar\\.gz\\|tgz\\)\\'" name)
      'tar-gzip)
     ((string-match-p "\\.tar\\'" name) 'tar))))

(defun install-local-package--extract-archive (archive)
  "Extract supported ARCHIVE into a unique directory under /tmp.
Return the extracted directory."
  (let* ((archive (expand-file-name archive))
         (type (install-local-package--archive-type archive))
         (destination
          (make-temp-file "/tmp/install-local-package-" t))
         (output (generate-new-buffer " *package-extract*"))
         (commands
          (pcase type
            ('zip
             `(("unzip" "-q" "-o" ,archive "-d" ,destination)
               ("bsdtar" "-xf" ,archive "-C" ,destination)
               ("7zz" "x" "-y" ,(concat "-o" destination) ,archive)
               ("7z" "x" "-y" ,(concat "-o" destination) ,archive)
               ("unar" "-f" "-o" ,destination ,archive)))
            ('tar-zstd
             `(("tar" "-xf" ,archive "-C" ,destination)
               ("bsdtar" "-xf" ,archive "-C" ,destination)
               ("7zz" "x" "-y" ,(concat "-o" destination) ,archive)
               ("7z" "x" "-y" ,(concat "-o" destination) ,archive)))
            ((or 'tar 'tar-gzip 'tar-bzip2 'tar-xz)
             `(("tar" "-xf" ,archive "-C" ,destination)
               ("bsdtar" "-xf" ,archive "-C" ,destination)
               ("7zz" "x" "-y" ,(concat "-o" destination) ,archive)
               ("7z" "x" "-y" ,(concat "-o" destination) ,archive)
               ("unar" "-f" "-o" ,destination ,archive)))))
         success)
    (unless (file-regular-p archive)
      (user-error "Archive does not exist: %s" archive))
    (unless type
      (user-error "Unsupported archive format: %s" archive))
    (unwind-protect
        (progn
          (dolist (command commands)
            (unless success
              (when-let ((program (executable-find (car command))))
                ;; Discard partial extraction from previous attempts.
                (when (file-directory-p destination)
                  (delete-directory destination t))
                (make-directory destination t)
                (with-current-buffer output
                  (erase-buffer))

                (let ((status
                       (condition-case err
                           (apply #'call-process
                                  program nil output nil
                                  (cdr command))
                         (error
                          (message "Extraction with %s failed: %s"
                                   program
                                   (error-message-string err))
                          nil))))

                  (when (and (integerp status) (= status 0))
                    (setq success program))))))
          (unless success
            (user-error
             "No available extractor successfully handled %s (type: %s). Tried: %s"
             archive type
             (mapconcat #'car commands ", ")))

          (message "Extracted %s using %s into %s"
                   (file-name-nondirectory archive)
                   success destination)

          destination)
      ;; Keep successful extraction for subsequent lazy library loads.
      (unless success
        (when (file-directory-p destination)
          (delete-directory destination t)))
      (when (buffer-live-p output)
        (kill-buffer output)))))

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

(defcustom install-local-package-autodetect t
  "When nil, always prompt for the package's main library.
When non-nil, detect it automatically and prompt only if detection
fails or is ambiguous."
  :type 'boolean
  :group 'convenience)

(defun install-local-package--provided-features (file)
  "Return statically detectable features provided by FILE.
Read Lisp forms without evaluating them."
  (with-temp-buffer
    (insert-file-contents file)
    (let (features)
      (cl-labels
          ((scan (form)
             (cond
              ((and (consp form)
                    (eq (car form) 'provide)
                    (consp (cadr form))
                    (eq (caadr form) 'quote)
                    (symbolp (cadadr form)))
               (list (cadadr form)))
              ((consp form)
               (append (scan (car form))
                       (scan (cdr form)))))))
        (condition-case nil
            (while t
              (setq features
                    (append features
                            (scan (read (current-buffer))))))
          (end-of-file nil)
          (error nil)))
      (delete-dups features))))

(defun install-local-package--main-file (root files)
  "Automatically identify the main library in ROOT from FILES.

Detection priority:
1. A file providing a feature matching the directory name.
2. A file whose basename matches the directory name.
3. The only file providing any feature.
4. The only Lisp file directly in the package root.
5. The only candidate Lisp file.

Prompt for manual selection if detection fails, is ambiguous,
or `install-local-package-autodetect' is nil."
  (unless files
    (user-error "No Emacs Lisp package files found in %s" root))
  (let* ((directory-name
          (file-name-nondirectory
           (directory-file-name root)))
         ;; Collect all statically detectable provided features.
         (file-features
          (mapcar
           (lambda (file)
             (cons file
                   (install-local-package--provided-features file)))
           files))
         ;; Files providing a feature matching the directory name.
         (feature-matches
          (mapcar #'car
                  (cl-remove-if-not
                   (lambda (entry)
                     (member directory-name
                             (mapcar #'symbol-name (cdr entry))))
                   file-features)))
         ;; Files whose basename matches the directory name.
         (basename-matches
          (cl-remove-if-not
           (lambda (file)
             (equal (file-name-base file) directory-name))
           files))
         ;; Files providing at least one feature.
         (provider-files
          (mapcar #'car
                  (cl-remove-if-not
                   (lambda (entry)
                     (cdr entry))
                   file-features)))
         ;; Files directly inside the package root.
         (root-files
          (cl-remove-if-not
           (lambda (file)
             (equal (file-name-directory file) root))
           files))
         ;; Determine the most likely main library.
         (detected
          (cond
           ;; Explicitly provides the package's expected feature.
           ((= (length feature-matches) 1)
            (car feature-matches))
           ;; Conventional package-name.el filename.
           ((= (length basename-matches) 1)
            (car basename-matches))
           ;; Only one candidate provides a feature.
           ((= (length provider-files) 1)
            (car provider-files))
           ;; Only one library in the package root.
           ((= (length root-files) 1)
            (car root-files))
           ;; Only one candidate anywhere.
           ((= (length files) 1)
            (car files))))
         ;; Select automatically or ask the user.
         (selected
          (if (and detected install-local-package-autodetect)
              detected
            (completing-read
             (if detected
                 (format "Main library (detected %s): "
                         (file-name-nondirectory detected))
               "Could not identify main library; select manually: ")
             files
             nil
             t
             nil
             nil
             detected))))

    (unless (and selected (file-readable-p selected))
      (user-error "Invalid package entry library: %s" selected))
    (message "Detected package entry library: %s" selected)
    selected))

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
    (read-file-name
     "Local package directory or archive: "
     default-directory nil t)))
  (let ((expanded (expand-file-name directory)))
    (unless (or (file-directory-p expanded)
		(file-regular-p expanded))
      (user-error "Not a directory or archive: %s" expanded))
    (let* ((root
            (file-name-as-directory
	     (file-truename
	      (if (file-directory-p expanded) expanded
		(install-local-package--extract-archive expanded)))))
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
