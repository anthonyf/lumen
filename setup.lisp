;;;; Load this to be able to load any of the project's systems. Libraries come
;;;; from ocicl, at the versions pinned in ocicl.csv.
(require :asdf)
(let ((here (uiop:pathname-directory-pathname *load-truename*)))
  ;; ocicl looks for ocicl.csv from the current directory upward, once.
  (uiop:chdir here)
  (setf *default-pathname-defaults* here)
  (unless (member :ocicl *features*)
    (let ((runtime (uiop:xdg-data-home "ocicl/" "ocicl-runtime.lisp")))
      (unless (probe-file runtime)
        (format *error-output*
                "~&Can't find ocicl. Install it (https://github.com/ocicl/ocicl),~@
                 then run \"ocicl setup\" once.~%")
        (uiop:quit 1))
      (load runtime)))
  ;; ASDF looks here before it asks ocicl. Without this, ocicl would look for
  ;; a published system called "lumen".
  (asdf:initialize-source-registry
   `(:source-registry (:directory ,here)
                      (:directory ,(merge-pathnames "chip8/" here))
                      :inherit-configuration)))
