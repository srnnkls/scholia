;; -*- mode: eask; lexical-binding: t -*-

(package "scholia"
         "0.1.0"
         "Annotations as work items")

(website-url "https://github.com/srnnkls/scholia")

(keywords "convenience" "tools")

(package-file "scholia.el")

(source 'gnu)
(source 'melpa)

(depends-on "emacs" "29.1")
(depends-on "cera" :repo "srnnkls/cera" :fetcher 'github)

(development
 (depends-on "corfu")
 (depends-on "evil")
 (depends-on "git-timemachine")
 (depends-on "magit")
 (depends-on "magit-section")
 (depends-on "marginalia")
 (depends-on "org-remark"))

(load-paths "./test")

;; herdr.el is unpublished: no git remote, no Eask, no recipe, so CI cannot
;; obtain it and `scholia-herdr.el' fails at its `require' before a test stub
;; can load.  Its gate therefore runs locally only.  Publishing herdr.el
;; reverses this: add a `depends-on' for it and drop the exclusion.
(defconst scholia-source-file-spec
  '("scholia*.el" (:exclude "scholia-herdr.el"))
  "File spec for the shipped package sources.")

(apply #'files scholia-source-file-spec)

(defconst scholia-test-file-spec
  '("test/scholia*.el" (:exclude "test/scholia-herdr-test.el"))
  "File spec for the ERT suites, which `files' deliberately does not ship.")

;; Git exports GIT_DIR and GIT_INDEX_FILE to its hooks, so package-build's
;; git calls for the cera recipe would act on this repository, not the clone.
(setenv "GIT_DIR")
(setenv "GIT_INDEX_FILE")

(load (expand-file-name ".loqui/elisp/strict.el"
                        (file-name-directory load-file-name))
      nil t)

(script "test" (loqui-eask-command "eask test ert" scholia-test-file-spec))

(script "compile-tests"
        (loqui-eask-command "eask compile --strict" scholia-test-file-spec))

(script "indent"
        (loqui-eask-command "eask lint indent --strict"
                            (append scholia-source-file-spec
                                    scholia-test-file-spec)))

(script "clean-generated"
        (concat
         "eask clean all && emacs -Q --batch --eval "
         (shell-quote-argument
          (prin1-to-string
           '(dolist (directory (list default-directory "test"))
              (dolist (file (directory-files directory t "\\.elc\\'"))
                (delete-file file)))))))

(add-hook 'eask-before-lint/indent-hook
          (lambda ()
            (mapc #'load (eask-expand-file-specs scholia-test-file-spec))))
