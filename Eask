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
;; package-vc reads cera's requirements from every file it ships, and the
;; integration files name cera itself, which recurses activating it on Emacs
;; 30 and later.  `:ignored-files' keeps that read to cera.el; the files are
;; still installed.
(depends-on "cera" :vc '(cera :url "https://github.com/srnnkls/cera"
                              :ignored-files ("cera-frame.el"
                                              "corfu-cera.el"
                                              "evil-cera.el")))

;; `eask lint package' installs a missing package-lint into eask's global
;; directory, and the package list it then lints against has lost cera.
(development
 (depends-on "corfu")
 (depends-on "evil")
 (depends-on "git-timemachine")
 (depends-on "magit")
 (depends-on "magit-section")
 (depends-on "marginalia")
 (depends-on "org-remark")
 (depends-on "package-lint"))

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

;; Installing cera clones it with git.  Git exports GIT_DIR and
;; GIT_INDEX_FILE to its hooks, which would point that clone at this
;; repository instead.
(setenv "GIT_DIR")
(setenv "GIT_INDEX_FILE")

;; Cloning cera would also record its checkout in the project list, a file
;; outside .eask.
(setq package-vc-register-as-project nil)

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
