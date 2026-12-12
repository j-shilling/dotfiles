;;; init-tree-sitter.el --- Configuration related to tree-sitter  -*- lexical-binding: t; -*-

;; Copyright (C) 2025  Jake Shilling

;; Author: Jake Shilling <shilling.jake@gmail.com>

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;;

;;; Code:

(require 'init-lib (expand-file-name "init-lib.el" user-emacs-directory))

(use-package treesit
  :init
  (defconst init-tree-sitter-grammars-directory
    (init-lib-state-file "tree-sitter")
    "Directory to install tree-sitter grammar files into.")

  (add-to-list 'treesit-extra-load-path
               init-tree-sitter-grammars-directory)

  (defconst init-tree-sitter-grammar-pins
    '((bash "https://github.com/tree-sitter/tree-sitter-bash"
            :pins ((14 . "v0.23.3")
                   (15 . "v0.25.1")))
      (css "https://github.com/tree-sitter/tree-sitter-css"
           :pins ((14 . "v0.23.2")
                  (15 . "v0.25.0")))
      (dockerfile "https://github.com/camdencheek/tree-sitter-dockerfile"
                  :pins ((14 . "v0.2.0")))
      (html "https://github.com/tree-sitter/tree-sitter-html"
            :pins ((14 . "v0.23.2")))
      (javascript "https://github.com/tree-sitter/tree-sitter-javascript"
                  :pins ((14 . "v0.23.1")
                         (15 . "v0.25.0")))
      (json "https://github.com/tree-sitter/tree-sitter-json"
            :pins ((14 . "v0.24.8")))
      (make "https://github.com/tree-sitter-grammars/tree-sitter-make"
            :pins ((14 . "v1.1.1")))
      (markdown "https://github.com/tree-sitter-grammars/tree-sitter-markdown"
                :src "tree-sitter-markdown/src"
                :pins ((14 . "v0.4.1")
                       (15 . "v0.5.4")))
      (markdown-inline "https://github.com/tree-sitter-grammars/tree-sitter-markdown"
                       :src "tree-sitter-markdown-inline/src"
                       :pins ((14 . "v0.4.1")
                              (15 . "v0.5.4")))
      (python "https://github.com/tree-sitter/tree-sitter-python"
              :pins ((14 . "v0.23.6")
                     (15 . "v0.25.0")))
      (ruby "https://github.com/tree-sitter/tree-sitter-ruby"
            :pins ((14 . "v0.23.1")))
      (tsx "https://github.com/tree-sitter/tree-sitter-typescript"
           :src "tsx/src"
           :pins ((14 . "v0.23.2")))
      (typescript "https://github.com/tree-sitter/tree-sitter-typescript"
                  :src "typescript/src"
                  :pins ((14 . "v0.23.2")))
      (yaml "https://github.com/tree-sitter-grammars/tree-sitter-yaml"
            :pins ((14 . "v0.7.2")))
      (hcl "https://github.com/tree-sitter-grammars/tree-sitter-hcl"
           :pins ((14 . "v1.1.0")
                  (15 . "v1.2.0")))
      (embedded-template "https://github.com/tree-sitter/tree-sitter-embedded-template"
                         :pins ((14 . "v0.23.2")
                                (15 . "v0.25.0")))
      (go "https://github.com/tree-sitter/tree-sitter-go"
          :pins ((14 . "v0.23.4")
                 (15 . "v0.25.0")))
      (jsdoc "https://github.com/tree-sitter/tree-sitter-jsdoc"
             :pins ((14 . "v0.23.2")
                    (15 . "v0.25.0")))
      (haskell "https://github.com/tree-sitter/tree-sitter-haskell"
               :pins ((14 . "v0.24.0")
                      (15 . "v0.24.1")))
      (quint "https://github.com/LegacyCodeHQ/tree-sitter-quint"
             :pins ((15 . "v0.34.0")))
      (astro "https://github.com/virchau13/tree-sitter-astro"
             :pins ((14 :commit "213f6e6973d9b456c6e50e86f19f66877e7ef0ee")))
      (rbs "https://github.com/joker1007/tree-sitter-rbs"
           :pins ((14 . "v0.1.1")
                  (15 . "v0.2.3")))
      (mermaid "https://github.com/monaqa/tree-sitter-mermaid"
               :pins ((14 :commit "90ae195b31933ceb9d079abfa8a3ad0a36fee4cc")))
      (toml "https://github.com/tree-sitter-grammars/tree-sitter-toml"
            :pins ((14 . "v0.7.0")))
      (gitcommit "https://github.com/gbprod/tree-sitter-gitcommit"
                 :pins ((14 . "v0.4.0")
                        (15 . "v0.5.0"))))
    "Tree-sitter grammar sources pinned by tree-sitter ABI version.

Each entry is (LANG URL [:src SOURCE-DIR] :pins PINS), where PINS is a
list of (MIN-ABI . REVISION).  REVISION is a tag or branch string, or
\(:commit SHA) for repositories without release tags.  The pin with the
highest MIN-ABI that is not greater than `treesit-library-abi-version'
should be used.")

  (defun init-tree-sitter--source-entry (pin-spec)
    "Return a one-element list holding the source entry for PIN-SPEC.

PIN-SPEC is an element of `init-tree-sitter-grammar-pins'.  The entry has
the form `treesit-language-source-alist' expects, using the pin with the
highest MIN-ABI not greater than `treesit-library-abi-version'.  Return
nil when tree-sitter is unavailable or no pin fits, so results can be
spliced together with `mapcan'."
    (pcase-let* ((`(,lang ,url . ,props) pin-spec)
                 (src (plist-get props :src))
                 (abi (and (fboundp 'treesit-available-p)
                           (treesit-available-p)
                           (treesit-library-abi-version)))
                 (best nil))
      (when abi
        (dolist (pin (plist-get props :pins))
          (when (and (<= (car pin) abi)
                     (or (null best) (> (car pin) (car best))))
            (setq best pin))))
      (when best
        (let* ((rev (cdr best))
               (revision (and (stringp rev) rev))
               (commit (and (consp rev) (plist-get rev :commit)))
               ;; Positional form: (LANG URL REVISION SOURCE-DIR CC C++ COMMIT).
               (entry (reverse (list lang url revision src nil nil commit))))
          (while (null (car entry))
            (setq entry (cdr entry)))
          (list (nreverse entry))))))

  (setq treesit-language-source-alist
        (mapcan #'init-tree-sitter--source-entry
                init-tree-sitter-grammar-pins))

  (defun init-tree-sitter-install-language-grammar (lang)
    "Build and install a tree-sitter language grammar library for `LANG'.

This is a wrapper around `treesit-install-language-grammar' that always
sets `OUT-DIR' to `init-tree-sitter-grammars-directory'."
    (interactive (list (intern
                        (completing-read
                         "Language: "
                         (mapcar #'car treesit-language-source-alist)))))
    (treesit-install-language-grammar lang init-tree-sitter-grammars-directory))

  (defun init-tree-sitter-install-all ()
    (interactive)
    (mapc #'init-tree-sitter-install-language-grammar
          (mapcar #'car treesit-language-source-alist))))

(provide 'init-tree-sitter)
;;; init-tree-sitter.el ends here
