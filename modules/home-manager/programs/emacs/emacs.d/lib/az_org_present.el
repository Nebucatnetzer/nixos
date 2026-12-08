;; -*- lexical-binding: t; -*-
;; https://github.com/takaxp/org-tree-slide
(use-package org-tree-slide
  :bind (:map org-mode-map :package org
              ("C-l C-p" . org-tree-slide-mode))
  :init
  ;; Normal state binds SPC to god-mode, so this overrides it only while presenting.
  (evil-define-minor-mode-key 'normal 'org-tree-slide-mode
    (kbd "SPC") #'org-tree-slide-move-next-tree
    ;; required because S-SPC doesn't work in a terminal
    (kbd "DEL") #'org-tree-slide-move-previous-tree))
