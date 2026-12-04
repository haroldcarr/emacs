;;; hc-flycheck --- Summary -*- lexical-binding: t; -*-

;;; Commentary:

;;;;
;;;; Created       : ...                        by Harold Carr.
;;;; Last Modified : 2026 Dec 04 (Fri) 11:25:22 by Harold Carr.
;;;;

;;; Code:

(eval-when-compile (require 'use-package))

(use-package flycheck
  :ensure nil
  :config (global-flycheck-mode 1))

(provide 'hc-flycheck)

;;; hc-flycheck.el ends here

