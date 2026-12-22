;;; opencode-evil.el --- Evil bindings of opencode modes  -*- lexical-binding: t; -*-

;; Keywords: tools

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Default evil bindings of opencode's major modes, installed when a mode
;; starts if `opencode-evil-integration' is non-nil.
;;
;; To change them, bind keys in the modes' own keymaps as usual:
;;
;;   (evil-define-key 'normal opencode-stats-mode-map "w" #'my-command)
;;
;; `evil-define-key' stores bindings in an auxiliary keymap of the mode's
;; keymap.  The defaults here are only made the parent of that auxiliary
;; keymap, so the user's bindings take precedence whether they were made
;; before or after the defaults were installed.

;;; Code:

(require 'evil)
(require 'opencode-session-control)

;; Commands of modes in files that require this one's dependencies
(declare-function opencode-sidebar-refresh "opencode-sidebar")
(declare-function opencode-sidebar-toggle "opencode-sidebar")
(declare-function opencode-shell-output-refresh "opencode-sidebar")
(declare-function opencode-shell-output-kill "opencode-sidebar")
(declare-function opencode-connect "opencode-servers")
(declare-function opencode-list-connections "opencode-servers")
(declare-function opencode-stats-week "opencode-stats")
(declare-function opencode-stats-month "opencode-stats")
(declare-function opencode-stats-year "opencode-stats")
(declare-function opencode-stats-all "opencode-stats")
(declare-function opencode-stats-days "opencode-stats")
(declare-function opencode-stats-toggle-project "opencode-stats")
(declare-function opencode-stats-cycle-metric "opencode-stats")
(declare-function opencode-stats-back "opencode-stats")

(defvar-keymap opencode-evil--session-insert-map
  :doc "Insert state bindings of `opencode-session-mode'."
  "@" #'opencode-add-mention
  "/" #'opencode-insert-slash-command)

(defvar-keymap opencode-evil--session-normal-map
  :doc "Normal state bindings of `opencode-session-mode'."
  "RET" #'opencode-send-input
  "C-<return>" #'opencode-queue-input)

(defvar-keymap opencode-evil--sidebar-map
  :doc "Normal state bindings of `opencode-sidebar-mode'."
  "g r" #'opencode-sidebar-refresh
  "q" #'opencode-sidebar-toggle)

(defvar-keymap opencode-evil--shell-output-map
  :doc "Normal state bindings of `opencode-shell-output-mode'."
  "g r" #'opencode-shell-output-refresh
  "x" #'opencode-shell-output-kill
  "q" #'quit-window)

(defvar-keymap opencode-evil--connection-list-map
  :doc "Normal state bindings of `opencode-connection-list-mode'."
  "c" #'opencode-connect
  "g r" #'opencode-list-connections)

(defvar-keymap opencode-evil--session-control-map
  :doc "Normal state bindings of `opencode-session-control-mode'.
The mode's own keymap also overrides normal state."
  "g v" #'opencode-session-control-toggle-verbose)

(defvar-keymap opencode-evil--session-control-visual-map
  :doc "Visual state bindings of `opencode-session-control-mode'."
  "x" (opencode--session-control-command #'opencode-kill-session
                                         "Deleted" "Delete")
  "a" (opencode--session-control-command #'opencode-archive-session
                                         "Archived")
  "u" (opencode--session-control-command #'opencode-unarchive-session
                                         "Unarchived"))

(defvar-keymap opencode-evil--stats-map
  :doc "Normal state bindings of `opencode-stats-mode'."
  "w" #'opencode-stats-week
  "m" #'opencode-stats-month
  "y" #'opencode-stats-year
  "a" #'opencode-stats-all
  "D" #'opencode-stats-days
  "p" #'opencode-stats-toggle-project
  "t" #'opencode-stats-cycle-metric
  "l" #'opencode-stats-back
  "g r" #'revert-buffer
  "q" #'quit-window)

(defconst opencode-evil--keymaps
  '((opencode-session-mode
     opencode-session-mode-map
     (insert . opencode-evil--session-insert-map)
     (normal . opencode-evil--session-normal-map))
    (opencode-sidebar-mode
     opencode-sidebar-mode-map
     (normal . opencode-evil--sidebar-map))
    (opencode-shell-output-mode
     opencode-shell-output-mode-map
     (normal . opencode-evil--shell-output-map))
    (opencode-connection-list-mode
     opencode-connection-list-mode-map
     (normal . opencode-evil--connection-list-map))
    (opencode-session-control-mode
     opencode-session-control-mode-map
     (normal . opencode-evil--session-control-map)
     (visual . opencode-evil--session-control-visual-map))
    (opencode-stats-mode
     opencode-stats-mode-map
     (normal . opencode-evil--stats-map)))
  "Default evil keymaps of each mode: (MODE MODE-MAP (STATE . DEFAULTS)...).")

(defun opencode-evil--auxiliary-keymap (map state)
  "Return MAP's own auxiliary keymap for STATE, creating it if needed."
  ;; If MAP's parent has an auxiliary keymap too, like the sidebar's
  ;; `magit-section-mode-map' may, looking it up returns a temporary keymap
  ;; composed of both, so look it up without the parent.
  (let ((parent (keymap-parent map)))
    (unwind-protect
        (progn
          (set-keymap-parent map nil)
          (evil-get-auxiliary-keymap map state t))
      (set-keymap-parent map parent))))

(defun opencode-evil-setup-mode (mode)
  "Install the default evil bindings of MODE, below the user's own.
Does nothing more if they're already installed."
  (pcase-let ((`(,map-symbol . ,states) (alist-get mode opencode-evil--keymaps)))
    (when map-symbol
      (let ((map (symbol-value map-symbol)))
        (pcase-dolist (`(,state . ,defaults) states)
          (set-keymap-parent (opencode-evil--auxiliary-keymap map state)
                             (symbol-value defaults)))
        (when (eq mode 'opencode-session-control-mode)
          (evil-make-overriding-map map 'normal))))))

(provide 'opencode-evil)
;;; opencode-evil.el ends here
