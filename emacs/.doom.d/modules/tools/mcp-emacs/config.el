;;; tools/mcp-emacs/config.el -*- lexical-binding: t; -*-

;; MCP server that runs inside this Emacs session and speaks the Model
;; Context Protocol over HTTP, so AI agents reach the live buffers,
;; windows, and Org state directly (no emacsclient round-trip per call).
;; Point an MCP client at http://localhost:8765/mcp.

(use-package! mcp-emacs-server
  :defer t
  :init
  (add-hook 'emacs-startup-hook #'mcp-emacs-server-ensure))

;; Native opencode HTTP/SSE client.
;; The server runs as an on-demand launchd agent (see the opencode home-manager module)
;; so its sessions survive Emacs restarts; `opencode-client-serve' kickstarts that agent.
;; The basic-auth password is read from pass, matching how the launchd agent gets it.
(use-package! opencode-client
  :defer t
  :commands (opencode-client-connect
             opencode-client-serve
             opencode-client-create-session
             opencode-client-switch-session
             opencode-client-list-sessions
             opencode-client-delete-session
             opencode-client-send-prompt
             opencode-client-interrupt)
  :init
  (setq opencode-client-launchd-label "org.nix-community.home.opencode-serve"
        opencode-client-password-command "pass show private/opencode/server-password"))

;; Agent conversation commands backed by OpenCode.
(use-package! agent-backend
  :defer t
  :commands (agent-backend-start
             agent-backend-send-command
             agent-backend-add-note-command
             agent-backend-interrupt-command
             agent-backend-quit-command
             agent-backend-resume-command
             agent-backend-explain-selection
             agent-backend-ask-about-selection)
  :init
  (setq agent-backend-preference 'opencode)
  (map! :leader
        (:prefix ("A" . "AI agent")
         :desc "Start agent"         "a" #'agent-backend-start
         :desc "Session overview"    "o" #'agent-session-overview
         :desc "Send prompt"         "s" #'opencode-client-send-prompt
         :desc "List conversations" "l" #'opencode-client-list-sessions
         :desc "Switch conversation" "S" #'opencode-client-switch-session
         :desc "Add note"            "n" #'agent-backend-add-note-command
         :desc "Explain selection"   "x" #'agent-backend-explain-selection
         :desc "Ask about selection" "?" #'agent-backend-ask-about-selection
         :desc "Interrupt turn"      "i" #'agent-backend-interrupt-command
         :desc "Resume conversation" "r" #'agent-backend-resume-command
         :desc "Quit conversation"   "q" #'agent-backend-quit-command))
  :config
  ;; Let conversation and prompt buffers choose their own splits.
  (when (fboundp 'set-popup-rule!)
    (set-popup-rule! "^\\*opencode" :ignore t)
    (set-popup-rule! "^\\*agent-prompt" :ignore t)))

;; Desktop notification and herdr's sounds when a conversation replies or
;; needs input.  Soft-required until a release containing it is installed.
(after! agent-backend
  (when (require 'agent-notify nil t)
    (setq agent-notify-done-sound    "~/.config/herdr/sounds/done.mp3"
          agent-notify-request-sound "~/.config/herdr/sounds/request.mp3")
    (agent-notify-mode 1)))

;; Filing issues about mcp-emacs itself, without an assistant in the loop.
;; The `report_tooling_issue' MCP tool covers the assistant-driven path; these
;; two are for the idea that arrives mid-task, where opening a conversation to
;; dictate a bug report is more interruption than the report is worth.
(use-package! mcp-emacs-report
  :defer t
  :commands (mcp-emacs-report-bug
             mcp-emacs-report-feature)
  :init
  (map! :leader
        (:prefix "A"
         (:prefix ("g" . "github")
          :desc "File a bug report"     "b" #'mcp-emacs-report-bug
          :desc "File a feature request" "f" #'mcp-emacs-report-feature)))
  :config
  ;; The composition buffer is an `*agent-prompt: ...*' buffer, already exempt
  ;; from Doom's +popup catch-all by the agent-backend block above.  The
  ;; recovery buffer shown when filing fails is not, and it wants to be read.
  (when (fboundp 'set-popup-rule!)
    (set-popup-rule! "^\\*mcp-emacs-report\\*" :size 0.4 :select t :quit t)))
