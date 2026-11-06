;;; my-gh.el --- Cusotm github utilities -*- lexical-binding: t -*-

;; Copyright (C) 2010-2025 Vitor Quintanilha Barbosa

;; Author: Vitor <vitorqb@gmail.com>
;; Version: 0.0.1
;; Maintainer: Vitor <vitorqb@gmail.com>
;; Created: 2025-03-18
;; Keywords: elisp
;; Homepage: https://github.com/vitorqb/my-emacs-init

;; This file is not part of GNU Emacs.

;;; code
(require 'my-term)
(require 'magit)
(require 'dash)
(require 's)
(require 'my-gh-core)
(require 'my-gh-edit-pr-body)
(require 'my-gh-commit-msg)
(require 'ansi-color)

(defvar my/gh/on-browser-open-request
  (lambda ()
    (interactive)
    (shell-command "i3-msg [urgent=latest] focus"))
  "Callback to be run when we send something to the browser")

(defvar my/gh/copy-to-clipboard
  (lambda (x) (kill-new x)))

(defun my/gh/open-repo-on-browser ()
  (interactive)
  (shell-command "gh repo view --web")
  (funcall my/gh/on-browser-open-request))

(defun my/gh/view-pr ()
  (interactive)
  (-> (my/gh//current-pr-number)
      (my/gh//start-pr-view-process)
      (process-buffer)
      (display-buffer)))

(defun my/gh//start-pr-view-process (pr-number)
  (message "Fetching %s..." pr-number)
  (let ((process-environment (copy-sequence process-environment))
        (buff (format "*pr-%s*" pr-number)))
    (when (get-buffer buff)
      (kill-buffer buff))
    (setenv "GH_PROMPT_DISABLE" "1")
    (setenv "GH_SPINNER_DISABLED" "yes")
    (make-process :name "*fetch-pr*"
                  :buffer buff
                  :filter #'my/gh//ansi-color-process-filter
                  :command (list "gh" "pr" "view" "--comments" pr-number))))

(defun my/gh/open-pr-on-browser ()
  (interactive)
  (shell-command (format "gh pr view %s --web" (my/gh//current-pr-number)))
  (funcall my/gh/on-browser-open-request))

(defun my/gh/new-pr ()
  "Opens tmxu with prompts for a new PR"
  (interactive)
  (my/term/run "gh pr create"))

(defun my/gh//get-pr-list ()
  "Returns a list of objects representing PRs"
  (message "Querying for list of PRs...")
  (-> (shell-command-to-string "gh pr list --json='author,id,title,url,state,createdAt,isDraft,number,headRefName'")
      (json-parse-string)))

(defun my/gh//prompt-user-to-select-pr (prlist)
  "Asks the user to select a PR from a list using `completing-read`"
  (let* ((candidates (-map (lambda (pr) (format "%s | %s | %s | %s"
                                                (gethash "number" pr)
                                                (gethash "state" pr)
                                                (->> pr
                                                     (gethash "author")
                                                     (gethash "login"))
                                                (gethash "title" pr)))
                           prlist))
         (selected-str (completing-read "Select a PR: " candidates nil 't))
         (selected-number (->> selected-str (s-split "|") seq-first s-trim string-to-number)))
    (message "Selected PR %s" selected-number)
    (-first (lambda (x) (= selected-number (gethash "number" x))) (append prlist nil))))

(defun my/gh//checkout-pr-by-number (number)
  (let ((branchname (format "pr-%s-merge" number))
        (refname (format "pull/%s/merge" number)))

    (when (s-equals? (my/gh//current-branch) branchname)
      (message "Checking out default branch...")
      (magit-run-git "checkout" (my/gh/default-branch)))

    (when (my/gh//branch-exists? branchname)
      (message "Deleting existing branch %s" branchname)
      (magit-run-git "branch" "-D" branchname))

    (message "Fetching origin")
    (magit-run-git "fetch" "origin" (format "%s:%s" refname branchname))

    (message "Checkout")
    (magit-run-git "checkout" branchname)))

(defun my/gh/checkout-pr ()
  (interactive)
  (->> (my/gh//get-pr-list)
       (my/gh//prompt-user-to-select-pr)
       (gethash "number")
       (my/gh//checkout-pr-by-number)))

(defun my/gh//browse-file-url (file-path &optional line-number)
  "Returns the url to browse a file"
  (let* ((default-directory (or (file-name-directory file-path) default-directory))
         (file-name (file-name-nondirectory file-path))
         (file-ref (if line-number (format "%s:%s" file-name line-number) file-name))
         ;; commit=last gives us a "permalink" to the last commit, rhather than the branch which may change
         (gh-cmd (format "gh browse --commit=last --no-browser %s" file-ref)))
    (shell-command-to-string gh-cmd)))

(defun my/gh/browse (file-path &optional line-number)
  "Browses to the current file/line."
  (interactive (list buffer-file-name (line-number-at-pos)))
  (let ((url (my/gh//browse-file-url file-path line-number)))
    (browse-url url)
    (funcall my/gh/on-browser-open-request)))

(defun my/gh/browse-url-to-clipboard (file-path &optional line-number)
  "Copies the browse URL to clipboard"
  (interactive (list buffer-file-name (line-number-at-pos)))
  (->> (my/gh//browse-file-url file-path line-number)
       (s-trim)
       (funcall my/gh/copy-to-clipboard)))

(defun my/gh/atlantis-plan ()
  (interactive)
  (let ((cmd-out (shell-command-to-string "gh pr comment --body='atlantis plan'")))
    (browse-url (string-trim cmd-out))))

(defun my/gh//browse-commit-cmd (commit-hash &optional no-browser)
  "Returns the `gh` command to be used for browsing to a commit"
  (if no-browser
      (format "gh browse --no-browser %s" commit-hash)
    (format "gh browse %s" commit-hash)))

(defun my/gh/browse-commit (commit)
  (interactive (list (thing-at-point 'symbol)))
  (->> commit (format "%s") my/gh//browse-commit-cmd shell-command)
  (funcall my/gh/on-browser-open-request))

(defun my/gh/fetch-and-goto (ref)
  (magit-run-git (list "fetch" "--all" "--prune"))
  (magit-run-git (list "checkout" ref))
  (magit-run-git "pull"))

(defun my/gh/fetch-and-goto-async (ref)
  (cl-labels ((on-success (next)
                (lambda (p _)
                  (pcase `(,(process-status p) ,(process-exit-status p))
                    ('(exit 0) (funcall next))
                    (`(,a ,b) (message "Unexpected process status (code %s): %s" b a)))))
              (done ()
                (magit-refresh-all)
                (message "Done!"))
              (pull-run ()
                (set-process-sentinel (magit-run-git-async "pull") (on-success #'done)))
              (checkout-run ()
                (set-process-sentinel (magit-run-git-async (list "checkout" ref)) (on-success #'pull-run)))
              (fetch-run ()
                (set-process-sentinel (magit-run-git-async (list "fetch" "--all" "--prune")) (on-success #'checkout-run))))
    (fetch-run)))

(defun my/gh/fetch-and-goto-default ()
  (interactive)
  (-> (my/gh/default-branch) (my/gh/fetch-and-goto)))

(defun my/gh/fetch-and-goto-default-async ()
  (interactive)
  (-> (my/gh/default-branch) (my/gh/fetch-and-goto-async)))

(defun my/gh/fetch-and-goto-main ()
  (interactive)
  (my/gh/fetch-and-goto "main"))

(defun my/gh/fetch-and-goto-master ()
  (interactive)
  (my/gh/fetch-and-goto "master"))

(when (require 'hydra nil 'noerror)
  (defun my/setup-hydra/gh-pr-hydra ()
    (defhydra my/gh-pr-hydra (:color blue)
      ("v" #'my/gh/view-pr "View PR in emacs" :column "PR Actions")
      ("o" #'my/gh/open-pr-on-browser "Open PR on browser")
      ("n" #'my/gh/new-pr "Creates a new PR")
      ("c" #'my/gh/checkout-pr "Checkout PR")
      ("e" #'my/gh/edit-pr-body "Edit PR Body")))

  (defun my/setup-hydra/gh-hydra ()
    (declare-function my/setup-hydra/gh-pr-hydra "my-gh")
    (declare-function my/gh-pr-hydra/body "my-gh")
    (my/setup-hydra/gh-pr-hydra)
    (defhydra my/gh-hydra (:color blue)
      ("b" #'my/gh/browse "Browses to file in github" :column "Github CLI!")
      ("B" #'my/gh/browse-url-to-clipboard "Copies github browse URL to clipboard")
      ("d" #'my/gh/fetch-and-goto-default-async "Fetch and go to default branch")
      ("p" #'my/gh-pr-hydra/body "PR Actions (hydra)")
      ("r" #'my/gh/open-repo-on-browser "Open repo on browser")
      ("c" #'my/gh/browse-commit "See the commit on github web")
      ("l" #'magit-reflog-head "Reflog HEAD")
      ("m" #'my/gh/insert-or-update-commit-msg "Inserts or updates the commit msg"))))

(defun my/gh/default-branch ()
  (-> (shell-command-to-string "gh repo view --json 'defaultBranchRef' --jq '.defaultBranchRef.name'")
      (string-trim)))

(defun my/gh//ansi-color-process-filter (process output)
  (let ((buffer (process-buffer process)))
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        (let ((inhibit-read-only t)
              (start (point-max)))
          (goto-char (point-max))
          (insert output)
          (ansi-color-apply-on-region start (point))
          (ansi-osc-apply-on-region start (point)))))))

(provide 'my-gh)
;;; my-gh.el ends here
