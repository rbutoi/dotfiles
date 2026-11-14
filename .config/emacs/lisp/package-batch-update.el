;;; package-batch-update.el --- Upgrade every package from a batch Emacs  -*- lexical-binding: t; -*-

;;; Commentary:

;; Entry point for `.local/bin/emacs_package_update.py', which runs
;;
;;   emacs --batch --init-directory DIR -l package-batch-update.el -f package-batch-update
;;
;; so that upgrades run in their own process and never block the Emacs you
;; are working in.  It is not meant to be required from `init.el'.
;;
;; Why not `M-x package-upgrade-all' in the live Emacs: it is synchronous.
;; It downloads every tarball with `url-retrieve-synchronously' and
;; byte-compiles each package in-process, so Emacs freezes for the whole run,
;; exactly as `elpaca-pull-all' did (the reason this batch setup exists, see
;; the wrapper's docstring).  `package-vc-upgrade' is no better: `vc-pull' is
;; asynchronous, but the unpack and compile after it run in the same process.
;;
;; The real config is loaded first, as a normal startup would: that installs
;; anything declared but missing (use-package's `:ensure') and gives this
;; process the user's `package-archives' and TLS settings, which a host that
;; needs a mirror sets in early-init-work.el.  Loading it headless is close
;; to inert:
;; - `use-package-always-defer' keeps each package's `:config' from running
;;   until the package is loaded, and nothing here loads them.
;; - `after-init-hook' never fires, because init.el is loaded by hand after
;;   startup has finished.
;; The exceptions are `:demand'/`:init' code with process-wide effects, which
;; is guarded with `noninteractive' in the config itself (`server-start',
;; `auto-dark-mode').  A new `:demand t' package that opens a port or takes a
;; socket needs the same guard.
;;
;; On the way out `kill-emacs-hook' is bypassed as a second line of defence:
;; `savehist', `recentf' and `save-place' write their state files from that
;; hook, and this process's copy is stale relative to the live Emacs.
;;
;; package-quickstart: every install and delete rewrites (and byte-compiles)
;; the quickstart file, and an upgrade is one of each, so 30 upgrades would
;; rebuild a 500 KB file 60 times.  The loop runs with `package-quickstart'
;; nil instead, which makes package.el *delete* the file on each change, and
;; the file is rebuilt once at the end.  If this process dies in between,
;; the next start has no quickstart file and activates each package from its
;; own autoloads: slower, but correct.  A stale quickstart file is the one
;; outcome to avoid (it points at deleted version directories).
;;
;; Output goes to stdout as tab-separated records for the wrapper to parse:
;;   updated  <name>  <old>  <new>  <commits, or - for archive packages>
;;   failed   <name>  <error message>
;; Exit status: 0 all packages processed, 1 some failed, 2 timed out.

;;; Code:

(require 'cl-lib)
(require 'package)
(require 'package-vc)

(defvar package-batch-update-timeout (* 30 60)
  "Seconds to wait for VC packages to finish fetching.")

(defun package-batch-update--git (dir &rest args)
  "Run git ARGS in DIR; return trimmed stdout, or nil on failure."
  (when (and dir (file-directory-p dir))
    (with-temp-buffer
      (when (zerop (apply #'call-process "git" nil t nil "-C" dir args))
        (string-trim (buffer-string))))))

(defun package-batch-update--git-running-p ()
  "Non-nil while a subprocess (the `vc-pull' git) is still running.
Only real subprocesses count: url.el keeps the archive downloads' network
connections alive, and waiting for those to close waits forever."
  (cl-some (lambda (p) (and (eq (process-type p) 'real) (process-live-p p)))
           (process-list)))

(defun package-batch-update--exit (code)
  "Exit with CODE without running `kill-emacs-hook'."
  (let ((kill-emacs-hook nil))
    (kill-emacs code)))

(defun package-batch-update--one-line (err)
  "ERR's message on one line, for a tab-separated record."
  (replace-regexp-in-string "[\t\n]+" " " (error-message-string err)))

(defun package-batch-update--version (name)
  "Installed version of package NAME as a string, or nil."
  (when-let* ((desc (cadr (assq name package-alist))))
    (package-version-join (package-desc-version desc))))

(defun package-batch-update--archives ()
  "Upgrade every archive package with a newer version; return failed names."
  (let (failed)
    ;; Private, but it is exactly `package-upgrade-all''s own list: installed,
    ;; not built in, not VC, and a newer version in some archive.
    (dolist (name (package--upgradeable-packages))
      (let ((old (package-batch-update--version name)))
        (condition-case err
            (progn
              (package-upgrade name)
              (princ (format "updated\t%s\t%s\t%s\t-\n" name old
                             (package-batch-update--version name))))
          (error (push name failed)
                 (princ (format "failed\t%s\t%s\n" name
                                (package-batch-update--one-line err)))))))
    failed))

(defun package-batch-update--vc (deadline)
  "Upgrade every VC package, waiting until DEADLINE; return failed names."
  (let (failed)
    (dolist (desc (mapcar #'cadr package-alist))
      (when (package-vc-p desc)
        (let* ((name (package-desc-name desc))
               (dir (package-desc-dir desc))
               (old (package-batch-update--git dir "rev-parse" "HEAD")))
          (condition-case err
              (progn
                (package-vc-upgrade desc)
                ;; `vc-pull' runs git asynchronously and unpacks from
                ;; `vc-post-command-functions' when it exits.
                (while (and (package-batch-update--git-running-p)
                            (< (float-time) deadline))
                  (accept-process-output nil 0.5))
                (when (package-batch-update--git-running-p)
                  (message "package-batch-update: timed out after %ds"
                           package-batch-update-timeout)
                  (package-quickstart-refresh)
                  (package-batch-update--exit 2))
                (let ((new (package-batch-update--git dir "rev-parse" "HEAD")))
                  (when (and old new (not (equal old new)))
                    (princ (format "updated\t%s\t%s\t%s\t%s\n" name
                                   (substring old 0 8) (substring new 0 8)
                                   (or (package-batch-update--git
                                        dir "rev-list" "--count"
                                        (concat old ".." new))
                                       "?"))))))
            (error (push name failed)
                   (princ (format "failed\t%s\t%s\n" name
                                  (package-batch-update--one-line err))))))))
    failed))

(defun package-batch-update ()
  "Upgrade every installed package, report, and exit."
  (let ((deadline (+ (float-time) package-batch-update-timeout)))
    (load (locate-user-emacs-file "early-init.el") nil t)
    ;; A batch Emacs skips startup's activation step.
    (package-initialize)
    (package-refresh-contents)
    (load (locate-user-emacs-file "init.el") nil t)
    (message "package-batch-update: %d packages installed" (length package-alist))
    (let ((failed (let ((package-quickstart nil))
                    (append (package-batch-update--archives)
                            (package-batch-update--vc deadline)))))
      (package-quickstart-refresh)
      (package-batch-update--exit (if failed 1 0)))))

(provide 'package-batch-update)
;;; package-batch-update.el ends here
