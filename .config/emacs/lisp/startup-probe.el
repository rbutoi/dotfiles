;;; startup-probe.el --- Timing probe for .local/bin/emacs_bench.py  -*- lexical-binding: t; -*-

;;; Commentary:

;; Loaded from the top of early-init.el, and only when EMACS_STARTUP_PROBE
;; points at it; an ordinary start pays one `getenv'.  It never runs in a normal
;; session, only in the throwaway instances emacs_bench.py spawns.  The driver
;; byte-compiles it first, so the timing advice below is not interpreted code
;; (which would inflate exactly the calls being measured).
;;
;; The driver talks to it through the environment:
;;
;;   EMACS_BENCH_OUT        path prefix; results go to <prefix>.a.json (and
;;                          .b.json after a restart), the pid to <prefix>.pid
;;   EMACS_BENCH_PROFILE    "1": also record per-file load times, the time of
;;                          each function on the startup hooks, use-package statistics and
;;                          subprocesses (slower, so profile runs are for finding
;;                          things, not for timing them)
;;   EMACS_BENCH_FUNCTIONS  comma-separated function-name prefixes (say
;;                          "elpaca"): time every loaded function with one,
;;                          inclusive and self.  (The sampling profiler is no use
;;                          here: its SIGPROF timer yields one sample in this macOS
;;                          GUI build, and `elp' only has inclusive times.)
;;   EMACS_BENCH_RESTART    "1": once idle, call `restart-emacs' for real and
;;                          measure the second process too
;;
;; Startup ends at "idle": elpaca has built and activated every package and run
;; `elpaca-after-init-hook', `window-setup-hook' has run, and Emacs has reached
;; its command loop.  `emacs-init-time' stops at `after-init-hook', which is
;; before elpaca has done most of its work, so it understates the wait.
;;
;; The instance must not disturb a running Emacs sharing this config:
;;  - it gets its own server name, so it never takes over the live socket;
;;  - atomic-chrome's websocket ports are hardcoded and the live Emacs holds
;;    them, so a failure to bind there is swallowed (and reported);
;;  - it exits through `kill-emacs' with `kill-emacs-hook' emptied, so
;;    savehist, recentf, frame geometry and treemacs state are not rewritten
;;    from a throwaway session.  The restart measurement is the exception: it
;;    has to run the real shutdown hooks, and the driver puts the state files
;;    back afterwards.

;;; Code:

(defvar bench--out (getenv "EMACS_BENCH_OUT"))
(defvar bench--profile (equal (getenv "EMACS_BENCH_PROFILE") "1"))
(defvar bench--restart (equal (getenv "EMACS_BENCH_RESTART") "1"))
(defvar bench--fn-prefixes (split-string (or (getenv "EMACS_BENCH_FUNCTIONS") "") "," t))

;; Everything recorded is pushed as a vector, ready for `json-serialize'.
(defvar bench--marks nil "[NAME EPOCH-SECONDS] at each phase boundary, newest first.")
(defvar bench--swallowed nil "Errors the probe suppressed, for the report.")
(defvar bench--hook-times nil "[HOOK FUNCTION SECONDS] for each timed hook function.")
(defvar bench--loads nil "[FILE INCLUSIVE SELF] for each `load'.")
(defvar bench--procs nil "[COMMAND SECONDS SYNC] for each subprocess started.")
(defvar bench--evals nil "[LABEL SECONDS LENGTH] for each `eval' in elpaca's queue finalizer.")
(defvar bench--native-queued nil "Files handed to the async native compiler.")
(defvar bench--fn-stats (make-hash-table :test 'eq) "SYMBOL -> (CALLS INCLUSIVE SELF).")
(defvar bench--fn-stack nil)
(defvar bench--load-stack nil)
(defvar bench--loads-at-kill 0)
(defvar bench--in-finalize nil)

(defun bench--mark (name)
  (push (vector (symbol-name name) (float-time)) bench--marks))

(defun bench--marked-p (name)
  (seq-some (lambda (m) (equal (aref m 0) name)) bench--marks))

(defun bench--file (suffix) (concat bench--out suffix))

(defun bench--write (file string)
  "Write STRING to FILE atomically, so the driver never reads half of it.
Nothing is written without EMACS_BENCH_OUT, so loading the probe by hand
(to test it) cannot drop files in the current directory."
  (when bench--out
    (let ((tmp (concat file ".tmp"))
          (coding-system-for-write 'utf-8))
      (write-region string nil tmp nil 'silent)
      (rename-file tmp file t))))

(defun bench--write-time (suffix)
  (bench--write (bench--file suffix) (format "%.6f" (float-time))))

(defun bench--self-timed (stack fn record)
  "Call FN, then RECORD with its inclusive and self seconds; return FN's value.
STACK is a symbol holding one frame per enclosing timed call.  A frame
accumulates its children's inclusive time, and self is what is left: a
continuation-passing design like elpaca's then does not pile every step
into its caller (which is what `elp' does, and why it is no use here)."
  (let ((frame (list 0.0)) (t0 (float-time)))
    (set stack (cons frame (symbol-value stack)))
    (unwind-protect (funcall fn)
      (set stack (cdr (symbol-value stack)))
      (let ((incl (- (float-time) t0)))
        (when-let* ((parent (car (symbol-value stack))))
          (setcar parent (+ (car parent) incl)))
        (funcall record incl (- incl (car frame)))))))

(bench--write (bench--file ".pid") (number-to-string (emacs-pid)))

;; Own server socket, never the live Emacs's.
(setq server-name "emacs-bench")

;;;; Phase marks and finishing

(advice-add 'startup--load-user-init-file :before
            (lambda (&rest _) (bench--mark 'user-init-start)))
(add-hook 'after-init-hook (lambda () (bench--mark 'after-init)) -100)
(add-hook 'window-setup-hook (lambda () (bench--mark 'window-setup) (bench--maybe-finish)) 100)
(add-hook 'elpaca-after-init-hook (lambda () (bench--mark 'elpaca-ready) (bench--maybe-finish)) 100)

(defun bench--maybe-finish ()
  "Finish at the first timer after both `elpaca-after-init-hook' and
`window-setup-hook' have run, whichever order they come in.  With nothing to
build, elpaca finishes inside `after-init-hook', before the startup hooks.
A config without elpaca (package.el) finishes after `window-setup-hook'."
  (when (and (bench--marked-p "window-setup")
             (or (bench--marked-p "elpaca-ready") (not (featurep 'elpaca))))
    (run-at-time 0 nil #'bench--finish)))

(defun bench--exit ()
  (let ((kill-emacs-hook nil) (kill-emacs-query-functions nil))
    (kill-emacs 0)))

(defun bench--check-init ()
  "Exit at once if the config failed to load, instead of leaving a broken
window on screen until the driver's timeout.  Runs even when early-init.el
signalled, because the probe is loaded before anything that can fail."
  (let ((warnings (when-let* ((buf (get-buffer "*Warnings*")))
                    (with-current-buffer buf (buffer-string)))))
    ;; `init-file-had-error' covers init.el; an error in early-init.el only
    ;; shows as this warning.
    (when (or init-file-had-error
              (and warnings (string-match-p "error occurred while loading" warnings)))
      (bench--write (bench--file ".error") (or warnings "init failed"))
      (bench--exit))))
(add-hook 'emacs-startup-hook #'bench--check-init 100)

;; atomic-chrome binds fixed ports the live Emacs already holds.
(defun bench--atomic-chrome-guard ()
  (when (fboundp 'atomic-chrome-start-server)
    (advice-add 'atomic-chrome-start-server :around
                (lambda (orig &rest args)
                  (condition-case err (apply orig args)
                    (error (push (format "atomic-chrome-start-server: %s"
                                         (error-message-string err))
                                 bench--swallowed))))
                '((name . bench--guard)))))
(add-hook 'elpaca-after-init-hook #'bench--atomic-chrome-guard -200)
;; package.el: the server starts from `after-init-hook' itself.
(add-hook 'after-init-hook #'bench--atomic-chrome-guard -200)

;; Files queued for native compilation: no up-to-date eln existed for them.
;; Queued is not compiled: a file with a `no-native-compile' cookie is handed
;; over too (cl-loaddefs.el, every start) and only skipped by the worker, so
;; those are filtered out when reporting.
(defun bench--opts-out-of-native-p (file)
  "Non-nil if FILE's local variables say `no-native-compile: t'."
  (ignore-errors
    (let ((size (file-attribute-size (file-attributes file))))
      (with-temp-buffer
        (insert-file-contents file nil (max 0 (- size 3000)) size)
        (search-forward "no-native-compile: t" nil t)))))

(advice-add 'native--compile-async :before
            (lambda (files &rest _)
              (dolist (f (ensure-list files))
                (push (format "%s" f) bench--native-queued)))
            '((name . bench--native)))

;;;; Function timing (EMACS_BENCH_FUNCTIONS)

(defun bench--fn-instrument-1 (sym)
  (advice-add sym :around
              (lambda (orig &rest args)
                (bench--self-timed
                 'bench--fn-stack (lambda () (apply orig args))
                 (lambda (incl self)
                   (let ((st (or (gethash sym bench--fn-stats)
                                 (puthash sym (list 0 0.0 0.0) bench--fn-stats))))
                     (setcar st (1+ (car st)))
                     (setcar (cdr st) (+ (cadr st) incl))
                     (setcar (cddr st) (+ (caddr st) self))))))
              '((name . bench--fn))))

(defun bench--fn-instrument ()
  "Instrument functions with a requested prefix that are not yet.
Called again at later stages, since packages load as startup goes on."
  (mapatoms (lambda (sym)
              (when (and (fboundp sym)
                         (not (macrop sym))
                         (not (special-form-p sym))
                         (let ((name (symbol-name sym)))
                           (seq-some (lambda (p) (string-prefix-p p name)) bench--fn-prefixes))
                         (not (advice-member-p 'bench--fn sym)))
                (ignore-errors (bench--fn-instrument-1 sym))))))

(defun bench--fn-report ()
  "[name calls inclusive-seconds self-seconds], slowest self time first."
  (let (rows)
    (maphash (lambda (sym st)
               (push (vector (symbol-name sym) (car st) (cadr st) (caddr st)) rows))
             bench--fn-stats)
    (seq-take (sort rows (lambda (a b) (> (aref a 3) (aref b 3)))) 60)))

(defun bench--autoloads-progn-p (form)
  "Non-nil for elpaca's `(progn (let ((load-file-name F) ...) ...) ...)'."
  (and (eq (car-safe form) 'progn)
       (seq-every-p (lambda (sub)
                      (and (eq (car-safe sub) 'let)
                           (eq (car-safe (car-safe (cadr sub))) 'load-file-name)
                           (stringp (cadr (car (cadr sub))))))
                    (cdr form))))

(defun bench--time-eval (orig form args)
  "Evaluate FORM, recording the time; per package for elpaca's autoloads progn."
  (if (bench--autoloads-progn-p form)
      (let (value)
        (dolist (sub (cdr form) value)
          (let ((t0 (float-time)))
            (setq value (apply orig sub args))
            (push (vector (format "autoloads: %s" (file-name-nondirectory (cadr (car (cadr sub)))))
                          (- (float-time) t0) (length sub))
                  bench--evals))))
    (let ((t0 (float-time)))
      (unwind-protect (apply orig form args)
        (push (vector (string-limit (format "%S" form) 90) (- (float-time) t0)
                      (if (listp form) (length form) 0))
              bench--evals)))))

(defun bench--instrument-finalize-evals ()
  "elpaca evaluates every package's autoloads and `use-package' body, as
interpreted code, in `elpaca--finalize-queue'; time each of those forms."
  (advice-add 'elpaca--finalize-queue :around
              (lambda (orig &rest args)
                (let ((bench--in-finalize t)) (apply orig args)))
              '((name . bench--finalize)))
  (advice-add 'eval :around
              (lambda (orig form &rest args)
                (if (not bench--in-finalize)
                    (apply orig form args)
                  (let ((bench--in-finalize nil))
                    (bench--time-eval orig form args))))
              '((name . bench--eval)))
  ;; The finalizer also runs hooks (`elpaca-after-init-hook' among them);
  ;; time those by name, so its self time adds up.
  (dolist (runner '(run-hooks run-hook-with-args))
    (advice-add runner :around
                (lambda (orig hook &rest args)
                  (if (not bench--in-finalize)
                      (apply orig hook args)
                    (let ((bench--in-finalize nil) (t0 (float-time)))
                      (unwind-protect (apply orig hook args)
                        (push (vector (format "hook: %s" hook) (- (float-time) t0) 0)
                              bench--evals)))))
                '((name . bench--run-hooks)))))

(defun bench--fn-instrument-after-load (file)
  "Rescan after loading a FILE whose name has a requested prefix, so a package
first loaded by a hook (treemacs, from `elpaca-after-init-hook') is timed too.
Only then: a full symbol scan on every load would cost seconds."
  (let ((name (file-name-nondirectory file)))
    (when (seq-some (lambda (p) (string-prefix-p p name)) bench--fn-prefixes)
      (bench--fn-instrument))))

(when bench--fn-prefixes
  (with-eval-after-load 'elpaca
    (bench--fn-instrument)
    (bench--instrument-finalize-evals))
  (add-hook 'after-init-hook #'bench--fn-instrument -100)
  (add-hook 'after-load-functions #'bench--fn-instrument-after-load))

;;;; Profiling (EMACS_BENCH_PROFILE)

(defun bench--timed-call (hook f &rest args)
  "Call F with ARGS, recording its time as a member of HOOK."
  (let ((t0 (float-time)))
    (unwind-protect (apply f args)
      (push (vector (symbol-name hook) (string-limit (format "%S" f) 70) (- (float-time) t0))
            bench--hook-times))))

(defun bench--run-hook-timed (orig hook &rest args)
  "Run `elpaca-after-init-hook' member by member, timing each call.
Advice on the members instead undercounts: a member that is still an
autoload stub has its package loaded outside the advice."
  (if (or args (not (eq hook 'elpaca-after-init-hook)))
      (apply orig hook args)
    (dolist (f (default-value hook))
      (unless (eq f t) (bench--timed-call hook f)))))

(defvar bench--wrapped (make-hash-table :test 'eq) "Timing wrappers already on a hook.")

(defun bench--wrap-startup-hooks (&rest _)
  "Replace each member of the hooks startup runs after init.el by a timed
wrapper.  Advice on `run-hooks' cannot do this: preloaded native code
calls it directly.  So this runs after each init file loads, when the
members are in place and the hooks are about to run.  (Profile runs only: a
member that removes itself from the hook by name no longer finds itself.)"
  (dolist (hook '(after-init-hook emacs-startup-hook window-setup-hook))
    (set-default hook
                 (mapcar (lambda (f)
                           (if (or (eq f t) (gethash f bench--wrapped))
                               f
                             (let ((w (apply-partially #'bench--timed-call hook f)))
                               (puthash w t bench--wrapped)
                               w)))
                         (default-value hook)))))

(defun bench--time-hook (hook)
  "Wrap every named function on HOOK in timing advice.  Only for
`kill-emacs-hook', which C runs directly, out of reach of advice on
`run-hooks'."
  (dolist (fn (default-value hook))
    (when (and (symbolp fn) fn (not (eq fn t)))
      (advice-add fn :around
                  (lambda (orig &rest args)
                    (let ((t0 (float-time)))
                      (unwind-protect (apply orig args)
                        (push (vector (symbol-name hook) (symbol-name fn) (- (float-time) t0))
                              bench--hook-times))))
                  '((name . bench--timer))))))

(defun bench--cmd-string (strings)
  (string-limit (mapconcat #'identity (seq-filter #'stringp strings) " ") 120))

(defun bench--log-sync-proc (orig program &rest args)
  "Record a synchronous subprocess and how long Emacs blocked on it."
  (let ((t0 (float-time)))
    (prog1 (apply orig program args)
      (push (vector (bench--cmd-string (cons program (last args 3))) (- (float-time) t0) t)
            bench--procs))))

(when bench--profile
  (setq use-package-compute-statistics t)
  ;; Every subprocess started during startup.  A synchronous one blocks Emacs
  ;; but does not show up as Lisp time anywhere else.
  (advice-add 'call-process :around #'bench--log-sync-proc)
  (advice-add 'process-file :around #'bench--log-sync-proc)
  (advice-add 'make-process :around
              (lambda (orig &rest args)
                (push (vector (bench--cmd-string (plist-get args :command)) 0.0 :false)
                      bench--procs)
                (apply orig args)))
  (advice-add 'load :around
              (lambda (orig file &rest args)
                (bench--self-timed
                 'bench--load-stack (lambda () (apply orig file args))
                 (lambda (incl self)
                   (push (vector (format "%s" file) incl self) bench--loads)))))
  (advice-add 'run-hooks :around #'bench--run-hook-timed)
  (advice-add 'startup--load-user-init-file :after #'bench--wrap-startup-hooks))

;;;; Results

(defun bench--messages ()
  "Lines of *Messages* that look like trouble."
  (when-let* ((buf (get-buffer "*Messages*")))
    (with-current-buffer buf
      (seq-take
       (seq-filter (lambda (l) (string-match-p "[Ee]rror\\|[Ww]arning\\|Cannot\\|Failed" l))
                   (split-string (buffer-string) "\n" t))
       20))))

(defun bench--use-package-times ()
  (when (and bench--profile (boundp 'use-package-statistics))
    (let (rows)
      (maphash (lambda (name s)
                 (push (vector (symbol-name name) (use-package-statistics-time s)) rows))
               use-package-statistics)
      rows)))

(defun bench--result ()
  (list
   :pid (emacs-pid)
   :emacs-version emacs-version
   :window-system (if window-system (symbol-name window-system) "none")
   :before-init (float-time before-init-time)
   :marks (vconcat (reverse bench--marks))
   :gc-seconds gc-elapsed
   :cpu-seconds (float-time (get-internal-run-time))
   :native-queued (vconcat (seq-remove #'bench--opts-out-of-native-p
                                       (delete-dups (reverse bench--native-queued))))
   :trouble (vconcat (bench--messages))
   :swallowed (vconcat bench--swallowed)
   :fns (vconcat (bench--fn-report))
   :evals (vconcat (reverse bench--evals))
   :procs (vconcat (reverse bench--procs))
   :loads (vconcat bench--loads)
   :hooks (vconcat bench--hook-times)
   :use-package (vconcat (bench--use-package-times))
   ;; every feature loaded by idle (profile mode): what startup pulled in
   :features (if bench--profile (vconcat (mapcar #'symbol-name features)) [])))

;;;; Restart: time the real shutdown hooks and the real `restart-emacs'

(defun bench--kill-hooks-start ()
  ;; --functions then reports what shutdown calls, not startup.  Rescan before
  ;; the clock starts, so the scan is not counted as shutdown time.
  (when bench--fn-prefixes
    (clrhash bench--fn-stats)
    (bench--fn-instrument))
  (setq bench--hook-times nil
        bench--loads-at-kill (length bench--loads))
  (bench--time-hook 'kill-emacs-hook)
  (bench--write-time ".hooks-start"))

(defun bench--kill-hooks-end ()
  (bench--write-time ".hooks-end")
  (bench--write (bench--file ".kill-hooks.json")
                (json-serialize
                 (list :hooks (vconcat (mapcar (lambda (h) (vector (aref h 1) (aref h 2)))
                                               bench--hook-times))
                       :fns (vconcat (bench--fn-report))
                       ;; files loaded during shutdown (profile mode only)
                       :loads (vconcat (mapcar (lambda (l) (vector (aref l 0) (aref l 2)))
                                               (seq-take bench--loads
                                                         (- (length bench--loads)
                                                            bench--loads-at-kill))))))))

(defun bench--finish ()
  (bench--mark 'idle)
  ;; The second process of a restart finds .a.json already there.
  (let ((stage (if (file-exists-p (bench--file ".a.json")) "b" "a")))
    (bench--write (bench--file (concat "." stage ".json")) (json-serialize (bench--result)))
    (if (and bench--restart (equal stage "a"))
        (progn
          (add-hook 'kill-emacs-hook #'bench--kill-hooks-start -100)
          (add-hook 'kill-emacs-hook #'bench--kill-hooks-end 100)
          (run-at-time 0.5 nil (lambda ()
                                 (bench--write-time ".restart")
                                 (restart-emacs))))
      (run-at-time 0 nil #'bench--exit))))

(provide 'startup-probe)

;; Local Variables:
;; no-native-compile: t
;; End:
;;; startup-probe.el ends here
