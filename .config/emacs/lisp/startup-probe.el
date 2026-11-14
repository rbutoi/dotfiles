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

;; atomic-chrome binds fixed ports the live Emacs already holds.  Advice on a
;; function not yet defined (or still an autoload) applies once it is, whichever
;; hook (elpaca's or `after-init-hook') ends up starting the server.
(advice-add 'atomic-chrome-start-server :around
            (lambda (orig &rest args)
              (condition-case err (apply orig args)
                (error (push (format "atomic-chrome-start-server: %s" (error-message-string err))
                             bench--swallowed))))
            '((name . bench--guard)))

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

(defvar bench--fn-regexp
  (and bench--fn-prefixes (concat "\\`" (regexp-opt bench--fn-prefixes)))
  "Matches a requested prefix.  Tested before anything else: a scan visits
every symbol, and this cuts it from ~40 to ~7 ms.")

(defun bench--fn-wanted-p (sym)
  (and (string-match-p bench--fn-regexp (symbol-name sym))
       (fboundp sym)
       (not (macrop sym))
       (not (special-form-p sym))
       (not (advice-member-p 'bench--fn sym))))

(defun bench--fn-instrument ()
  "Instrument every function already defined with a requested prefix."
  (mapatoms (lambda (sym)
              (when (bench--fn-wanted-p sym)
                (ignore-errors (bench--fn-instrument-1 sym))))))

(defun bench--fn-instrument-after-load (file)
  "Instrument what FILE has just defined, so a package first loaded later (by a
hook, as treemacs is) is timed too.  From FILE's `load-history' entry, not an
obarray scan: a scan per load would land inside the very load being timed."
  (if-let* ((entries (cdr (assoc file load-history))))
      (dolist (entry entries)
        (when (and (eq (car-safe entry) 'defun) (bench--fn-wanted-p (cdr entry)))
          (ignore-errors (bench--fn-instrument-1 (cdr entry)))))
    (bench--fn-instrument)))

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
        (let ((dt (- (float-time) t0)))   ; before printing FORM, which is not free
          (push (vector (string-limit (format "%S" form) 90) dt
                        (if (listp form) (length form) 0))
                bench--evals))))))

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
  (bench--fn-instrument)
  (add-hook 'after-load-functions #'bench--fn-instrument-after-load)
  (with-eval-after-load 'elpaca (bench--instrument-finalize-evals)))

;;;; Profiling (EMACS_BENCH_PROFILE)

(defun bench--timed-call (hook f &rest args)
  "Call F with ARGS, recording its time as a member of HOOK."
  (let ((t0 (float-time)))
    (unwind-protect (apply f args)
      (let ((dt (- (float-time) t0)))   ; before printing F, which is not free
        (push (vector (symbol-name hook)
                      (if (symbolp f)
                          (symbol-name f)
                        (let ((print-length 4) (print-level 2))
                          (string-limit (format "%S" f) 70)))
                      dt)
              bench--hook-times)))))

(defconst bench--timed-hooks
  '(after-init-hook emacs-startup-hook window-setup-hook elpaca-after-init-hook))

(defun bench--run-hooks-timed (orig &rest hooks)
  "Advice on `run-hooks': run each of HOOKS that is a startup hook member by
member, timing every call.  Timing at the call counts the package load of a
member that is still an autoload stub, which advice on the members misses.
startup.el passes several names in one call (`after-init-hook' with
`delayed-warnings-hook'), so each name is looked at."
  (dolist (h hooks)
    (if (memq h bench--timed-hooks)
        (run-hook-wrapped h (lambda (f) (bench--timed-call h f) nil))
      (funcall orig h))))

(defun bench--wrap-hook (hook)
  "Replace each member of HOOK by a timed wrapper.  For `kill-emacs-hook',
which C runs, out of reach of advice on `run-hooks'.  Must happen before the
hook starts: C walks the list it found."
  (set-default hook (mapcar (lambda (f) (if (eq f t) f (apply-partially #'bench--timed-call hook f)))
                            (default-value hook))))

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
  (advice-add 'run-hooks :around #'bench--run-hooks-timed))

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
   :use-package (vconcat (bench--use-package-times))))

;;;; Restart: time the real shutdown hooks and the real `restart-emacs'

(defun bench--kill-hooks-start ()
  ;; From here on, report what shutdown does, not startup (already written).
  (clrhash bench--fn-stats)
  (setq bench--hook-times nil
        bench--loads nil)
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
                                               bench--loads))))))

(defun bench--finish ()
  (bench--mark 'idle)
  ;; The second process of a restart finds .a.json already there.
  (let ((stage (if (file-exists-p (bench--file ".a.json")) "b" "a")))
    (bench--write (bench--file (concat "." stage ".json")) (json-serialize (bench--result)))
    (if (and bench--restart (equal stage "a"))
        (run-at-time 0.5 nil (lambda ()
                               ;; wrap the real members first, then bracket them
                               (bench--wrap-hook 'kill-emacs-hook)
                               (add-hook 'kill-emacs-hook #'bench--kill-hooks-start -100)
                               (add-hook 'kill-emacs-hook #'bench--kill-hooks-end 100)
                               (bench--write-time ".restart")
                               (restart-emacs)))
      (run-at-time 0 nil #'bench--exit))))

(provide 'startup-probe)

;; Local Variables:
;; no-native-compile: t
;; End:
;;; startup-probe.el ends here
