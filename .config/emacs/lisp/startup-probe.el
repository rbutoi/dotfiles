;;; startup-probe.el --- Timing probe for .local/bin/emacs_bench.py  -*- lexical-binding: t; -*-

;;; Commentary:

;; Loaded from the top of early-init.el, and only when EMACS_STARTUP_PROBE
;; points at this file; an ordinary start pays one `getenv'.  It never runs in
;; a normal session, only in the throwaway instances emacs_bench.py spawns.
;;
;; The driver talks to it through the environment:
;;
;;   EMACS_BENCH_OUT      path prefix; results go to <prefix>.a.json (and
;;                        .b.json after a restart), the pid to <prefix>.pid
;;   EMACS_BENCH_PROFILE  "1": also record per-file load times, per-function
;;                        time in the startup hooks, and use-package statistics
;;                        (this slows startup down, so profile runs are for
;;                        finding things, not for timing them)
;;   EMACS_BENCH_ELP      comma-separated function-name prefixes (say "elpaca"):
;;                        time every loaded function that starts with one,
;;                        inclusive and self.  (The sampling profiler is no
;;                        use here: its SIGPROF timer yields one sample in this
;;                        macOS GUI build, and `elp' only has inclusive times.)
;;   EMACS_BENCH_RESTART  "1": once ready, call `restart-emacs' for real and
;;                        measure the second process too
;;
;; "Ready" means the end of `elpaca-after-init-hook': every package built and
;; activated and its hook functions run.  `emacs-init-time' stops at
;; `after-init-hook', which is before elpaca has done most of its work, so it
;; understates the wait by a lot.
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
(defvar bench--elp-prefixes
  (when-let* ((v (getenv "EMACS_BENCH_ELP")))
    (split-string v "," t)))
(defvar bench--marks nil "Alist of (NAME . epoch-seconds), newest first.")
(defvar bench--swallowed nil "Errors the probe suppressed, for the report.")

(defun bench--mark (name)
  (push (cons name (float-time)) bench--marks))

(defun bench--file (suffix) (concat bench--out suffix))

(defun bench--write (file string)
  "Write STRING to FILE atomically, so the driver never reads half of it."
  (let ((tmp (concat file ".tmp"))
        (coding-system-for-write 'utf-8))
    (write-region string nil tmp nil 'silent)
    (rename-file tmp file t)))

(bench--mark 'probe-loaded)
(when bench--out
  (bench--write (bench--file ".pid") (number-to-string (emacs-pid))))

;; Own server socket, never the live Emacs's.
(setq server-name "emacs-bench")

;; Marks at the phase boundaries.
(advice-add 'startup--load-user-init-file :before
            (lambda (&rest _) (bench--mark 'user-init-start)))
(add-hook 'after-init-hook      (lambda () (bench--mark 'after-init))      -100)
(add-hook 'emacs-startup-hook   (lambda () (bench--mark 'startup-hook))    -100)
(add-hook 'window-setup-hook    (lambda () (bench--mark 'window-setup))    -100)

;;;; Profiling (opt-in)

(defvar bench--hook-times nil "(HOOK FUNCTION SECONDS) for each timed function.")
(defvar bench--loads nil "(FILE INCLUSIVE SELF) for each `load'.")
(defvar bench--load-stack nil)
(defvar bench--loads-at-kill 0)

(defun bench--time-hook (hook)
  "Wrap every symbol on HOOK in advice that records how long it takes."
  (dolist (fn (default-value hook))
    (when (and (symbolp fn) fn (not (eq fn t)))
      (advice-add fn :around
                  (lambda (orig &rest args)
                    (let ((t0 (float-time)))
                      (unwind-protect (apply orig args)
                        (push (list (symbol-name hook) (symbol-name fn)
                                    (- (float-time) t0))
                              bench--hook-times))))
                  '((name . bench--timer))))))

(defvar bench--procs nil "(COMMAND SECONDS-OR-0 SYNC) for each subprocess started.")

(defun bench--log-proc (kind orig program &rest args)
  "Advice body: record a subprocess spawn, and how long a synchronous one took."
  (let ((t0 (float-time))
        (cmd (format "%s" (if (stringp program) program kind))))
    (prog1 (apply orig program args)
      (push (list (string-limit (mapconcat #'identity
                                           (cons cmd (seq-filter #'stringp (last args 3)))
                                           " ")
                                120)
                  (- (float-time) t0)
                  (if (memq kind '(call-process process-file)) t :false))
            bench--procs))))

(defvar bench--fn-stats (make-hash-table :test 'eq) "SYMBOL -> (CALLS INCLUSIVE SELF).")
(defvar bench--fn-stack nil)

(defun bench--fn-instrument-1 (sym)
  "Record calls, inclusive and self time for SYMBOL.  Self time is what is left
after subtracting the inclusive time of instrumented functions it called, so a
continuation-passing design like elpaca's does not pile every step into its
caller (which is what `elp' does, and why it is no use here)."
  (advice-add sym :around
              (lambda (orig &rest args)
                (let ((frame (list 0.0)) (t0 (float-time)))
                  (push frame bench--fn-stack)
                  (unwind-protect (apply orig args)
                    (pop bench--fn-stack)
                    (let* ((incl (- (float-time) t0))
                           (st (or (gethash sym bench--fn-stats)
                                   (puthash sym (list 0 0.0 0.0) bench--fn-stats))))
                      (when bench--fn-stack
                        (setcar (car bench--fn-stack) (+ (car (car bench--fn-stack)) incl)))
                      (setcar st (1+ (car st)))
                      (setcar (cdr st) (+ (cadr st) incl))
                      (setcar (cddr st) (+ (caddr st) (- incl (car frame))))))))
              '((name . bench--fn))))

(defvar bench--evals nil "(LABEL SECONDS) for each `eval' elpaca's queue finalizer makes.")
(defvar bench--in-finalize nil)

(defun bench--eval-hooks ()
  "elpaca evaluates every package's autoloads and `use-package' body, as
interpreted code, in `elpaca--finalize-queue'.  That is most of its self time;
this splits it by form."
  (advice-add 'elpaca--finalize-queue :around
              (lambda (orig &rest args)
                (let ((bench--in-finalize t)) (apply orig args)))
              '((name . bench--finalize)))
  (advice-add 'eval :around
              (lambda (orig form &rest args)
                (if (not bench--in-finalize)
                    (apply orig form args)
                  (let ((t0 (float-time))
                        (bench--in-finalize nil))
                    (unwind-protect (apply orig form args)
                      (push (list (string-limit (format "%S" form) 90)
                                  (- (float-time) t0)
                                  (if (listp form) (length form) 0))
                            bench--evals)))))
              '((name . bench--eval))))

(defun bench--elp-instrument ()
  "Instrument functions with the requested prefixes that are not yet.
Called repeatedly during startup, since packages load in stages."
  (dolist (prefix bench--elp-prefixes)
    (mapatoms (lambda (sym)
                (when (and (fboundp sym)
                           (not (macrop sym))
                           (not (special-form-p sym))
                           (string-prefix-p prefix (symbol-name sym))
                           (not (advice-member-p 'bench--fn sym)))
                  (ignore-errors (bench--fn-instrument-1 sym)))))))

(when bench--elp-prefixes
  (with-eval-after-load 'elpaca (bench--elp-instrument) (bench--eval-hooks))
  (add-hook 'after-init-hook #'bench--elp-instrument -100))

(when bench--profile
  (setq use-package-compute-statistics t)
  ;; Every subprocess started during startup.  A synchronous `call-process'
  ;; blocks Emacs and shows up here but not in a CPU profile; neither does an
  ;; async one that something then waits on.
  (dolist (kind '(call-process process-file))
    (advice-add kind :around (apply-partially #'bench--log-proc kind)))
  (advice-add 'make-process :around
              (lambda (orig &rest args)
                (let ((cmd (plist-get args :command)))
                  (push (list (string-limit (mapconcat #'identity (seq-filter #'stringp cmd) " ") 120)
                              0.0 :false)
                        bench--procs))
                (apply orig args)))
  (advice-add 'load :around
              (lambda (orig file &rest args)
                (let ((frame (list 0.0)) (t0 (float-time)))
                  (push frame bench--load-stack)
                  (unwind-protect (apply orig file args)
                    (pop bench--load-stack)
                    (let ((incl (- (float-time) t0)))
                      (when bench--load-stack
                        (setcar (car bench--load-stack)
                                (+ (car (car bench--load-stack)) incl)))
                      (push (list file incl (- incl (car frame))) bench--loads))))))
  (dolist (hook '(after-init-hook emacs-startup-hook window-setup-hook
                  elpaca-after-init-hook))
    ;; first on the hook, so everything added during init is already there
    (add-hook hook (apply-partially #'bench--time-hook hook) -100)))

;;;; Ready

(defun bench--vec (list) (vconcat list))

(defun bench--messages ()
  "Lines of *Messages* that look like trouble."
  (when-let* ((buf (get-buffer "*Messages*")))
    (with-current-buffer buf
      (seq-take
       (seq-filter (lambda (l) (string-match-p "[Ee]rror\\|[Ww]arning\\|Cannot\\|Failed" l))
                   (split-string (buffer-string) "\n" t))
       20))))

(defun bench--elp-report ()
  "[name calls inclusive-seconds self-seconds] for each instrumented function."
  (when bench--elp-prefixes
    (let (rows)
      (maphash (lambda (sym st)
                 (push (vector (symbol-name sym) (car st) (cadr st) (caddr st)) rows))
               bench--fn-stats)
      (seq-take (sort rows (lambda (a b) (> (aref a 3) (aref b 3)))) 60))))

(defun bench--native-log ()
  "Start of the async native-compile log: which files were compiled this start."
  (when-let* ((buf (get-buffer "*Async-native-compile-log*")))
    (with-current-buffer buf
      (seq-take (split-string (buffer-string) "\n" t) 15))))

(defun bench--use-package-times ()
  (when (and bench--profile (boundp 'use-package-statistics))
    (let (rows)
      (maphash (lambda (name _)
                 (let ((s (gethash name use-package-statistics)))
                   (push (vector (symbol-name name)
                                 (use-package-statistics-time s))
                         rows)))
               use-package-statistics)
      rows)))

(defun bench--result (stage)
  (list
   :cpu-seconds (float-time (get-internal-run-time))
   :elp (bench--vec (bench--elp-report))
   :native-log (bench--vec (bench--native-log))
   :evals (bench--vec (mapcar (lambda (e) (vector (nth 0 e) (nth 1 e) (nth 2 e)))
                              (reverse bench--evals)))
   :procs (bench--vec (mapcar (lambda (p) (vector (nth 0 p) (nth 1 p) (nth 2 p)))
                              (reverse bench--procs)))
   :stage stage
   :pid (emacs-pid)
   :emacs-version emacs-version
   :window-system (if window-system (symbol-name window-system) "none")
   :before-init (float-time before-init-time)
   :marks (bench--vec
           (mapcar (lambda (m) (vector (symbol-name (car m)) (cdr m)))
                   (reverse bench--marks)))
   :gcs gcs-done
   :gc-seconds gc-elapsed
   :features (length features)
   :native-comp (if (and (fboundp 'native-comp-available-p) (native-comp-available-p)) t :false)
   ;; true when something was native-compiled during startup, i.e. the eln
   ;; cache was cold for some file
   :async-native-compile (if (get-buffer "*Async-native-compile-log*") t :false)
   :trouble (bench--vec (bench--messages))
   :swallowed (bench--vec bench--swallowed)
   :loads (bench--vec (mapcar (lambda (l) (vector (format "%s" (nth 0 l)) (nth 1 l) (nth 2 l)))
                              bench--loads))
   :hooks (bench--vec (mapcar (lambda (h) (vector (nth 0 h) (nth 1 h) (nth 2 h)))
                              bench--hook-times))
   :use-package (bench--vec (bench--use-package-times))))

(defun bench--exit ()
  (let ((kill-emacs-hook nil) (kill-emacs-query-functions nil))
    (kill-emacs 0)))

(defun bench--ready ()
  "End of `elpaca-after-init-hook'.  Not the end of startup: with nothing to
build elpaca finishes synchronously inside `after-init-hook', before
`emacs-startup-hook' and `window-setup-hook' have run."
  (bench--mark 'elpaca-ready)
  (bench--finish-when-idle))

(defun bench--finish-when-idle ()
  "Wait for the command loop, then record `idle' and finish.
Timers also fire from `sit-for' inside init, so insist that
`window-setup-hook' has run too."
  (run-at-time 0.01 nil
               (lambda ()
                 (if (assq 'window-setup bench--marks)
                     (bench--finish)
                   (bench--finish-when-idle)))))

(defun bench--finish ()
  (bench--mark 'idle)
  (let ((stage (if (file-exists-p (bench--file ".a.json")) "b" "a")))
    (bench--write (bench--file (concat "." stage ".json"))
                  (json-serialize (bench--result stage)))
    (cond
     ((and bench--restart (equal stage "a"))
      ;; Time the real shutdown hooks and the real `restart-emacs'.  The
      ;; second process finds .a.json already there and reports as stage b.
      (add-hook 'kill-emacs-hook
                (lambda ()
                  (bench--write (bench--file ".hooks-start") (format "%.6f" (float-time)))
                  (setq bench--hook-times nil
                        bench--loads-at-kill (length bench--loads))
                  ;; --functions then reports what shutdown calls, not startup
                  (when bench--elp-prefixes
                    (clrhash bench--fn-stats)
                    (bench--elp-instrument))
                  (bench--time-hook 'kill-emacs-hook))
                -100)
      (add-hook 'kill-emacs-hook
                (lambda ()
                  (bench--write (bench--file ".hooks-end") (format "%.6f" (float-time)))
                  (bench--write (bench--file ".kill-hooks.json")
                                (json-serialize
                                 (list :hooks (vconcat
                                               (mapcar (lambda (h) (vector (nth 1 h) (nth 2 h)))
                                                       bench--hook-times))
                                       :fns (vconcat (bench--elp-report))
                                       ;; files loaded during shutdown (profile mode only)
                                       :loads (vconcat
                                               (mapcar (lambda (l) (vector (format "%s" (nth 0 l)) (nth 2 l)))
                                                       (seq-take bench--loads
                                                                 (- (length bench--loads) bench--loads-at-kill))))))))
                100)
      (run-at-time 0.5 nil
                   (lambda ()
                     (bench--write (bench--file ".restart") (format "%.6f" (float-time)))
                     (restart-emacs))))
     (t (run-at-time 0 nil #'bench--exit)))))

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

(defun bench--check-init ()
  "Exit at once if the config failed to load, instead of leaving a broken
window on screen until the driver's timeout.  Runs even when early-init.el
signalled, because the probe is loaded before anything that can fail."
  (when (or init-file-had-error (not (featurep 'elpaca)))
    (bench--write (bench--file ".error")
                  (if-let* ((buf (get-buffer "*Warnings*")))
                      (with-current-buffer buf (buffer-string))
                    "init failed (no *Warnings* buffer)"))
    (bench--exit)))

(when bench--out
  (add-hook 'emacs-startup-hook #'bench--check-init 100)
  (add-hook 'elpaca-after-init-hook #'bench--atomic-chrome-guard -200)
  (add-hook 'elpaca-after-init-hook #'bench--ready 100))

(provide 'startup-probe)
;;; startup-probe.el ends here
