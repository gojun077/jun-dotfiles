; -*- lexical-binding:t; mode: emacs-lisp -*-

;; 'early-init.el' for Asahilinux Fedora Remix
;; Created on: Sat 28 Jun 2025
;; Created by: gopeterjun@naver.com
;; Last Updated: Sat 05 Dec 2026
;;
;; Settings loaded before package system and GUI are initialized
;; These configs are for Emacs 30.1 and higher.
;;; Code:


;; Fedora's cmake-data and rpmdevtools ship site-start.d files without a
;; `lexical-binding' cookie. Emacs loads site-start.d before this file and
;; displays the resulting warnings after init, so suppress just those two.
;; Bugzilla upstream: https://bugzilla.redhat.com/show_bug.cgi?id=2535610
;; https://bugzilla.redhat.com/show_bug.cgi?id=2524933
(with-eval-after-load 'warnings
  (dolist (file '("cmake-init.el" "rpmdev-init.el"))
    (add-to-list 'warning-suppress-log-types
                 `(files missing-lexbind-cookie
                         ,(concat "/usr/share/emacs/site-lisp/site-start.d/"
                                  file)))))

;; Completely disable package.el
(setq package-enable-at-startup nil)
(setq package--init-file-ensured t)
(setq package-quickstart nil)

;; enable 'use-package-report'. Run with 'M-x use-package-report'
(setq use-package-compute-statistics t)
;; Optional noise control:
(setq use-package-verbose t
      use-package-minimum-reported-time 0.01)  ;; seconds

;; reduce startup Garbage Collection for clearer, faster startup
(setq gc-cons-threshold most-positive-fixnum
      gc-cons-percentage 0.6)

;; run emacs startup profiler with 'EMACS_PROFILE_STARTUP=1 emacs'
(when (getenv "EMACS_PROFILE_STARTUP")
  (require 'profiler)
  (profiler-start 'cpu+mem)
  (add-hook 'emacs-startup-hook
            (lambda ()
              (profiler-stop)
              (unless (daemonp) (profiler-report)))))

;; print how long it takes for emacs to start
(add-hook 'emacs-startup-hook
          (lambda ()
            (setq gc-cons-threshold (* 64 1024 1024)
                  gc-cons-percentage 0.1)
            (message "Emacs ready in %s (%.3fs, %d GCs)"
                     (emacs-init-time)
                     (float-time
                      (time-subtract
                       after-init-time
                       before-init-time))
                     gcs-done))
          t)  ;; append so it runs after the default startup message

;; --- use straight.el instead of package.el ---
;;
;; Disable straight.el autoload caching - lexical binding is not
;; available when straight-cache-autoloads is enabled, and this
;; can cause  'symbol value void' errors when loading packages
(setq straight-cache-autoloads nil)
(defvar bootstrap-version)
(let ((bootstrap-file
       (expand-file-name
        "straight/repos/straight.el/bootstrap.el"
        (or (bound-and-true-p straight-base-dir)
            user-emacs-directory)))
      (bootstrap-version 7))
  (unless (file-exists-p bootstrap-file)
    (with-current-buffer
        (url-retrieve-synchronously
         "https://raw.githubusercontent.com/radian-software/straight.el/develop/install.el"
         'silent 'inhibit-cookies)
      (goto-char (point-max))
      (eval-print-last-sexp)))
  (load bootstrap-file nil 'nomessage))

;; -----------------------------------------------------------------
;; Pre-load straight.el's newer `transient' so that Emacs 30's older
;; built-in copy (v0.7.2.2 at /usr/share/emacs/30.2/lisp/transient.*)
;; does not get picked up via autoloads before straight's version
;; (v0.12+) is available. Magit >= 4.5 requires `transient--set-layout'
;; which was added in transient 0.12.
;;
;; This MUST happen before any code can touch a transient autoload
;; (magit, magit-section, etc. all ship such autoloads).
(straight-use-package 'transient)
(require 'transient)

; don't show menu bar
(menu-bar-mode 0)
; don't show scrollbar
(scroll-bar-mode 0)
