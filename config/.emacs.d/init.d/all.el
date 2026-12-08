;; -*- lexical-binding: t; -*-

;; Example code to place in the actual Emacs init.el file
;; (let ((init-dir (concat user-emacs-directory "/init.d")))
;;   (load-file (concat init-dir "/all.el")))


(let ((init-dir (concat user-emacs-directory "/init.d")))
  (load-file (concat init-dir "/macros.el"))
  (load-file (concat init-dir "/functions.el"))
  (load-file (concat init-dir "/basic-settings.el"))
  (load-file (concat init-dir "/pkg-setup.el"))
  (load-file (concat init-dir "/c-style-preferences.el"))
  (load-file (concat init-dir "/enable-commands.el"))
  (load-file (concat init-dir "/hooks.el"))
  (load-file (concat init-dir "/keybindings.el"))
  (load-file (concat init-dir "/theme.el"))
  )
