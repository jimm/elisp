;; -*- lexical-binding: t; -*-

(if window-system
    (load-theme 'jim-light))

(setq Man-switches "-M /usr/share/man:/opt/homebrew/share/man"
      rubocopfmt-rubocop-command "rubocop-daemon-wrapper"
      my-shell #'shell
      my-alternate-shell #'eshell)
