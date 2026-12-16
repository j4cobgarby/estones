;;; estones.el --- Play the game of go, locally or online -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Jacob Garby

;; Author: Jacob Garby <post@jgarby.uk>
;; Version: 1.0
;; Package-Requires: ((emacs "29.1") (websocket "1.15"))
;; Keywords: games
;; URL: https://github.com/j4cobgarby/estones

;; This file is not part of GNU Emacs.

;;; Commentary:

;; estones lets you play the game of go visually and interactively, within
;; Emacs!  You can play local games, and there is also experimental support
;; for online games at https://online-go.com.
;;
;; Start with M-x estones-lobby.

;;; Code:

(require 'estones-game-logic)
(require 'estones-buffer)
(require 'estones-sgf)
(require 'estones-ogs)

;;;###autoload (autoload 'estones-lobby "estones" "Show the estones lobby." t)
;;;###autoload (autoload 'estones-new-local-game "estones" "Start a new local game of go." t)

(provide 'estones)

;;; estones.el ends here
