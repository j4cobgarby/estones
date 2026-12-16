;;; estones-buffer.el --- Interactive buffers for estones games -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Jacob Garby

;; This file is not part of GNU Emacs.

;;; Commentary:

;; `estones-mode', for viewing and playing a go game in a buffer, and the
;; estones lobby, from which games are started.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'svg)
(require 'estones-game-logic)

(defgroup estones nil
  "Play the game of go."
  :group 'games
  :prefix "estones-")

(defvar-local estones--game nil
  "The `estones-game' that this buffer represents.")

(defvar-local estones--active-node nil
  "The currently active `estones-node' (within `estones--game's tree).")

(defvar-local estones--dead-stones nil
  "A list of stone indices that are currently supposed to be dead.")

(defmacro estones--for-each-buffer (body)
  "Do BODY with each buffer that's in `estones-mode'."
  `(dolist (buf (buffer-list))
     (with-current-buffer buf
       (when (eq major-mode 'estones-mode)
         ,body))))

(defcustom estones-svg-tile-size 20
  "Size of one board intersection when drawing the board as SVG."
  :type 'natnum
  :initialize #'custom-initialize-default
  :set (lambda (sym val)
         (set-default sym val)
         (estones--for-each-buffer (estones-render-current))))

(defun estones--reset-dead-stones (&optional idxs)
  (setq estones--dead-stones idxs))

(defun estones--require-active-node ()
  "Return the current buffer's active node, or signal an error."
  (or estones--active-node (user-error "No active Go node")))

(defun estones--require-game ()
  "Return the current buffer's go game, or signal an error."
  (or estones--game (user-error "No active Go game")))

(defface estones-board-face
  '((t :background "#e2b451" :foreground "#b78e37"))
  "Face for Go board background and lines.")

(defface estones-black-stone-face
  '((t :inherit estones-board-face :foreground "black"))
  "Face for black stones.")

(defface estones-white-stone-face
  '((t :inherit estones-board-face :foreground "white"))
  "Face for white stones.")

;;;; Rendering Logic

(defun estones--star-offset (size) (if (>= size 13) 3 2))
(defun estones--star-center? (size)
  (and (cl-oddp size) (>= size 13)))
(defun estones--star-middle? (size)
  (and (cl-oddp size) (>= size 15)))

(defun estones--is-star-point? (board x y)
  (let* ((size (estones-board-size board))
         (lo (estones--star-offset size))
         (hi (- size lo 1))
         (half (/ size 2)))
    (or (and (member x (list lo hi))
             (member y (list lo hi)))
        (and (estones--star-center? size)
             (eql x half) (eql y half))
        (and (estones--star-middle? size)
             (member x (list lo hi half))
             (member y (list lo hi half))))))

(defun estones--node-link (node)
  (insert-text-button (estones--coords (estones-node-board-snapshot node)
                                      (estones-move-idx (estones-node-move node)))
                      'action (lambda (_btn) (estones--seek-to node))
                      'follow-link t))

(defun estones--svg-cross (svg midx midy radius &rest args)
  (apply #'svg-line svg (- midx radius) (- midy radius) (+ midx radius) (+ midy radius) args)
  (apply #'svg-line svg (+ midx radius) (- midy radius) (- midx radius) (+ midy radius) args))

(defun estones--svg-tile (x y node)
  "Returns an svg image representing a tile at stone position X, Y in NODE."
  (let* ((board (estones-node-board-snapshot node))
         (size (estones-board-size board))
         (left-edge (= x 0)) (right-edge (= x (1- size)))
         (top-edge (= y 0)) (bottom-edge (= y (1- size)))
         (tile-size estones-svg-tile-size)
         (tile-mid (/ tile-size 2.0))
         (last-move (estones-node-move node))
         (stone (estones--stone-at board x y))
         (bg "#e2b451")
         (line "#493b05")
         (svg (svg-create tile-size tile-size :stroke line :stroke-width 1))
         (idx (estones--idx board x y))
         (dead? (member idx estones--dead-stones))
         (stone-colour (when stone
                         (concat (if (eql stone 'black)
                                     "#000000" "#ffffff")
                                 (when dead? "90")))))
    (svg-rectangle svg 0 0 tile-size tile-size :fill bg :stroke-width 0)
    (unless left-edge
      (svg-line svg 0 tile-mid tile-mid tile-mid))
    (unless right-edge
      (svg-line svg tile-mid tile-mid tile-size tile-mid))
    (unless top-edge
      (svg-line svg tile-mid 0 tile-mid tile-mid))
    (unless bottom-edge
      (svg-line svg tile-mid tile-mid tile-mid tile-size))
    (when (estones--is-star-point? board x y)
      (svg-circle svg tile-mid tile-mid 3 :fill line :stroke-width 0))
    (when stone
      (svg-circle svg tile-mid tile-mid (* tile-mid 0.9) :fill stone-colour))
    (when (and last-move (eq (estones-move-idx last-move) idx))
      (svg-circle svg tile-mid tile-mid (* tile-mid 0.6)
                  :stroke (if (eql stone 'black)
                              "white"
                            "black")
                  :stroke-width 2 :fill "#00000000"))
    (when dead?
      (estones--svg-cross svg tile-mid tile-mid (* tile-mid 0.5) :stroke "#ff5050" :stroke-width 2))
    (propertize " " 'display (svg-image svg :ascent 'center)
                'grid-idx idx)))

(defun estones--display-svg (node)
  (let* ((board (estones-node-board-snapshot node))
         (size (estones-board-size board)))
    (dotimes (y size)
      (dotimes (x size)
        (insert (estones--svg-tile x y node)))
      (newline))))

(defun estones--render (game active-node)
  "Draw ACTIVE-NODE of GAME into the current buffer.
Mainly called by `estones-render-current'."
  (let* ((board (estones-node-board-snapshot active-node))
         (last-move (estones-node-move active-node))
         (inhibit-read-only t)
         (save-point (point)))
    (erase-buffer)
    ;; Game description
    (insert (format "'%s'\n------\n" (estones-game-title game)))
    (insert (format "%s (black) VS %s (white)\n"
                    (estones-game-black-name game)
                    (estones-game-white-name game)))
    ;; Board
    (estones--display-svg active-node)
    ;; Sibling moves
    (let ((siblings (estones--siblings active-node)))
      (insert "Siblings: ")
      (dolist (sib siblings)
        (if (eq sib active-node) (insert "<"))
        (estones--node-link sib)
        (if (eq sib active-node) (insert ">"))
        (insert "  "))
      (insert "\n"))
    ;; Current move info
    (insert (format "Move %d -- "
                    (estones-node-move-number active-node)))
    (if (estones-node-both-passed active-node)
        (pcase-let* ((`(,score-black . ,score-white) (estones-score-game)))
          (insert (format "game over (both passed)\n\nScore: B: %g, W: %g"
                          score-black score-white)))
      (insert (format "%s to play \n" (if last-move
                                          (estones--other-colour (estones-move-colour last-move))
                                        'black)))
      (let ((prisoners (estones-board-prisoners board)))
        (insert (format "Prisoner points: B: %d  W: %d\n"
                        (car prisoners) (cdr prisoners)))))
    (when-let* ((children (estones-node-children active-node))
                (mainline (estones-node-main-move active-node)))
      (insert "\nContinuations: ")
      (dolist (child children)
        (if (eq child mainline) (insert "*"))
        (estones--node-link child)
        (insert "  ")))
    (goto-char save-point)))

(defun estones-render-current ()
  (estones--render (estones--require-game) (estones--require-active-node)))

;;;; Mode stuff

(defvar-keymap estones-mode-map
  :parent special-mode-map
  "RET" #'estones--make-move-at-point
  "SPC" #'estones--make-move-at-point
  "." #'estones--pass-move
  "k" #'estones-toggle-group-dead-at-point
  "n" #'estones-seek-forward
  "p" #'estones-seek-back
  "f" #'estones-seek-sibling
  "b" #'estones-seek-sibling-back)

(define-derived-mode estones-mode special-mode "Estones"
  "Major mode for playing Go.

\\{estones-mode-map}"
  (setq-local cursor-type 'hollow))

(defun estones-game-buffer (game &optional jump-to-end)
  "Create and open a buffer to play GAME, which is an `estones-game'.
If JUMP-TO-END, then the initial view is the end of the mainline."
  (let ((buf (generate-new-buffer (format "*Go '%s'*" (estones-game-title game)))))
    (with-current-buffer buf
      (estones-mode)
      (setq estones--game game)
      (setq estones--active-node (if jump-to-end
                                     (estones-game--main-leaf estones--game)
                                   (estones-game-root estones--game)))
      (estones-render-current))
    (pop-to-buffer-same-window buf)
    buf))

(defvar-local estones--make-move-lambda
  (lambda (idx) (estones--make-move-directly idx))
  "Function called when the user tries to play a move in an estones buffer.
This lets external go game interfaces (like OGS) be implemented.
It should be a function which takes one argument: the index to play a
stone at.  It should then do something which amounts to playing that
move after `estones--active-node' and updating `estones--game' (and
probably `estones--active-node').")

(defun estones--make-move-directly (idx &optional colour)
  "Play a COLOUR stone at IDX directly after the currently active node.
If COLOUR is nil, it is whoever's turn it is."
  (interactive (list (read-number "Index: ")))
  (when (estones-node-both-passed (estones--require-active-node))
    (user-error "Cannot play anymore; both players passed"))
  (let ((node (estones--require-active-node)))
    (setq estones--active-node (estones--play-after-node node colour idx))
    (estones--reset-dead-stones)
    (estones-render-current)))

(defun estones--make-move-at-point ()
  "Play a stone at the intersection at point."
  (interactive)
  (let ((idx (get-text-property (point) 'grid-idx)))
    (unless idx (user-error "Point must be over an intersection on the board"))
    (funcall estones--make-move-lambda idx)))

(defun estones--make-move-at-mouse (event)
  "Play a stone at the intersection clicked on in EVENT."
  (interactive "e")
  (let* ((pos (posn-point (event-start event)))
         (stone-idx (get-text-property pos 'grid-idx)))
    (unless stone-idx (user-error "Cannot play a stone here; not on board"))
    (funcall estones--make-move-lambda stone-idx)))

(defun estones--pass-move ()
  "Pass instead of playing a stone."
  (interactive)
  (funcall estones--make-move-lambda nil))


;;; Navigating through game

(defun estones--seek-to (node)
  (setq estones--active-node node)
  (estones--reset-dead-stones)
  (estones-render-current))

(defun estones-seek-back ()
  "Go back to the previous move."
  (interactive)
  (estones--seek-to
   (or (estones-node-parent estones--active-node)
       estones--active-node)))

(defun estones-seek-forward ()
  "Go forward to the next move along the main line."
  (interactive)
  (estones--seek-to
   (or (estones-node-main-move estones--active-node)
       estones--active-node)))

(defun estones--siblings (node)
  "Return all of NODE's siblings, including itself."
  (let ((parent (estones-node-parent node)))
    (if parent
        (estones-node-children parent)
      (remove node (list node)))))

(defun estones--sibling (node offset)
  "Return a sibling of NODE that is the OFFSET'th next in the list."
  (let* ((children (estones--siblings node))
         (idx (cl-position node children))
         (num-children (length children)))
    (nth (mod (+ idx offset) num-children) children)))

(defun estones-seek-sibling (offset)
  "Go to the OFFSET'th next alternative to the current move."
  (interactive "p")
  (estones--seek-to
   (estones--sibling (estones--require-active-node)
                     offset)))

(defun estones-seek-sibling-back (offset)
  "Go to the OFFSET'th previous alternative to the current move."
  (interactive "p")
  (estones--seek-to
   (estones--sibling (estones--require-active-node)
                     (- offset))))

;;; Scoring

(defun estones--scoring-p ()
  "Is the active game in scoring phase?"
  (estones-node-both-passed (estones--require-active-node)))

(defun estones-score-game ()
  "Returns (WHITE . BLACK) score of active game."
  (estones--calculate-score (estones-node-board-snapshot (estones--require-active-node))
                            estones--dead-stones))

(defun estones--set-group-dead (idx dead?)
  "Set the dead status of the group around IDX.
If DEAD? is nil, then make it not dead, otherwise make it dead."
  (let ((group (car (estones--expand (estones-node-board-snapshot (estones--require-active-node))
                                idx))))
    (setq estones--dead-stones
          ;; Either add (if dead) or remove the group in `estones--dead-stones'
          (funcall (if dead? #'seq-union #'seq-difference)
                   estones--dead-stones group
                   #'equal))))

(defun estones--toggle-group-dead (idx)
  "Toggle the dead-status of the group around IDX."
  (estones--set-group-dead idx (not (member idx estones--dead-stones))))

(defun estones-toggle-group-dead-at-point ()
  "Toggle whether the group at point is counted as dead when scoring."
  (interactive)
  (unless (estones--scoring-p)
    (user-error "No purpose in considering dead groups until game is over"))
  (let ((idx (get-text-property (point) 'grid-idx)))
    (unless idx (user-error "Point must be over an intersection on the board"))
    (unless (aref (estones-board-grid (estones-node-board-snapshot (estones--require-active-node))) idx)
      (user-error "Cannot kill empty group"))
    (estones--toggle-group-dead idx)
    (estones-render-current)))

;;; Lobby/Entering games

(define-derived-mode estones-lobby-mode special-mode "Estones Lobby"
  "Mode for entering games of go.")

(define-key estones-lobby-mode-map "g" #'estones-lobby)

(defun estones-new-local-game (size komi &optional black-name white-name title)
  "Start a new local game with board SIZE and KOMI.
BLACK-NAME, WHITE-NAME and TITLE name the players and the game."
  (interactive "nBoard size: \nnKomi: \nsBlack: \nsWhite: \nsTitle: ")
  (estones-game-buffer (estones-game--make
                        :root (estones--new-gametree size komi)
                        :black-name (or black-name "Black")
                        :white-name (or white-name "White")
                        :title (or title "Unnamed Local Game")
                        :black-is-local t
                        :white-is-local t)))

(defun estones-new-game-from-sgf-buffer (buffer-name)
  (interactive "bChoose buffer containing SGF: ")
  (with-current-buffer buffer-name
    (estones-game-buffer (estones-sgf--build-game-from-buffer))))

(defun estones-new-game-from-sgf-path (sgf-path)
  (interactive "fYour SGF file: ")
  (estones-game-buffer (estones-sgf--build-game-from-filepath sgf-path)))

(defun estones-lobby--list-link (lbl fn &optional description)
  (insert " > ")
  (insert-text-button lbl
                      'action (lambda (_btn) (funcall fn))
                      'follow-link t)
  (insert "\n")
  (when description
    (insert (concat "    - " description "\n"))))

(defun estones-lobby--sep ()
  (insert "  ------\n"))

(defun estones-lobby--local-links ()
  (estones-lobby--list-link "New local game"
                            (lambda () (call-interactively #'estones-new-local-game)))
  (estones-lobby--list-link "Load SGF buffer"
                            (lambda () (call-interactively #'estones-new-game-from-sgf-buffer)))
  (estones-lobby--list-link "Load SGF from file path"
                            (lambda () (call-interactively #'estones-new-game-from-sgf-path))))

(defvar estones-lobby-functions
  (list (cons "Local Games" #'estones-lobby--local-links))
  "List of (LABEL . FUNCTION), defining each section in the estones lobby.
The function should insert some links to start/join whatever games
\(with `estones-lobby--list-link').")

(defun estones-lobby ()
  "Show the Estones lobby."
  (interactive)
  (let ((buf (get-buffer-create "*Estones*")))
    (with-current-buffer buf
      (estones-lobby-mode)
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert "Stones for Emacs!\n")
        (dolist (section estones-lobby-functions)
          (let ((lbl (car section))
                (func (cdr section)))
            (insert (concat "\n" lbl "\n"))
            (funcall func))))
      (goto-char (point-min))
      (forward-button 1))
    (pop-to-buffer buf '(display-buffer-same-window . ()))))

;;; Duplicate/Mirror Buffers

(defun estones--all-buffer-games ()
  "Find all games that are open in estones buffers."
  (let ((games))
    (estones--for-each-buffer (push (estones--require-game) games))
    games))

(defun estones-select-game (&optional prompt)
  "Interactively select a game from all estones buffers.
PROMPT is the prompt to use."
  (interactive)
  (let* ((alist (mapcar (lambda (g) (cons (estones-game-title g) g)) (estones--all-buffer-games)))
         (choice (completing-read (or prompt "Game: ") alist nil t)))
    (cdr (assoc choice alist))))

(defun estones-make-copy (&optional game)
  "Open a new buffer with a copy of GAME, chosen from the open games."
  (interactive (list (estones-select-game "Game to copy: ")))
  (unless game (user-error "No game to copy"))
  (estones-game-buffer (estones-game--deep-copy game)))

(defun estones-buffer-copy ()
  "Make a new estones buffer as a copy of the game in the current buffer.
The new buffer is treated as a local game, even if copying a remote game."
  (interactive)
  (estones-game-buffer (estones-game--deep-copy (estones--require-game))))

(provide 'estones-buffer)

;;; estones-buffer.el ends here
