;;; estones-sgf.el --- Read estones games from SGF files -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Jacob Garby

;; This file is not part of GNU Emacs.

;;; Commentary:

;; Parser for Smart Game Format (SGF) files into estones games.
;; Following https://homepages.cwi.nl/~aeb/go/misc/sgf.html

;;; Code:

(require 'subr-x)
(require 'estones-game-logic)

(defun estones-sgf--skip-ws ()
  "Move point forward past a sequence of whitespace."
  (skip-chars-forward " \t\r\n"))

(defun estones-sgf--parse-prop-value ()
  "Parse a PropValue at point, returning the inner value as a string."
  (unless (= ?\[ (char-after)) (error "Expected [ at start of prop"))
  (forward-char)
  (let (chars)
    (while (not (eq ?\] (char-after)))
      (when (eobp)
        (user-error "Unterminated property"))
      (when (eq ?\\ (char-after))
        (forward-char))
      (push (char-after) chars)
      (forward-char))
    (forward-char)
    (concat (nreverse chars))))

(defun estones-sgf--parse-prop-ident ()
  "Parse a PropIdent, returning it as a string."
  (let ((start (point)))
    (when (= 0 (skip-chars-forward "A-Z"))
      (user-error "PropIdent expects chars in A-Z"))
    (buffer-substring-no-properties start (point))))

(defun estones-sgf--parse-property ()
  "Parse a Property at point, returning a list (IDENT VALUE ...)."
  (let ((ident (estones-sgf--parse-prop-ident))
        (values))
    (estones-sgf--skip-ws)
    (while (eq ?\[ (char-after))
      (push (estones-sgf--parse-prop-value) values)
      (estones-sgf--skip-ws))
    (unless values (user-error "No values found for ident %s" ident))
    (cons ident (nreverse values))))

(defun estones-sgf--parse-node ()
  "Parse a Node at point, returning a list (PROPERTY, ...)."
  (unless (eq ?\; (char-after)) (user-error "Expected ; to start a node"))
  (forward-char)
  (let ((props))
    (while (let ((case-fold-search nil)) (looking-at-p "[A-Z]"))
      (push (estones-sgf--parse-property) props)
      (estones-sgf--skip-ws))
    (cons :node (nreverse props))))

(defun estones-sgf--parse-game-tree ()
  "Parse a GameTree at point, returning it as nested lists.
The result is (:tree ITEM ...), where each ITEM is either a node, as
from `estones-sgf--parse-node', or a nested (:tree ...)."
  (estones-sgf--skip-ws)
  (unless (eq ?\( (char-after)) (user-error "Game tree should start with ("))
  (forward-char)
  ;; Each element in STACK is the parsed-so-far items in a GameTree that is yet
  ;; to be appended to RESULT (still being worked on).
  (let ((stack (list nil))
        (result nil))
    (while stack
      (estones-sgf--skip-ws)
      (pcase (char-after)
        ('nil (user-error "Unterminated game tree"))
        (?\( (forward-char)
             (push nil stack))
        (?\; (push (estones-sgf--parse-node) (car stack)))
        (?\) (forward-char)
             (let ((tree (cons :tree (nreverse (pop stack)))))
               (if stack
                   (push tree (car stack))
                 (setq result tree))))
        (c (user-error "Unexpected character `%c' in game tree" c))))
    result))

(defun estones-sgf--colour (colour-string)
  (pcase colour-string
    ("B" 'black)
    ("W" 'white)
    (_ (user-error "Invalid SGF colour string %s" colour-string))))

(defun estones-sgf--idx (board-size coord-string)
  "Convert an SGF move COORD-STRING to an estones index on a BOARD-SIZE board.
If COORD-STRING is empty, interpret it as a pass, and return nil."
  (if (string-empty-p coord-string)
      nil
    (let ((x (- (aref coord-string 0) ?a))
          (y (- (aref coord-string 1) ?a)))
      (estones--idx board-size x y))))

(defun estones-sgf--node-prop1 (node ident)
  "Return the first value of property IDENT in NODE."
  (car (cdr (assoc ident node))))

(defun estones-sgf--play-node (props parent board-size)
  "Play the move in an SGF node with properties PROPS after the game node PARENT.
Return the new game node, or PARENT if the SGF node has no move."
  (let* ((black-move (estones-sgf--node-prop1 props "B"))
         (white-move (estones-sgf--node-prop1 props "W"))
         (main (estones-node-main-move parent))
         (node (cond
                (black-move (estones--play-after-node
                             parent 'black (estones-sgf--idx board-size black-move)))
                (white-move (estones--play-after-node
                             parent 'white (estones-sgf--idx board-size white-move)))
                (t parent))))
    ;; Restore mainline move to whatever it was before (if so)
    (when main
      (setf (estones-node-main-move parent) main))
    node))

(defun estones-sgf--play-from (sgf start)
  "Play the moves in SGF into a game tree, starting after the game node START.
SGF is a (:tree ITEM ...), as returned by `estones-sgf--parse-game-tree'.
Each nested (:tree ...) is a variation, branching from the game node
reached just before it.  Return START."
  (let ((board-size (estones-board-size (estones-node-board-snapshot start)))
        ;; Each thing in `stack' is (TO-PLAY . NODE), where ITEMS are either game
        ;; trees or moves still to play, as in the SGF file, and NODE is the game
        ;; node reached so far.
        (stack (list (cons (cdr sgf) start))))
    (while stack
      (let ((frame (car stack)))
        (if (null (car frame))
            (pop stack)
          (let ((item (pop (car frame))))
            (pcase (car item)
              (:tree (push (cons (cdr item) (cdr frame)) stack))
              (:node (setcdr frame (estones-sgf--play-node
                                    (cdr item) (cdr frame) board-size))))))))
    start))

(defun estones-sgf--build-game (sgf)
  "Build an estones game from SGF.
SGF is the return value from `estones-sgf--parse-game-tree'."
  (let* ((root-node (car (cdr sgf)))
         ;; SGF says a missing size means 19; a missing komi we take as 0.
         (size (estones-sgf--node-prop1 root-node "SZ"))
         (komi (estones-sgf--node-prop1 root-node "KM"))
         (game (estones-game--make
                :root (estones--new-gametree
                       (if size (string-to-number size) (user-error "No board size (SZ) specified in SGF file"))
                       (if komi (string-to-number komi) 0))
                :black-name (estones-sgf--node-prop1 root-node "PB")
                :white-name (estones-sgf--node-prop1 root-node "PW")
                :title (estones-sgf--node-prop1 root-node "GN")
                :black-is-local t :white-is-local t)))
    (estones-sgf--play-from sgf (estones-game-root game))
    game))

(defun estones-sgf--build-game-from-buffer ()
  (beginning-of-buffer)
  (estones-sgf--build-game (estones-sgf--parse-game-tree)))

(defun estones-sgf--build-game-from-filepath (path)
  (with-temp-buffer (insert-file-contents-literally path)
                    (estones-sgf--build-game-from-buffer)))

(provide 'estones-sgf)

;;; estones-sgf.el ends here
