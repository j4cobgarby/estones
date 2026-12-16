;;; estones-game-logic.el --- Go rules and game logic for estones -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Jacob Garby

;; This file is not part of GNU Emacs.

;;; Commentary:

;; Representation of go boards, moves and game trees, plus playing moves and scoring.

;;; Code:

(require 'cl-lib)

(defconst estones--column-glyphs "ABCDEFGHJKLMNOPQRSTUVWXYZ"
  "Column letters for board coords (no I).")

(cl-defstruct (estones-move (:constructor estones-move--make))
  "Represents one go move.
COLOUR is the player's stone colour, `black' or `white';
IDX is the index in the board grid of the stone's position."
  colour
  idx)

(cl-defstruct (estones-board (:constructor estones-board--make) (:copier nil))
  "State of a go board of SIZE rows (and SIZE columns), and a given KOMI value.
GRID is a vector representing the board matrix;
KO is the active ko point, or nil if there isn't one;
PRISONERS is a tuple (black's prisoners . white's prisoners)."
  size
  komi
  grid
  ko
  prisoners)

(defun estones-board--deep-copy (board)
  (estones-board--make :size (estones-board-size board)
                   :komi (estones-board-komi board)
                   :grid (copy-sequence (estones-board-grid board))
                   :ko (estones-board-ko board)
                   :prisoners (let ((prisoners (estones-board-prisoners board)))
                                (cons (car prisoners) (cdr prisoners)))))

;; Nicer printing of estones-boards, for debugging
(cl-defmethod cl-print-object ((b estones-board) stream)
  (princ (format "#<estones-board %d>" (estones-board-size b))
         stream))

(cl-defstruct (estones-node (:constructor estones-node--make))
  "Builds up a tree representing a whole go game.
Each node in the tree stores a copy of the board BOARD-SNAPSHOT after that move,
as well as the MOVE that led to it."
  move                    ; an estones-move
  board-snapshot          ; a copy of an estones-board
  parent                  ; a reference to the previous estones-node in the tree
  children                ; all continuations
  main-move               ; a NODE, not a move
  move-number
  both-passed)

(cl-defmethod cl-print-object ((n estones-node) stream)
  (princ (format "#<estones-node move=%S (%d children)>"
                 (let ((mv (estones-node-move n))
                       (board (estones-node-board-snapshot n)))
                   (when mv (format "[%S %s]"
                            (estones-move-colour mv)
                            (estones--coords board (estones-move-idx mv)))))
                 (length (estones-node-children n)))
         stream))

(defun estones-node--deep-copy (node &optional parent)
  "Return a deep copy of NODE, including recursive copies of its children.
PARENT is used as the copy's parent."
  (let ((new-node (estones-node--make :move (estones-node-move node)
                                      :board-snapshot (estones-board--deep-copy (estones-node-board-snapshot node))
                                      :parent parent
                                      :move-number (estones-node-move-number node))))
    (dolist (child (estones-node-children node) new-node)
      (let ((new-child (estones-node--deep-copy child new-node)))
        (when (eq child (estones-node-main-move node))
          (setf (estones-node-main-move new-node) new-child))
        (push new-child (estones-node-children new-node))))))

(cl-defstruct (estones-game (:constructor estones-game--make))
  "A container for a whole game (an `estones-node') + metadata."
  root                    ; Root `estones-node'
  black-name              ; Black player's name
  white-name              ; White player's name
  black-is-local          ; t if I can make moves for black
  white-is-local          ; t if I can make moves for white
  title                   ; Name of the game
  has-ended)              ; t if the game is over (e.g. finished on a server)

(cl-defmethod cl-print-object ((g estones-game) stream)
  (princ (format "#<estones-game '%s'>" (estones-game-title g))
         stream))

(defun estones-game--main-leaf (game)
  "Find the leaf of the main line in GAME."
  (let ((node (estones-game-root game)))
    (while (estones-node-main-move node)
      (setq node (estones-node-main-move node)))
    node))

(defun estones-game--deep-copy (game &optional local)
  "Make a deep copy of GAME.
If LOCAL, both players of the copy are local."
  (estones-game--make :root (estones-node--deep-copy (estones-game-root game))
                      :black-name (estones-game-black-name game)
                      :white-name (estones-game-white-name game)
                      :black-is-local (or local (estones-game-black-is-local game))
                      :white-is-local (or local (estones-game-white-is-local game))
                      :title (concat "Copy of "(estones-game-title game))))

(defun estones--local-to-play-p (game)
  "Return non-nil if it is a local player's turn in GAME.
This follows the game's mainline to its leaf node."
  (if (eql 'black (estones--next-move-colour (estones-node-move (estones-game--main-leaf game))))
      (estones-game-black-is-local game)
    (estones-game-white-is-local game)))

(defun estones--setup-board (board size)
  "Initialise BOARD by setting its SIZE.
Its grid is set to a blank grid of the correct size."
  (unless (and (integerp size) (<= 2 size (length estones--column-glyphs)))
    (user-error "Bad board size: %s" size))
  (setf (estones-board-size board) size)
  (let ((size (estones-board-size board)))
    (setf (estones-board-grid board) (make-vector (* size size) nil)
          (estones-board-ko board) nil
          (estones-board-prisoners board) (cons 0 0)))
  board)

(defun estones--idx (board x y)
  "Convert X, Y coords to a vector index.
BOARD is either an `estones-board' or a number for the board size."
  (let ((board-size (if (numberp board)
                        board
                      (estones-board-size board))))
      (+ x (* y board-size))))

(defun estones--xy (board idx)
  "Convert vector index IDX on BOARD to (X . Y) coords."
  (let ((size (estones-board-size board)))
    (cons (% idx size) (/ idx size))))

(defun estones--coords (board idx)
  "Convert index IDX on BOARD into human-readable coordinates."
  (if idx
      (pcase-let* ((`(,x . ,y) (estones--xy board idx))
                   (column (aref estones--column-glyphs x))
                   (row (number-to-string
                         (- (estones-board-size board) y))))
        (format "%c%s" column row))
    "(pass)"))

(defun estones--stone-at (board x y)
  "Return the stone on BOARD at coords X, Y."
  (aref (estones-board-grid board) (estones--idx board x y)))

(defun estones-board--neighbours (board idx)
  "Return the adjacent neighbours of point IDX on BOARD."
  (let* ((size (estones-board-size board))
         (xy (estones--xy board idx))
         (x (car xy))
         (y (cdr xy))
         neighbs)
    (when (> x 0) (push (1- idx) neighbs))
    (when (< x (1- size)) (push (1+ idx) neighbs))
    (when (> y 0) (push (- idx size) neighbs))
    (when (< y (1- size)) (push (+ idx size) neighbs))
    neighbs))

(defun estones--other-colour (col)
  (pcase col
    ('black 'white)
    (_ 'black)))

(defun estones--next-move-colour (prev-move)
  (if prev-move
      (estones--other-colour (estones-move-colour prev-move))
    'black))
    
(defun estones--group (board idx stones liberties)
  "Find the extent of the group on BOARD including the stone at IDX.
STONES and LIBERTIES are used for recursion, so just pass them as nil
when calling this.
Returns (STONES . LIBERTIES), where STONES is a list of all stones in
the group, and LIBERTIES is all adjacent empty points."
  (let* ((grid (estones-board-grid board))
         (colour (aref grid idx)))
    (unless (member idx stones)
      (push idx stones))
    (dolist (neighb-idx (estones-board--neighbours board idx))
      (unless (or
               (member neighb-idx stones)
               (member neighb-idx liberties))
        (let ((neighb (aref grid neighb-idx)))
          (if neighb
              (when (eq neighb colour)
                (let ((rec-pair (estones--group board neighb-idx (cons neighb-idx stones) liberties)))
                  (setq stones (car rec-pair))
                  (setq liberties (cdr rec-pair))))
            (unless (member neighb-idx liberties)
              (push neighb-idx liberties))))))
    (cons stones liberties)))

(defun estones--expand (board idx)
  "Find the extent of the region containing IDX on BOARD, bordered by stones.
Returns (POINTS . SURROUNDING), where POINTS are the points in the
region, and SURROUNDING is a list of (COLOUR . IDX) for the surrounding
stones."
  (let* ((grid (estones-board-grid board))
         (group-value (aref grid idx))
         (points (list idx))
         (surrounding))
    (named-let expand ((from idx))
      (dolist (neighb-idx (estones-board--neighbours board from))
        (let ((neighb (aref grid neighb-idx)))
          (if (eq neighb group-value)
              (unless (member neighb-idx points)
                (push neighb-idx points)
                (expand neighb-idx))
            (cl-pushnew (cons neighb neighb-idx) surrounding :test 'equal)))))
    (cons points surrounding)))

(defun estones--all-regions-of (board type)
  "Return all groups of connected points on BOARD that are all TYPE.
TYPE is either `black', `white', or nil for empty points.  Each group is
as returned from `estones--expand': (POINTS . SURROUNDING)."
  (let ((groups nil)
        (grid (estones-board-grid board)))
    (dotimes (idx (* (estones-board-size board) (estones-board-size board)))
      (unless (cl-some (lambda (grp) (memq idx (car grp))) groups)
        (when (eq type (aref grid idx))
          (push (estones--expand board idx) groups))))
    groups))

(defun estones--play (board colour idx)
  "Play a COLOUR stone on the BOARD at index IDX.
If IDX is nil, pass.
Returns the new move, and also modifies the BOARD's history mainline."
  (let* ((grid (estones-board-grid board))
         (prev-ko (estones-board-ko board))
         (opp (estones--other-colour colour))
         (captured-stones nil)
         (new-ko nil))
    (when idx
      ;; If idx was nil, we don't get here and just pass.
      ;; Initial checks to see if the stone can be legal:
      (when (or (< idx 0) (>= idx (length grid)))
        (user-error "Index out of bounds: %s" idx))
      (when (aref grid idx)
        (user-error "Illegal move: %s point already occupied" idx))
      (when (eql idx prev-ko)
        (user-error "Illegal move: %s recaptures ko point" idx))
      (aset grid idx colour)
      ;; Check if the new stone captures any neighbouring groups:
      (dolist (neighb (estones-board--neighbours board idx))
        (when (eql (aref grid neighb) opp)
          (let ((group (estones--group board neighb nil nil)))
            (unless (cdr group)
              (dolist (taken (car group))
                (aset grid taken nil)
                (push taken captured-stones))))))
      (let ((group (estones--group board idx nil nil)))
        ;; Check if new stone is suicicide:
        (unless (cdr group)
          (aset grid idx nil)
          (user-error "Illegal move: %s is suicide!" idx))
        ;; Check for new ko: (if the new stone is on its own, capturing another, and has
        ;; now only one liberty)
        (when (and (= (length captured-stones) 1)
                   (= (length (car group)) 1)
                   (= (length (cdr group)) 1))
          (setq new-ko (car captured-stones))))
      (if (eq colour 'black)
          (cl-incf (car (estones-board-prisoners board)) (length captured-stones))
        (cl-incf (cdr (estones-board-prisoners board)) (length captured-stones))))
    (setf (estones-board-ko board) new-ko)
    (estones-move--make :colour colour :idx idx)))

(defun estones--new-gametree (size komi)
  "Create a new game tree with board SIZE and KOMI, returning the root node."
  (estones-node--make :board-snapshot (let ((board (estones-board--make :komi komi)))
                                    (estones--setup-board board size))
                      :move-number 0))

(defun estones--play-after-node (node colour idx)
  "Play a move at IDX after NODE, also setting it as the main continuation.
If COLOUR is nil, play stones taking in turns between colours.
If a move at IDX already has been played after NODE, it's not added
again, and the existing continuation is returned.  Otherwise, the new
node is returned."
  (let ((existing (cl-find-if (lambda (child)
                                (let ((m (estones-node-move child)))
                                  (and m (eq (estones-move-idx m) idx))))
                              (estones-node-children node))))
    (if existing
        existing
      (unless colour
        (setq colour (estones--next-move-colour (estones-node-move node))))
      (let* ((board-cpy (estones-board--deep-copy (estones-node-board-snapshot node)))
             (both-passed (and (estones-node-move node)
                               (null (estones-move-idx (estones-node-move node)))
                               (null idx)))
             (new-move (estones--play board-cpy colour idx))
             (new-node (estones-node--make :move new-move
                                           :board-snapshot board-cpy
                                           :parent node
                                           :children nil
                                           :main-move nil
                                           :move-number (1+ (estones-node-move-number node))
                                           :both-passed both-passed)))
        (push new-node (estones-node-children node))
        (setf (estones-node-main-move node) new-node)))))

(defun estones--empty-group-owner (group)
  "Return the colour surrounding GROUP, if it is surrounded by one colour only.
GROUP is a (POINTS . ((COLOUR . IDX) ...)).  Return nil otherwise."
  (let* ((surrounding (cdr group))
         (first-colour (car (car surrounding))))
    (if (cl-every (lambda (surr) (eq (car surr) first-colour)) surrounding)
        first-colour
      nil)))

(defun estones--point-owner (board idx)
  "Return the owner of the empty region around IDX on BOARD.
See `estones--empty-group-owner'."
  (estones--empty-group-owner (estones--expand board idx)))

(defun estones--calculate-territory (board dead-stones)
  "Calculate territory for a go BOARD, which is an `estones-board'.
Returns score as (BLACK . WHITE), giving points for each dead stone.
DEAD-STONES is a list of indices in the board grid which are presumed
dead."
  (let* ((board-nodead (estones-board--deep-copy board))
         (black-territory 0)
         (white-territory 0))
    ;; Remove dead stones from temporary board
    (dolist (dead-idx dead-stones)
      (if (eq 'black (aref (estones-board-grid board-nodead) dead-idx))
          (cl-incf white-territory)
        (cl-incf black-territory))
      (setf (aref (estones-board-grid board-nodead) dead-idx) nil))
    ;; Count aggregate size of fully-owned empty groups
    (dolist (region (estones--all-regions-of board-nodead nil))
      (pcase (estones--empty-group-owner region)
        ('black (cl-incf black-territory (length (car region))))
        ('white (cl-incf white-territory (length (car region))))))
    (cons black-territory white-territory)))

(defun estones--calculate-score (board dead-stones)
  "Calculate total score for a go BOARD.
The stones at the indices in DEAD-STONES are counted as removed."
  (pcase-let ((`(,black-territory . ,white-territory) (estones--calculate-territory board dead-stones))
              (`(,blacks-prisoners . ,whites-prisoners) (estones-board-prisoners board)))
    (cons (+ black-territory blacks-prisoners)
          (+ white-territory whites-prisoners (estones-board-komi board)))))

(provide 'estones-game-logic)

;;; estones-game-logic.el ends here
