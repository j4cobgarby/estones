;;; estones-ogs.el --- Play estones games on online-go.com -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Jacob Garby

;; This file is not part of GNU Emacs.

;;; Commentary:

;; Experimental interface for playing games on OGS (https://online-go.com).
;; Adds a section to the estones lobby when loaded.

;; As of now, you can:
;; - Make moves in any game you're in on OGS
;; - See others' moves in realtime

;; However, there are some things that are still TODO:
;; - Logging in requires manually getting the JWT token, which is not fun,
;; - No support for selecting/agreeing dead stones with remote
;; - No support for starting new games

;;; Code:

(require 'seq)
(require 'subr-x)
(require 'websocket)
(require 'estones-game-logic)
(require 'estones-buffer)

(defconst estones-ogs--ws-url "wss://wss.online-go.com"
  "The URL to establish a websocket connection to OGS.")

(defconst estones-ogs--rest-url "https://online-go.com/"
  "The base URL for normal GET requests to OGS.")

(defvar estones-ogs--ws nil
  "Websocket connection to OGS.")

(defvar estones-ogs--ping-timer nil
  "Timer to regularly ping OGS.")

;;; Global vars

(defvar estones-ogs--login-id nil
  "The player id of the user logged in to OGS.")

(defvar estones-ogs--games (make-hash-table)
  "A map from OGS game ids to `estones-game' games.")

(defvar estones-ogs--last-moves (make-hash-table)
  "A map from OGS game ids to the last played `estones-node's in those games.")

(defvar-local estones-ogs--buffer-game-id nil
  "The OGS id of the game shown in this buffer, if it is an OGS game.")

(defvar estones-ogs--active-games (make-hash-table)
  "Info about all games the logged in user is in.
Not just the ones that are connected to right now.  Each key is an ID
which maps to a list of (title, black, white, move-num).")

;;; Websocket helpers

(defun estones-ogs--send-obj (obj)
  (let ((json-string (json-serialize obj)))
    (websocket-send-text estones-ogs--ws json-string)))

(defun estones-ogs--ping ()
  (estones-ogs--send-obj (vector "net/ping" (list :client (floor (* (float-time) 1000))
                                         :drift 0 :latency 0))))

(defun estones-ogs--game-connect (game-id)
  "Connect to an OGS game of id GAME-ID.
Once connected, we receive game updates."
  (estones-ogs--send-obj (vector "game/connect" (list :game_id game-id))))

;;; Websocket callbacks

(defun estones-ogs--on-open (ws)
  (princ (format "Successfully opened socket to %s\n" (websocket-url ws))))

(defun estones-ogs--on-msg (_ws frame)
  (let* ((txt (websocket-frame-text frame))
         (obj (json-parse-string txt))
         (event-name (aref obj 0))
         (data (aref obj 1)))
    ;; (when (and (string-suffix-p "gamedata" event-name) (string-prefix-p "game/" event-name))
    ;;   (princ (format "Game data: %S\n" data))
    ;;   (setq estones-ogs-last-game data))
    (if (numberp event-name)
      ;; Here we have a response to an ID'd req.
        (pcase event-name
          (1337 (setq estones-ogs--login-id (gethash "id" data))))
      (pcase (split-string event-name "/")
        ('("active_game") (estones-ogs--handle-active-game data))
        (`("game" ,id "gamedata")
         (estones-ogs--handle-gamedata (string-to-number id) data))
        (`("game" ,id "move")
         (estones-ogs--handle-move (string-to-number id) data))
        (`("game" ,_id "latency") (ignore))
        (`("game" ,_id "clock") (ignore))
        ('("net" "pong") (ignore))
        ('("active-bots") (ignore))
        (_ (princ (format "Unhandled %s: %S\n" event-name data)))))))

(defun estones-ogs--on-close (ws)
  (princ (format "Websocket closed at %s\n" (websocket-url ws))))

(defun estones-ogs--on-error (_ws which err)
  (princ (format "Websocket error from cbk %s: %s\n" which err)))

(defun estones-ogs--connect (jwt)
  "Connect to OGS, authenticating with the token JWT."
  (interactive "sJWT string: ")
  (when (websocket-openp estones-ogs--ws) (user-error "Already connected to OGS"))
  (setq estones-ogs--ws (websocket-open estones-ogs--ws-url
                               :on-open 'estones-ogs--on-open
                               :on-message 'estones-ogs--on-msg
                               :on-close 'estones-ogs--on-close
                               :on-error 'estones-ogs--on-error))
  (estones-ogs--send-obj (vector "authenticate"
                        (list :jwt jwt)
                        1337))
  (setq estones-ogs--ping-timer (run-with-timer 10 10 'estones-ogs--ping))
  (setq estones-ogs--games (make-hash-table)))

(defun estones-ogs--close-connection ()
  (cancel-timer estones-ogs--ping-timer)
  (websocket-close estones-ogs--ws)
  (setq estones-ogs--active-games (make-hash-table)
        estones-ogs--games (make-hash-table)))

;;; OGS Games, Moves and Boards

(defun estones-ogs--update-buffers-with-id (game-id new-active-node)
  (let ((game (gethash game-id estones-ogs--games)))
    (estones--for-each-buffer
     (when (eq (estones--require-game) game)
       (setq estones--active-node new-active-node)
       (estones-render-current)))))

(defun estones-ogs--handle-active-game (data)
  (puthash (gethash "id" data) data
           estones-ogs--active-games))

(defun estones-ogs--handle-move (game-id data)
  "Handle DATA received by a game/GAME-ID/move message from the server.
Handling this just requires appending the move to the correct game tree."
  ;; Example move data:
  ;; ("game_id" 92668396 "move_number" 2 "move" [15 15 636103 :null #s(hash-table test equal data ("white_clock" #s(hash-table test equal data ("main_time" 604163897))))])
  (let* ((game (or (gethash game-id estones-ogs--games)
                   (puthash game-id (estones-ogs--game-from-gamedata data) estones-ogs--games)))
         (move-number (gethash "move_number" data))
         (move-vec (gethash "move" data))
         (x (aref move-vec 0))
         (y (aref move-vec 1))
         (idx (estones--idx (estones-node-board-snapshot (estones-game-root game))
                           x y))
         (last-move (gethash game-id estones-ogs--last-moves)))
    (princ (format "Got move %d for game %d @ %d, %d"
                   move-number game-id x y))
    (unless (= move-number (1+ (estones-node-move-number last-move)))
      (user-error "Move number mismatch! Maybe a message was missed"))
    (let ((new-node (estones--play-after-node last-move nil idx)))
      (puthash game-id new-node estones-ogs--last-moves)
      (estones-ogs--update-buffers-with-id game-id new-node))))

(defun estones-ogs--handle-gamedata (game-id data)
  "Handle the DATA received by a game/GAME-ID/gamedata message from the server.

Receiving such a message implies that this is an active game.  DATA,
which is expected to represent a GobanEngineConfig as a hashmap, is used
to update the game representation in `estones-ogs--games'.  If no game
exists in `estones-ogs--games' with GAME-ID, it is created anew."
  (let* ((game (or (gethash game-id estones-ogs--games)
                   (puthash game-id (estones-ogs--game-from-gamedata data) estones-ogs--games)))
         (srv-moves (gethash "moves" data))
         (pointer (estones-game-root game)))
    ;; Here we iterate over the list of moves that OGS sees, ensure that those moves exist in our game tree, and also that they are the main line.
    (seq-doseq (raw-move srv-moves)
      (princ (format "Handling move %S\n" raw-move))
      (let* ((x (aref raw-move 0))
             (y (aref raw-move 1))
             (idx (estones--idx (estones-node-board-snapshot pointer) x y))
             (new-node (estones--play-after-node pointer nil idx)))
        (princ (format "Played move at idx %d\n" idx))
        (setq pointer new-node)))
    (estones-ogs--update-buffers-with-id game-id pointer)
    (puthash game-id pointer estones-ogs--last-moves)))

(defun estones-ogs--game-from-gamedata (data)
  "Make a blank `estones-game' with metadata from DATA.
Only the metadata is filled in; the moves from DATA are not played out."
  (estones-game--make
   :root (estones--new-gametree (gethash "width" data)
                               (gethash "komi" data))
   :black-name (gethash "black_player_id" data)
   :white-name (gethash "white_player_id" data)
   :title (gethash "game_name" data)
   :black-is-local (eql estones-ogs--login-id
                        (gethash "black_player_id" data))
   :white-is-local (eql estones-ogs--login-id
                        (gethash "white_player_id" data))
   :has-ended (equal "ended" (gethash "phase" data))))

(defun estones-ogs--game-from-active-game (id data)
  (let ((new-game (estones-game--make
          :root (estones--new-gametree (gethash "width" data)
                                      (or (gethash "komi" data) 6.5))
          :black-name (gethash "username" (gethash "black" data))
          :white-name (gethash "username" (gethash "white" data))
          :title (gethash "name" data)
          :black-is-local (eql estones-ogs--login-id (gethash "id" (gethash "black" data)))
          :white-is-local (eql estones-ogs--login-id (gethash "id" (gethash "white" data)))
          :has-ended (equal "ended" (gethash "phase" data)))))
    (puthash id new-game estones-ogs--games)
    (estones-ogs--game-connect id)
    new-game))

(defun estones-ogs-make-move (idx game-id)
  (let* ((game (gethash game-id estones-ogs--games))
         (node (estones-game--main-leaf game))
         (board (estones-node-board-snapshot node))
         (coords (estones--coords board idx)))
    (unless (estones--local-to-play-p game)
      (user-error "It's not your turn"))
    (princ (format "Playing a move in game %d at %s\n" game-id coords))
    (estones-ogs--send-obj (vector "game/move" (list :game_id game-id :move coords)))))

;;; Buffer/mode related stuff

(defun estones-ogs-game-buffer (id &optional jump-to-end)
  "Open a buffer in which the OGS game with id ID can be played.
If JUMP-TO-END, then the buffer view starts at the end of the game."
  ;; If the game is already in `estones-ogs--games', its state is already loaded, and an estones game buffer can directly be made.
  ;; Otherwise, the game may be in `estones-ogs--active-games' if it's a game that the user is a player in. In such a case, we can for now at least create an empty game with the correct metadata (such as board size), and send a `game/connect' to OGS to populate the game with the real moves.
  ;; Otherwise, it may be a real OGS game which the user is not actually in. That's still fine to join as a spectator. In this case, though, we don't yet have any metadata about it, so the best we can do is make a properly blank game, and guess the board size as 19x19.
  (let* ((connected-game (gethash id estones-ogs--games))
         (active-game-info (gethash id estones-ogs--active-games))
         (game (or connected-game
                   (estones-ogs--game-from-active-game id active-game-info)
                   (user-error "Cannot spectate non-active games for now"))))
    (with-current-buffer (estones-game-buffer game jump-to-end)
      (setq estones-ogs--buffer-game-id id)
      (setq estones--make-move-lambda (lambda (idx)
                                        (estones-ogs-make-move idx id))))))

(defun estones-lobby--ogs-links ()
  (if (websocket-openp estones-ogs--ws)
      (progn
        (estones-lobby--list-link "(Log out)"
                                  (lambda () (estones-ogs--close-connection)))
        (estones-lobby--list-link "Auto-matchmaking"
                                  (lambda () (princ "Not implemented")))
        (dolist (game-id (hash-table-keys estones-ogs--active-games))
          (let ((game-list-info (gethash game-id estones-ogs--active-games)))
            (estones-lobby--list-link (gethash "name" game-list-info)
                                      (lambda () (estones-ogs-game-buffer game-id t))
                                      (format "move %d\t%s VS %s"
                                              (gethash "move_number" game-list-info)
                                              (gethash "username" (gethash "black" game-list-info))
                                              (gethash "username" (gethash "white" game-list-info)))))))
    (estones-lobby--list-link "Log in"
                              (lambda () (call-interactively #'estones-ogs--connect)))))
(add-to-list 'estones-lobby-functions
             (cons "OGS Games" #'estones-lobby--ogs-links) t)

(provide 'estones-ogs)

;;; estones-ogs.el ends here
