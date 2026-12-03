#lang racket/base

;; A game in progress: whose turn it is, who plays each side, and what the
;; status line says. No window and no clock of its own: callers pass the
;; current time in milliseconds.

(require "rules.rkt")

(provide MOVE-DELAY-MS PASS-DELAY-MS
         make-game game?
         game-board game-player game-phase game-status-text game-status-who game-epoch
         game-kind game-count
         game-new! game-toggle-kind! game-click! game-play! game-tick!
         game-computer-due?)

(define MOVE-DELAY-MS 800)      ; pause before a computer move, so moves can be followed
(define PASS-DELAY-MS 2000)     ; how long a forced-pass notice stays up

(define PLAYER-NAME (vector #f "White" "Purple"))

;; phase      'playing, 'notice (a forced-pass notice is on display) or 'over
;; status-who the player the status line is about, or #f for a tie
;; resume-at  nothing happens by itself before this time
;; epoch      goes up whenever a search that is under way would be out of date
(struct game (board player kinds phase status-text status-who resume-at epoch)
  #:mutable)

(define (make-game now)
  (define g (game #f WHITE (vector #f 'human 'computer) 'playing "" WHITE 0 0))
  (game-new! g now)
  g)

(define (game-kind g who) (vector-ref (game-kinds g) who))
(define (game-count g who) (count-stones (game-board g) who))

(define (computer? g who) (eq? 'computer (game-kind g who)))

(define (bump-epoch! g) (set-game-epoch! g (add1 (game-epoch g))))


;; Say whose turn it is, and start the pause before a computer move.
(define (announce! g now)
  (define player (game-player g))
  (set-game-phase! g 'playing)
  (set-game-status-who! g player)
  (set-game-status-text! g (string-append (vector-ref PLAYER-NAME player)
                                          (if (computer? g player) " is thinking..." "'s turn")))
  (set-game-resume-at! g (+ now MOVE-DELAY-MS)))


(define (end-game! g)
  (define white (game-count g WHITE))
  (define purple (game-count g PURPLE))
  (set-game-phase! g 'over)
  (cond
    [(> white purple)
     (set-game-status-who! g WHITE)
     (set-game-status-text! g (format "White wins ~a to ~a" white purple))]
    [(> purple white)
     (set-game-status-who! g PURPLE)
     (set-game-status-text! g (format "Purple wins ~a to ~a" purple white))]
    [else
     (set-game-status-who! g #f)
     (set-game-status-text! g (format "It's a tie, ~a all" white))]))


;; After a move: hand the turn over, announce a forced pass, or end the game.
(define (advance! g now)
  (define player (game-player g))
  (define other (opponent player))
  (cond
    [(pair? (valid-moves (game-board g) other))
     (set-game-player! g other)
     (announce! g now)]
    [(pair? (valid-moves (game-board g) player))
     (set-game-phase! g 'notice)
     (set-game-status-who! g other)
     (set-game-status-text! g (string-append (vector-ref PLAYER-NAME other)
                                             " has no move and must pass"))
     (set-game-resume-at! g (+ now PASS-DELAY-MS))]
    [else (end-game! g)]))


;; The current player moves to pos, which must be a valid move.
(define (game-play! g pos now)
  (define board (game-board g))
  (define player (game-player g))
  (place! board player pos (flips-for board player pos))
  (bump-epoch! g)
  (advance! g now))


;; A human asks to move to pos. Returns whether the move was played.
(define (game-click! g pos now)
  (define board (game-board g))
  (define player (game-player g))
  (cond
    [(and (eq? 'playing (game-phase g))
          (not (computer? g player))
          (eqv? EMPTY (vector-ref board pos))
          (pair? (flips-for board player pos)))
     (game-play! g pos now)
     #t]
    [else #f]))


;; Clears a pass notice that has been up long enough. Returns whether it did.
(define (game-tick! g now)
  (cond
    [(and (eq? 'notice (game-phase g)) (>= now (game-resume-at g)))
     (announce! g now)
     #t]
    [else #f]))


(define (game-computer-due? g now)
  (and (eq? 'playing (game-phase g))
       (computer? g (game-player g))
       (>= now (game-resume-at g))))


(define (game-new! g now)
  (set-game-board! g (make-initial-board))
  (set-game-player! g WHITE)
  (bump-epoch! g)
  (announce! g now))


(define (game-toggle-kind! g who now)
  (vector-set! (game-kinds g) who (if (computer? g who) 'human 'computer))
  (bump-epoch! g)
  (when (eq? 'playing (game-phase g)) (announce! g now)))

(module+ test
  (require rackunit racket/vector)

  (define (board-from . rows)
    (for*/vector #:length 64 ([row (in-list rows)] [ch (in-string row)])
      (case ch [(#\W) WHITE] [(#\P) PURPLE] [else EMPTY])))

  (define blank "........")

  ;; a game of two humans set up on the given position
  (define (game-at board player)
    (define g (make-game 0))
    (game-toggle-kind! g PURPLE 0)
    (set-game-board! g board)
    (set-game-player! g player)
    g)

  (test-case "a new game"
    (define g (make-game 0))
    (check-equal? (game-board g) (make-initial-board))
    (check-equal? (game-player g) WHITE)
    (check-equal? (game-phase g) 'playing)
    (check-equal? (game-kind g WHITE) 'human)
    (check-equal? (game-kind g PURPLE) 'computer)
    (check-equal? (game-count g WHITE) 2)
    (check-equal? (game-count g PURPLE) 2)
    (check-equal? (game-status-text g) "White's turn")
    (check-equal? (game-status-who g) WHITE))

  (test-case "a valid click plays the move and hands the turn over"
    (define g (make-game 0))
    (define epoch (game-epoch g))
    (check-true (game-click! g 19 1000))
    (check-equal? (vector-ref (game-board g) 19) WHITE)
    (check-equal? (vector-ref (game-board g) 27) WHITE)
    (check-equal? (game-count g WHITE) 4)
    (check-equal? (game-count g PURPLE) 1)
    (check-equal? (game-player g) PURPLE)
    (check-equal? (game-status-text g) "Purple is thinking...")
    (check-equal? (game-status-who g) PURPLE)
    (check-true (> (game-epoch g) epoch)))

  (test-case "clicks that are not moves change nothing"
    (define g (make-game 0))
    (define epoch (game-epoch g))
    (check-false (game-click! g 27 1000) "occupied square")
    (check-false (game-click! g 0 1000) "flips nothing")
    (check-equal? (game-board g) (make-initial-board))
    (check-equal? (game-epoch g) epoch)
    (game-click! g 19 1000)
    (define after (vector-copy (game-board g)))
    (check-false (game-click! g 18 2000) "the computer's turn")
    (check-equal? (game-board g) after))

  (test-case "the computer is due only after the move delay"
    (define g (make-game 0))
    (check-false (game-computer-due? g 5000) "a human is to move")
    (game-click! g 19 1000)
    (check-false (game-computer-due? g 1799))
    (check-true (game-computer-due? g 1800)))

  (test-case "a forced pass is announced, then the same player moves again"
    (define g (game-at (board-from "WP......" blank blank blank blank blank blank "WP......")
                       WHITE))
    (check-true (game-click! g 2 1000))
    (check-equal? (game-phase g) 'notice)
    (check-equal? (game-status-text g) "Purple has no move and must pass")
    (check-equal? (game-status-who g) PURPLE)
    (check-equal? (game-player g) WHITE)
    (check-false (game-click! g 58 1500) "no moves while the notice is up")
    (check-false (game-tick! g 2999))
    (check-equal? (game-phase g) 'notice)
    (check-true (game-tick! g 3000))
    (check-equal? (game-phase g) 'playing)
    (check-equal? (game-status-text g) "White's turn")
    (check-false (game-tick! g 9000) "nothing left to clear")
    (check-true (game-click! g 58 9000))
    (check-equal? (game-phase g) 'over)
    (check-equal? (game-status-text g) "White wins 6 to 0")
    (check-equal? (game-status-who g) WHITE))

  (test-case "the game ends at once when neither side can move"
    (define g (game-at (board-from "PW......" blank blank blank blank blank blank blank)
                       PURPLE))
    (check-true (game-click! g 2 1000))
    (check-equal? (game-phase g) 'over)
    (check-equal? (game-status-text g) "Purple wins 3 to 0")
    (check-equal? (game-status-who g) PURPLE)
    (check-false (game-click! g 3 2000) "no moves after the end")
    (check-false (game-computer-due? g 9000))
    (check-false (game-tick! g 9000)))

  (test-case "equal counts are a tie"
    (define g (game-at (board-from "WP......" blank blank blank "....P..." blank ".P....P." blank)
                       WHITE))
    (game-click! g 2 1000)
    (check-equal? (game-phase g) 'over)
    (check-equal? (game-status-text g) "It's a tie, 3 all")
    (check-false (game-status-who g)))

  (test-case "toggling a side changes its kind, the wording and the epoch"
    (define g (make-game 0))
    (define epoch (game-epoch g))
    (game-toggle-kind! g WHITE 1000)
    (check-equal? (game-kind g WHITE) 'computer)
    (check-equal? (game-status-text g) "White is thinking...")
    (check-true (> (game-epoch g) epoch))
    (check-false (game-computer-due? g 1799) "the delay starts again")
    (check-true (game-computer-due? g 1800))
    (game-toggle-kind! g WHITE 2000)
    (check-equal? (game-kind g WHITE) 'human)
    (check-equal? (game-status-text g) "White's turn"))

  (test-case "toggling during a pass notice leaves the notice up"
    (define g (game-at (board-from "WP......" blank blank blank blank blank blank "WP......")
                       WHITE))
    (game-click! g 2 1000)
    (game-toggle-kind! g WHITE 1500)
    (check-equal? (game-kind g WHITE) 'computer)
    (check-equal? (game-phase g) 'notice)
    (check-equal? (game-status-text g) "Purple has no move and must pass")
    (check-true (game-tick! g 3000))
    (check-equal? (game-status-text g) "White is thinking..."))

  (test-case "a new game resets the position but keeps who plays what"
    (define g (make-game 0))
    (game-toggle-kind! g WHITE 0)
    (game-play! g 19 1000)
    (define epoch (game-epoch g))
    (game-new! g 2000)
    (check-equal? (game-board g) (make-initial-board))
    (check-equal? (game-player g) WHITE)
    (check-equal? (game-phase g) 'playing)
    (check-equal? (game-kind g WHITE) 'computer)
    (check-equal? (game-status-text g) "White is thinking...")
    (check-true (> (game-epoch g) epoch)))

  (test-case "a whole game reaches its end"
    (define g (make-game 0))
    (let loop ([now 0] [steps 0])
      (case (if (< steps 200) (game-phase g) 'stuck)
        [(notice) (game-tick! g now) (loop (+ now 5000) (add1 steps))]
        [(playing)
         (game-play! g (car (valid-moves (game-board g) (game-player g))) now)
         (loop (+ now 5000) (add1 steps))]
        [else (void)]))
    (check-equal? (game-phase g) 'over)
    (check-equal? (valid-moves (game-board g) WHITE) '())
    (check-equal? (valid-moves (game-board g) PURPLE) '())
    (check-true (regexp-match? #rx"wins|tie" (game-status-text g)))))
