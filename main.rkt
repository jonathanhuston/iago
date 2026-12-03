#lang racket/base

;; Iago: Othello with a computer opponent.
;;
;;   racket main.rkt
;;
;; This file is the window: one canvas that shows the game, takes the mouse,
;; and runs the computer's search in a thread of its own so the window stays
;; responsive while it thinks.

(require racket/class
         racket/gui/base
         racket/vector
         "rules.rkt"
         "search.rkt"
         "game.rkt"
         "view.rkt")

(provide open-iago)

(define THINK-MS 1000)          ; search budget per computer move
(define TICK-MS 100)            ; how often the game checks its clock

(define (now) (current-inexact-milliseconds))


(define iago-canvas%
  (class canvas%
    (init-field game            ; the game on display
                quit)           ; called when Quit is clicked
    (inherit get-client-size get-dc refresh)
    (super-new [style '(no-autoclear)])

    (define hover #f)           ; index of the button under the mouse
    (define searcher #f)        ; the thread choosing the computer's move

    (define/public (get-game) game)

    (define/override (on-paint)
      (define-values (w h) (get-client-size))
      (paint (get-dc) game w h hover))

    (define/override (on-event event)
      (define-values (w h) (get-client-size))
      (define hit
        (and (not (send event leaving?))
             (hit-test (send event get-x) (send event get-y) w h)))
      (define button (and hit (eq? 'button (car hit)) (cdr hit)))
      (unless (eqv? button hover)
        (set! hover button)
        (refresh))
      (when (and hit (send event button-down? 'left))
        (cond
          [button
           (case button
             [(0) (toggle-kind WHITE)]
             [(1) (toggle-kind PURPLE)]
             [(2) (new-game)]
             [(3) (quit)])]
          [(game-click! game (cdr hit) (now)) (refresh)])))

    (define (toggle-kind who)
      (stop-search)
      (game-toggle-kind! game who (now))
      (refresh))

    (define (new-game)
      (stop-search)
      (game-new! game (now))
      (refresh))

    ;; Called by the timer: clears an expired pass notice and sets the
    ;; computer thinking when its turn has come.
    (define/public (tick)
      (when (game-tick! game (now)) (refresh))
      (when (and (not searcher) (game-computer-due? game (now)))
        (start-search)))

    (define (start-search)
      (define epoch (game-epoch game))
      (define board (vector-copy (game-board game)))
      (define player (game-player game))
      (define eventspace (current-eventspace))
      (set! searcher
            (thread
             (λ ()
               (define move (choose-move board player THINK-MS))
               ;; back to the window's own thread to play the move
               (parameterize ([current-eventspace eventspace])
                 (queue-callback (λ () (finish-search epoch move))))))))

    ;; The game may have moved on while the search ran (a new game, a side
    ;; switched to human); the epoch tells, and such a move is dropped.
    (define (finish-search epoch move)
      (when (= epoch (game-epoch game))
        (set! searcher #f)
        (when move (game-play! game move (now)))
        (refresh)))

    (define/public (stop-search)
      (when searcher
        (kill-thread searcher)
        (set! searcher #f)))))


;; Largest scale, at most 1, at which the window fits the screen with room
;; left for title bar, menu bar and task bar.
(define (initial-scale)
  (define-values (screen-w screen-h) (get-display-size))
  (if (and screen-w screen-h)
      (min 1 (/ (- screen-w 40) DESIGN-W) (/ (- screen-h 140) DESIGN-H))
      1))


;; Opens the game window and returns its frame.
(define (open-iago)
  (define (shut-down)
    (send timer stop)
    (send canvas stop-search))

  (define frame
    (new (class frame%
           (super-new)
           (define/augment (on-close) (shut-down)))
         [label "Iago"]))

  (define scale (initial-scale))
  (define canvas
    (new iago-canvas%
         [parent frame]
         [game (make-game (now))]
         [quit (λ () (shut-down) (send frame show #f))]
         [min-width (inexact->exact (round (* scale DESIGN-W)))]
         [min-height (inexact->exact (round (* scale DESIGN-H)))]))
  (send canvas set-canvas-background (make-color 0 0 0))

  (define timer
    (new timer%
         [notify-callback (λ () (send canvas tick))]
         [interval TICK-MS]))

  ;; the window opens at its natural size but may be made smaller afterwards
  (send frame reflow-container)
  (send canvas min-width (quotient DESIGN-W 3))
  (send canvas min-height (quotient DESIGN-H 3))

  (send frame center 'both)
  (send frame show #t)
  frame)


(module+ main
  (void (open-iago)))

;; nothing to test here without a display; keeps `raco test` from opening one
(module test racket/base)
