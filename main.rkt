#lang racket/base

;; Iago: a Reversi variant with a computer opponent.
;;
;;   racket main.rkt
;;
;; This file is the window: one canvas that shows the game, takes the mouse,
;; and runs the computer's search in a thread of its own so the window stays
;; responsive while it thinks.

(require racket/class
         racket/gui/base
         "rules.rkt"
         "computer.rkt"
         "game.rkt"
         "view.rkt")

(provide open-iago)

(define TICK-MS 100)            ; how often the game checks its clock

(define (now) (current-inexact-milliseconds))


(define iago-canvas%
  (class canvas%
    (init-field game            ; the game on display
                quit)           ; called when Quit is clicked
    (inherit get-client-size get-dc refresh)
    (super-new)

    (define hover #f)           ; index of the button under the mouse

    ;; The computer's search runs in a thread of its own and comes back to
    ;; the window's thread to play its move.
    (define eventspace (current-eventspace))
    (define computer
      (make-computer
       #:spawn (λ (work)
                 (define worker (thread work))
                 (λ () (kill-thread worker)))
       #:post (λ (callback)
                (parameterize ([current-eventspace eventspace])
                  (queue-callback callback)))))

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
      (computer-tick! computer game (λ () (refresh))))

    (define/public (stop-search)
      (computer-stop! computer))))


;; Scale at which the window opens: full size, or as large as fits the screen.
;; On macOS and Windows the screen size already leaves out the menu bar, Dock
;; and task bar, so only the window's own title bar needs room; elsewhere it
;; is the whole monitor, panels included.
(define (initial-scale)
  (define-values (screen-w screen-h) (get-display-size))
  (define spare-h (if (eq? 'unix (system-type)) 140 60))
  (if (and screen-w screen-h)
      (fit-scale (- screen-w 40) (- screen-h spare-h))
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
