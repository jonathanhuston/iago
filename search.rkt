#lang racket/base

;; The computer player: negamax with alpha-beta, deepened one ply at a time
;; until the time budget runs out.

(require racket/list
         racket/vector
         "rules.rkt")

(provide search choose-move WIN-SCALE)

(define INF 1000000)
(define WIN-SCALE 1000)         ; a decided game always outweighs any positional score

(define WEIGHTS
  (vector 100 -20  10   5   5  10 -20 100
          -20 -50  -2  -2  -2  -2 -50 -20
           10  -2   3   1   1   3  -2  10
            5  -2   1   0   0   1  -2   5
            5  -2   1   0   0   1  -2   5
           10  -2   3   1   1   3  -2  10
          -20 -50  -2  -2  -2  -2 -50 -20
          100 -20  10   5   5  10 -20 100))
(define ONES (make-vector 64 1))

;; squares in the order the search tries them: best-looking first, for earlier cutoffs
(define ORDER (sort (range 64) > #:key (λ (pos) (vector-ref WEIGHTS pos))))

(define ENDGAME-EMPTIES 12)     ; from here on, judge positions by stone count alone

(define CLOCK-MASK 1023)        ; the clock is read once every 1024 positions


;; Score of board for player: the weights of player's squares minus the other's.
(define (evaluate board player weights)
  (for/fold ([score 0]) ([cell (in-vector board)] [weight (in-vector weights)])
    (cond
      [(eqv? cell EMPTY) score]
      [(eqv? cell player) (+ score weight)]
      [else (- score weight)])))

(define (final-score board player)
  (* WIN-SCALE (- (count-stones board player) (count-stones board (opponent player)))))


;; Best move found for player within think-ms milliseconds, with its score and
;; the depth the search completed. The move is #f when there is none. When
;; there is exactly one it comes back unsearched, with score #f and depth 0.
(define (search board player think-ms #:max-depth [max-depth #f] #:shuffle? [shuffle? #t])
  (define moves (valid-moves board player))
  (cond
    [(null? moves) (values #f #f 0)]
    [(null? (cdr moves)) (values (car moves) #f 0)]
    [else (deepen board player think-ms max-depth
                  ;; shuffled, so equal moves vary from game to game
                  (if shuffle? (shuffle moves) moves))]))

(define (choose-move board player think-ms)
  (define-values (move score depth) (search board player think-ms))
  move)


(define (deepen board player think-ms max-depth root-moves)
  (define work (vector-copy board))     ; moves are played and taken back on this copy
  (define empties (count-stones board EMPTY))
  (define weights (if (<= empties ENDGAME-EMPTIES) ONES WEIGHTS))
  (define deadline (+ (current-inexact-milliseconds) think-ms))
  (define positions 0)

  (define best (car root-moves))
  (define best-score #f)
  (define completed 0)

  (let/ec out-of-time

    ;; score of the work board from player's point of view
    (define (negamax player depth empties alpha beta passed?)
      (set! positions (add1 positions))
      (when (and (zero? (bitwise-and positions CLOCK-MASK))
                 (> (current-inexact-milliseconds) deadline))
        (out-of-time (void)))
      (cond
        [(zero? empties) (final-score work player)]
        [(zero? depth) (evaluate work player weights)]
        [else
         (define other (opponent player))
         (let loop ([order ORDER] [alpha alpha] [best (- INF)] [moved? #f])
           (cond
             [(pair? order)
              (define pos (car order))
              (define flips
                (if (eqv? EMPTY (vector-ref work pos)) (flips-for work player pos) '()))
              (cond
                [(null? flips) (loop (cdr order) alpha best moved?)]
                [else
                 (place! work player pos flips)
                 (define score
                   (- (negamax other (sub1 depth) (sub1 empties) (- beta) (- alpha) #f)))
                 (unplace! work player pos flips)
                 (define best* (max best score))
                 (define alpha* (max alpha best*))
                 (if (>= alpha* beta)
                     best*
                     (loop (cdr order) alpha* best* #t))])]
             [moved? best]
             ;; neither side can move: the game is over
             [passed? (final-score work player)]
             [else (- (negamax other depth empties (- beta) (- alpha) #t))]))]))

    (define other (opponent player))
    (for/fold ([moves root-moves])
              ([depth (in-range 1 (add1 (if max-depth (min max-depth empties) empties)))])
      (define-values (alpha candidate)
        (for/fold ([alpha (- INF)] [candidate #f]) ([pos (in-list moves)])
          (define flips (flips-for work player pos))
          (place! work player pos flips)
          (define score
            (- (negamax other (sub1 depth) (sub1 empties) (- INF) (- alpha) #f)))
          (unplace! work player pos flips)
          (if (> score alpha)
              (values score pos)
              (values alpha candidate))))
      (set! best candidate)
      (set! best-score alpha)
      (set! completed depth)
      ;; search the best move first next time round
      (cons candidate (remv candidate moves))))

  (values best best-score completed))

(module+ test
  (require rackunit racket/vector)

  (define (board-from . rows)
    (for*/vector #:length 64 ([row (in-list rows)] [ch (in-string row)])
      (case ch [(#\W) WHITE] [(#\P) PURPLE] [else EMPTY])))

  (define blank "........")

  (test-case "no legal move gives #f"
    (define b (board-from "WW......" blank blank blank blank blank blank blank))
    (check-false (choose-move b WHITE 50))
    (check-false (choose-move b PURPLE 50)))

  (test-case "the only legal move is returned"
    (define b (board-from "WP......" blank blank blank blank blank blank blank))
    (check-equal? (choose-move b WHITE 50) 2))

  (test-case "an opening move is legal and the board is left alone"
    (define b (make-initial-board))
    (define move (choose-move b WHITE 50))
    (check-not-false (memv move '(19 26 37 44)))
    (check-equal? b (make-initial-board)))

  (test-case "a short budget is respected"
    (define b (make-initial-board))
    (define start (current-inexact-milliseconds))
    (define-values (move score depth) (search b PURPLE 50))
    (check-true (< (- (current-inexact-milliseconds) start) 250))
    (check-not-false (memv move '(20 29 34 43)))
    (check-true (>= depth 1)))

  (test-case "max-depth stops the deepening"
    (define-values (move score depth) (search (make-initial-board) WHITE 60000 #:max-depth 3))
    (check-equal? depth 3))

  ;; --- the search against a plain exhaustive minimax, on late positions ---

  ;; final stone difference for player with best play on both sides
  (define (exhaustive board player passed?)
    (define other (opponent player))
    (define moves (valid-moves board player))
    (cond
      [(pair? moves)
       (for/fold ([best -100]) ([pos (in-list moves)])
         (define flips (flips-for board player pos))
         (place! board player pos flips)
         (define score (- (exhaustive board other #f)))
         (unplace! board player pos flips)
         (max best score))]
      [passed? (- (count-stones board player) (count-stones board other))]
      [else (- (exhaustive board other #t))]))

  ;; a random game played until `empties` squares are left; the board and the
  ;; player to move, or #f if the game ended early or the mover has no choice
  (define (random-late-position empties)
    (define board (make-initial-board))
    (let loop ([player WHITE] [passed? #f])
      (define moves (valid-moves board player))
      (cond
        [(= empties (count-stones board EMPTY))
         (and (pair? moves) (pair? (cdr moves)) (cons board player))]
        [(pair? moves)
         (define pos (list-ref moves (random (length moves))))
         (place! board player pos (flips-for board player pos))
         (loop (opponent player) #f)]
        [passed? #f]
        [else (loop (opponent player) #t)])))

  (test-case "with time to finish, the search finds the exact result"
    (random-seed 20261203)
    (define checked
      (for/sum ([_ (in-range 60)])
        (define position (random-late-position 7))
        (cond
          [position
           (define board (car position))
           (define player (cdr position))
           (define-values (move score depth) (search board player 60000))
           (define expected (exhaustive (vector-copy board) player #f))
           (check-equal? depth 7)
           (check-equal? score (* WIN-SCALE expected))
           ;; the move itself must lead to that result
           (define after (vector-copy board))
           (place! after player move (flips-for after player move))
           (check-equal? (- (exhaustive after (opponent player) #f)) expected)
           1]
          [else 0])))
    (check-true (>= checked 20) (format "only ~a positions checked" checked)))

  ;; --- the evaluation, which the exact endgame test never reaches ---

  (test-case "a corner is taken when it is on offer"
    ;; White can take the corner or play one of the four opening moves
    (for ([corner (in-list '(0 7 56 63))]
          [purple (in-list '(1 6 57 62))]
          [white (in-list '(2 5 58 61))])
      (define b (make-initial-board))
      (vector-set! b purple PURPLE)
      (vector-set! b white WHITE)
      (define-values (move score depth) (search b WHITE 60000 #:max-depth 1 #:shuffle? #f))
      (check-equal? move corner)))

  ;; depth-limited minimax without pruning, judging leaves by `weights`
  (define (plain board player depth empties weights passed?)
    (define other (opponent player))
    (define (final) (* WIN-SCALE (- (count-stones board player) (count-stones board other))))
    (define moves (valid-moves board player))
    (cond
      [(zero? empties) (final)]
      [(zero? depth) (evaluate board player weights)]
      [(pair? moves)
       (for/fold ([best -1000000]) ([pos (in-list moves)])
         (define flips (flips-for board player pos))
         (place! board player pos flips)
         (define score (- (plain board other (sub1 depth) (sub1 empties) weights #f)))
         (unplace! board player pos flips)
         (max best score))]
      [passed? (final)]
      [else (- (plain board other depth empties weights #t))]))

  ;; `search` to a fixed depth must agree with `plain` on random positions
  (define (check-against-plain empties depth weights)
    (define checked
      (for/sum ([_ (in-range 40)])
        (define position (random-late-position empties))
        (cond
          [position
           (define board (car position))
           (define player (cdr position))
           (define-values (move score reached)
             (search board player 60000 #:max-depth depth #:shuffle? #f))
           (check-equal? reached depth)
           (check-equal? score (plain (vector-copy board) player depth empties weights #f))
           1]
          [else 0])))
    (check-true (>= checked 20) (format "only ~a positions checked" checked)))

  (test-case "in the middle game, positions are judged by the square weights"
    (random-seed 1)
    (check-against-plain 30 3 WEIGHTS)
    (check-against-plain 13 2 WEIGHTS))

  (test-case "from twelve empty squares down, positions are judged by stone count"
    (random-seed 2)
    (check-against-plain 12 2 ONES)
    (check-against-plain 9 3 ONES))

  (test-case "the weights favour corners and shun the squares beside them"
    (check-equal? (for/list ([pos (in-list '(0 7 56 63))]) (vector-ref WEIGHTS pos))
                  '(100 100 100 100))
    (check-equal? (for/list ([pos (in-list '(9 14 49 54))]) (vector-ref WEIGHTS pos))
                  '(-50 -50 -50 -50))
    (check-equal? (evaluate (make-initial-board) WHITE WEIGHTS) 0)
    (define b (make-initial-board))
    (vector-set! b 0 WHITE)
    (check-equal? (evaluate b WHITE WEIGHTS) 100)
    (check-equal? (evaluate b PURPLE WEIGHTS) -100)))
