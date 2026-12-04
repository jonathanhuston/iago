#lang racket/base

;; The rules of the game: the board, and which stones a move flips.

(provide WHITE PURPLE EMPTY
         make-initial-board opponent
         flips-for valid-moves count-stones
         place! unplace!)

;; A board is a mutable vector of 64 cells, row by row from the top left.
(define WHITE 1)                ; moves first
(define PURPLE 2)
(define EMPTY 3)

(define (make-initial-board)
  (define board (make-vector 64 EMPTY))
  (vector-set! board 27 PURPLE)
  (vector-set! board 28 WHITE)
  (vector-set! board 35 WHITE)
  (vector-set! board 36 PURPLE)
  board)

(define (opponent player) (- 3 player))

(define (walk row col drow dcol)
  (if (and (<= 0 row 7) (<= 0 col 7))
      (cons (+ (* row 8) col) (walk (+ row drow) (+ col dcol) drow dcol))
      '()))

;; RAYS[pos] holds, for each direction, the squares walked outward from pos.
;; Rays shorter than 2 are left out: they can never bracket a stone.
(define RAYS
  (for*/vector #:length 64 ([row (in-range 8)] [col (in-range 8)])
    (for*/list ([drow (in-list '(-1 0 1))]
                [dcol (in-list '(-1 0 1))]
                #:unless (and (zero? drow) (zero? dcol))
                [ray (in-value (walk (+ row drow) (+ col dcol) drow dcol))]
                #:when (and (pair? ray) (pair? (cdr ray))))
      ray)))

;; Stones flipped if player moves to pos, which is assumed to be empty.
;; An empty list means the move is not allowed.
(define (flips-for board player pos)
  (define other (opponent player))
  (for/fold ([flips '()]) ([ray (in-list (vector-ref RAYS pos))])
    ;; run: the opponent's stones passed so far along this ray
    (let loop ([ray ray] [run flips])
      (cond
        [(null? ray) flips]
        [else
         (define cell (vector-ref board (car ray)))
         (cond
           [(eqv? cell other) (loop (cdr ray) (cons (car ray) run))]
           [(eqv? cell player) run]
           [else flips])]))))

(define (valid-moves board player)
  (for/list ([pos (in-range 64)]
             #:when (eqv? EMPTY (vector-ref board pos))
             #:when (pair? (flips-for board player pos)))
    pos))

(define (count-stones board cell)
  (for/sum ([c (in-vector board)]) (if (eqv? c cell) 1 0)))

;; Make a move in place, and take it back again.
(define (place! board player pos flips)
  (vector-set! board pos player)
  (for ([i (in-list flips)]) (vector-set! board i player)))

(define (unplace! board player pos flips)
  (define other (opponent player))
  (vector-set! board pos EMPTY)
  (for ([i (in-list flips)]) (vector-set! board i other)))

(module+ test
  (require rackunit)

  ;; board from eight strings: W White, P Purple, anything else empty
  (define (board-from . rows)
    (for*/vector #:length 64 ([row (in-list rows)] [ch (in-string row)])
      (case ch [(#\W) WHITE] [(#\P) PURPLE] [else EMPTY])))

  (define opening (make-initial-board))

  (test-case "opening position"
    (check-equal? (vector-ref opening 27) PURPLE)
    (check-equal? (vector-ref opening 28) WHITE)
    (check-equal? (vector-ref opening 35) WHITE)
    (check-equal? (vector-ref opening 36) PURPLE)
    (check-equal? (count-stones opening WHITE) 2)
    (check-equal? (count-stones opening PURPLE) 2)
    (check-equal? (count-stones opening EMPTY) 60))

  (test-case "opponent"
    (check-equal? (opponent WHITE) PURPLE)
    (check-equal? (opponent PURPLE) WHITE))

  (test-case "opening moves"
    (check-equal? (valid-moves opening WHITE) '(19 26 37 44))
    (check-equal? (valid-moves opening PURPLE) '(20 29 34 43)))

  (test-case "flips at the opening"
    (check-equal? (flips-for opening WHITE 19) '(27))
    (check-equal? (flips-for opening WHITE 0) '())
    (check-equal? (flips-for opening WHITE 20) '()))

  (test-case "a run that reaches the edge without a closing stone flips nothing"
    (define b (board-from "PPPPPPP."
                          "........"
                          "........"
                          "........"
                          "........"
                          "........"
                          "........"
                          "........"))
    (check-equal? (flips-for b WHITE 7) '()))

  (test-case "a move can bracket in several directions and flip whole runs"
    (define b (board-from "W......."
                          "P......."
                          "P......."
                          ".PPW...."
                          ".P......"
                          "..P....."
                          "........"
                          "........"))
    ;; square 24: up through 16 and 8 to White on 0, right through 25 and 26
    ;; to White on 27; the diagonal 33, 42 ends on empty 51 and flips nothing
    (check-equal? (sort (flips-for b WHITE 24) <) '(8 16 25 26))
    (check-equal? (flips-for b PURPLE 24) '()))

  (test-case "place! and unplace! are inverses"
    (define b (make-initial-board))
    (define flips (flips-for b WHITE 19))
    (place! b WHITE 19 flips)
    (check-equal? (vector-ref b 19) WHITE)
    (check-equal? (vector-ref b 27) WHITE)
    (check-equal? (count-stones b WHITE) 4)
    (check-equal? (count-stones b PURPLE) 1)
    (unplace! b WHITE 19 flips)
    (check-equal? b opening)))
