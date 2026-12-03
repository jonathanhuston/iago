#lang racket/base

;; The computer's turn: starting a search somewhere off the caller's thread,
;; and playing its move when it comes back, unless the game has moved on in
;; the meantime. How work is run elsewhere and how its result is brought back
;; are procedures given by the caller, so none of this needs a window.

(require racket/vector
         "rules.rkt"
         "search.rkt"
         "game.rkt")

(provide THINK-MS make-computer computer-thinking? computer-tick! computer-stop!)

(define THINK-MS 1000)          ; search budget per computer move

;; spawn   takes a thunk, runs it somewhere else, and returns a thunk that
;;         abandons it
;; post    takes a thunk and runs it later, back on the caller's own thread
;; clock   returns the time in milliseconds
;; job     stands for the search being waited for; #f when there is none
;; cancel  abandons that search
(struct computer (spawn post clock think-ms [job #:mutable] [cancel #:mutable]))

(define (make-computer #:spawn spawn
                       #:post post
                       #:clock [clock current-inexact-milliseconds]
                       #:think-ms [think-ms THINK-MS])
  (computer spawn post clock think-ms #f #f))

(define (computer-thinking? c) (and (computer-job c) #t))


;; Call regularly. Sets the computer thinking when its turn has come and it is
;; not thinking already. `played` is called once its move has been played.
(define (computer-tick! c g played)
  (when (and (not (computer-job c))
             (game-computer-due? g ((computer-clock c))))
    (define job (gensym 'search))
    (define epoch (game-epoch g))
    (define board (vector-copy (game-board g)))     ; the search gets its own copy
    (define player (game-player g))
    (define (finish move)
      ;; a search that was stopped is no longer the job, and its move is dropped
      (when (eq? job (computer-job c))
        (set-computer-job! c #f)
        ;; and so is a move for a position the game has since left
        (when (and move (= epoch (game-epoch g)))
          (game-play! g move ((computer-clock c)))
          (played))))
    (set-computer-job! c job)
    (set-computer-cancel!
     c
     ((computer-spawn c)
      (λ ()
        (define move (choose-move board player (computer-think-ms c)))
        ((computer-post c) (λ () (finish move))))))))


;; Abandon the search under way, if any. Call before changing the game by
;; any means other than the computer's own move.
(define (computer-stop! c)
  (when (computer-job c)
    ((computer-cancel c))
    (set-computer-job! c #f)
    (set-computer-cancel! c #f)))

(module+ test
  (require rackunit)

  ;; A stand-in for threads and the event queue: work and callbacks are kept
  ;; in lists and run when the test says so.
  (struct bench (computer time works posts cancels played) #:mutable)

  (define (make-bench)
    (define b (bench #f 0 '() '() 0 0))
    (set-bench-computer!
     b
     (make-computer
      #:spawn (λ (work)
                (set-bench-works! b (append (bench-works b) (list work)))
                (λ () (set-bench-cancels! b (add1 (bench-cancels b)))))
      #:post (λ (callback) (set-bench-posts! b (append (bench-posts b) (list callback))))
      #:clock (λ () (bench-time b))
      #:think-ms 5))
    b)

  (define (tick! b g)
    (computer-tick! (bench-computer b) g (λ () (set-bench-played! b (add1 (bench-played b))))))

  ;; run everything that was spawned, then everything that was posted back
  (define (run-works! b)
    (define works (bench-works b))
    (set-bench-works! b '())
    (for ([work (in-list works)]) (work)))
  (define (run-posts! b)
    (define posts (bench-posts b))
    (set-bench-posts! b '())
    (for ([post (in-list posts)]) (post)))

  ;; a game in which the computer (Purple) is to move and its delay has passed
  (define (game-with-computer-due b)
    (define g (make-game 0))
    (game-click! g 19 0)
    (set-bench-time! b MOVE-DELAY-MS)
    g)

  (define (stones g) (+ (game-count g WHITE) (game-count g PURPLE)))

  (test-case "nothing starts while a human is to move"
    (define b (make-bench))
    (define g (make-game 0))
    (set-bench-time! b 10000)
    (tick! b g)
    (check-false (computer-thinking? (bench-computer b)))
    (check-equal? (bench-works b) '()))

  (test-case "nothing starts before the move delay is over"
    (define b (make-bench))
    (define g (game-with-computer-due b))
    (set-bench-time! b (sub1 MOVE-DELAY-MS))
    (tick! b g)
    (check-false (computer-thinking? (bench-computer b))))

  (test-case "the computer's move is played when its search comes back"
    (define b (make-bench))
    (define g (game-with-computer-due b))
    (tick! b g)
    (check-true (computer-thinking? (bench-computer b)))
    (check-equal? (stones g) 5 "not played yet")
    (run-works! b)
    (check-equal? (stones g) 5 "the search does not touch the game")
    (check-true (computer-thinking? (bench-computer b)))
    (run-posts! b)
    (check-equal? (stones g) 6)
    (check-equal? (game-player g) WHITE)
    (check-equal? (bench-played b) 1)
    (check-false (computer-thinking? (bench-computer b))))

  (test-case "a second search is not started while one is under way"
    (define b (make-bench))
    (define g (game-with-computer-due b))
    (tick! b g)
    (tick! b g)
    (tick! b g)
    (check-equal? (length (bench-works b)) 1))

  (test-case "a stopped search is cancelled and its move is dropped"
    (define b (make-bench))
    (define g (game-with-computer-due b))
    (tick! b g)
    (run-works! b)                      ; its result is already on its way back
    (computer-stop! (bench-computer b))
    (check-equal? (bench-cancels b) 1)
    (check-false (computer-thinking? (bench-computer b)))
    (game-new! g (bench-time b))
    (run-posts! b)
    (check-equal? (game-board g) (make-initial-board))
    (check-equal? (bench-played b) 0))

  (test-case "stopping when nothing is running does nothing"
    (define b (make-bench))
    (computer-stop! (bench-computer b))
    (check-equal? (bench-cancels b) 0))

  (test-case "a move for a position the game has left is dropped, and the computer is free again"
    ;; the game changes without the search being stopped first
    (define b (make-bench))
    (define g (game-with-computer-due b))
    (tick! b g)
    (game-new! g (bench-time b))
    (run-works! b)
    (run-posts! b)
    (check-equal? (game-board g) (make-initial-board))
    (check-equal? (bench-played b) 0)
    (check-false (computer-thinking? (bench-computer b))))

  (test-case "a late result from a stopped search does not disturb the next one"
    (define b (make-bench))
    (define g (game-with-computer-due b))
    (tick! b g)
    (run-works! b)                      ; first search done, result queued
    (computer-stop! (bench-computer b))
    (tick! b g)                         ; second search starts for the same position
    (check-true (computer-thinking? (bench-computer b)))
    (run-posts! b)                      ; the first search's result arrives late
    (check-equal? (stones g) 5)
    (check-true (computer-thinking? (bench-computer b)) "the second search is still the one awaited")
    (run-works! b)
    (run-posts! b)
    (check-equal? (stones g) 6)
    (check-equal? (bench-played b) 1)))
