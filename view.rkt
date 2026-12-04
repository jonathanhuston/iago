#lang racket/base

;; What the window looks like. Everything is drawn here, buttons included, so
;; the game looks the same on every system. The layout is laid out in design
;; units for a DESIGN-W by DESIGN-H area and scaled to whatever area it gets.

(require racket/class
         racket/draw
         "rules.rkt"
         "game.rkt")

(provide DESIGN-W DESIGN-H fit-scale paint hit-test render-bitmap)

;; ---- colours ----

(define BG-COLOR           (make-color 0 0 0))
(define SQUARE-COLOR       (make-color 38 38 38))
(define BUTTON-COLOR       (make-color 60 60 60))
(define BUTTON-HOVER-COLOR (make-color 84 84 84))
(define TEXT-COLOR         (make-color 230 230 230))
(define WHITE-COLOR        (make-color 240 240 240))
(define PURPLE-COLOR       (make-color 162 123 255))

(define (player-color who)
  (cond [(eqv? who WHITE) WHITE-COLOR]
        [(eqv? who PURPLE) PURPLE-COLOR]
        [else TEXT-COLOR]))

;; ---- layout, in design units ----

(define SQUARE 76)
(define GAP 2)
(define PITCH (+ SQUARE GAP))
(define BOARD (+ (* 8 SQUARE) (* 7 GAP)))       ; 622
(define STONE-RADIUS 30)

(define LEFT 16)
(define STATUS-Y 12)
(define STATUS-H 34)
(define COUNTS-Y 54)
(define COUNTS-H 24)
(define COUNTS-SPACE 20)                        ; between the two counts
(define BOARD-Y 86)
(define BUTTON-Y (+ BOARD-Y BOARD 10))          ; 718
(define BUTTON-W 148)
(define BUTTON-H 36)
(define BUTTON-PITCH (+ BUTTON-W 10))
(define BUTTON-PADDING 16)                      ; kept clear around a button's label, in all

(define DESIGN-W (+ LEFT BOARD LEFT))           ; 654
(define DESIGN-H (+ BUTTON-Y BUTTON-H 12))      ; 766

(define (bold-font pixels)
  (make-font #:size pixels #:size-in-pixels? #t #:family 'swiss #:weight 'bold))

(define STATUS-FONT (bold-font 22))
(define COUNTS-FONT (bold-font 17))
(define BUTTON-FONT (bold-font 15))


;; Largest scale, at most 1, at which the design fits a w by h area.
(define (fit-scale w h)
  (min 1 (/ w DESIGN-W) (/ h DESIGN-H)))


;; How the design area sits in a w by h area: scale, and offset of its corner.
(define (placement w h)
  (define scale (min (/ w DESIGN-W) (/ h DESIGN-H)))
  (values scale
          (/ (- w (* scale DESIGN-W)) 2)
          (/ (- h (* scale DESIGN-H)) 2)))


;; Which cell of a strip of cells, each `size` long and `pitch` apart, holds
;; offset v; #f if v is in a gap or outside the `count` cells.
(define (cell-at v size pitch count)
  (and (>= v 0)
       (let ([index (floor (/ v pitch))])
         (and (< index count)
              (< (- v (* index pitch)) size)
              index))))


;; What is at point (x, y) of a w by h area:
;; (square . pos), (button . index) or #f.
(define (hit-test x y w h)
  (and (positive? w) (positive? h)
       (let-values ([(scale left top) (placement w h)])
         (define dx (- (/ (- x left) scale) LEFT))
         (define dy (/ (- y top) scale))
         (cond
           [(cell-at (- dy BOARD-Y) SQUARE PITCH 8)
            => (λ (row)
                 (define col (cell-at dx SQUARE PITCH 8))
                 (and col (cons 'square (+ (* 8 row) col))))]
           [(cell-at (- dy BUTTON-Y) BUTTON-H BUTTON-H 1)
            (define index (cell-at dx BUTTON-W BUTTON-PITCH 4))
            (and index (cons 'button index))]
           [else #f]))))


;; ---- painting ----

(define NO-PEN (make-pen #:style 'transparent))

(define (fill-with dc color)
  (send dc set-pen NO-PEN)
  (send dc set-brush (make-brush #:color color)))

;; `font`, or the largest smaller version of it in which text is no wider
;; than max-w. System fonts differ in width, so no label is trusted to fit.
(define (fit-font dc text font max-w)
  (define-values (tw _th _descent _extra) (send dc get-text-extent text font #t))
  (define pixels (send font get-point-size))
  (if (or (<= tw max-w) (<= pixels 6))
      font
      (fit-font dc text (bold-font (sub1 pixels)) max-w)))

;; Text centred top to bottom in a strip at y, h high, and no wider than
;; max-w. `align` places it against x: 'left starts there, 'right ends there,
;; 'center straddles it.
(define (draw-label dc text wanted-font color x y h max-w align)
  (define font (fit-font dc text wanted-font max-w))
  (send dc set-font font)
  (send dc set-text-foreground color)
  (define-values (tw th _descent _extra) (send dc get-text-extent text font #t))
  (send dc draw-text text
        (case align
          [(left) x]
          [(right) (- x tw)]
          [else (- x (/ tw 2))])
        (+ y (/ (- h th) 2))
        #t))

;; A stone's colours from where the light falls on it out to its far rim.
(define WHITE-SHADES
  (list (make-color 255 255 255) WHITE-COLOR (make-color 150 150 160)))
(define PURPLE-SHADES
  (list (make-color 214 194 255) PURPLE-COLOR (make-color 84 56 160)))

(define SHADOW-DARK (make-color 0 0 0 0.6))
(define SHADOW-CLEAR (make-color 0 0 0 0))

(define (fill-circle dc cx cy r gradient)
  (send dc set-pen NO-PEN)
  (send dc set-brush (new brush% [gradient gradient]))
  (send dc draw-ellipse (- cx r) (- cy r) (* 2 r) (* 2 r)))

;; A stone centred on (cx, cy), lit from the upper left: a soft shadow on the
;; square below it, then the stone itself, shaded from the lit spot outward.
(define (draw-stone dc cell cx cy)
  (define r STONE-RADIUS)
  (define shades (if (eqv? cell WHITE) WHITE-SHADES PURPLE-SHADES))
  (let ([sx (+ cx 1)] [sy (+ cy 4)])
    (fill-circle dc sx sy (+ r 4)
                 (new radial-gradient%
                      [x0 sx] [y0 sy] [r0 (- r 6)]
                      [x1 sx] [y1 sy] [r1 (+ r 4)]
                      [stops (list (list 0 SHADOW-DARK) (list 1 SHADOW-CLEAR))])))
  (fill-circle dc cx cy r
               (new radial-gradient%
                    [x0 (- cx 11)] [y0 (- cy 12)] [r0 2]
                    [x1 cx] [y1 cy] [r1 r]
                    [stops (list (list 0 (car shades))
                                 (list 0.35 (cadr shades))
                                 (list 1 (caddr shades)))])))

(define (button-labels g)
  (define (kind who) (if (eq? 'computer (game-kind g who)) "Computer" "Human"))
  (list (string-append "White: " (kind WHITE))
        (string-append "Purple: " (kind PURPLE))
        "New Game"
        "Quit"))


;; Paint game g onto dc, for an area w by h. `hover` is the index of the
;; button under the mouse, or #f.
(define (paint dc g w h [hover #f])
  (when (and (positive? w) (positive? h))
    (define saved (send dc get-transformation))
    (define saved-smoothing (send dc get-smoothing))
    (send dc set-smoothing 'smoothed)
    (fill-with dc BG-COLOR)
    (send dc draw-rectangle 0 0 w h)

    (define-values (scale left top) (placement w h))
    (send dc translate left top)
    (send dc scale scale scale)

    (define middle (+ LEFT (/ BOARD 2)))
    (draw-label dc (game-status-text g) STATUS-FONT (player-color (game-status-who g))
                middle STATUS-Y STATUS-H BOARD 'center)
    (define count-w (/ (- BOARD COUNTS-SPACE) 2))
    (draw-label dc (format "White: ~a" (game-count g WHITE)) COUNTS-FONT WHITE-COLOR
                (- middle (/ COUNTS-SPACE 2)) COUNTS-Y COUNTS-H count-w 'right)
    (draw-label dc (format "Purple: ~a" (game-count g PURPLE)) COUNTS-FONT PURPLE-COLOR
                (+ middle (/ COUNTS-SPACE 2)) COUNTS-Y COUNTS-H count-w 'left)

    (define board (game-board g))
    (for* ([row (in-range 8)] [col (in-range 8)])
      (define x (+ LEFT (* col PITCH)))
      (define y (+ BOARD-Y (* row PITCH)))
      (fill-with dc SQUARE-COLOR)
      (send dc draw-rectangle x y SQUARE SQUARE)
      (define cell (vector-ref board (+ (* 8 row) col)))
      (unless (eqv? cell EMPTY)
        (draw-stone dc cell (+ x (/ SQUARE 2)) (+ y (/ SQUARE 2)))))

    (for ([label (in-list (button-labels g))] [index (in-naturals)])
      (define x (+ LEFT (* index BUTTON-PITCH)))
      (fill-with dc (if (eqv? index hover) BUTTON-HOVER-COLOR BUTTON-COLOR))
      (send dc draw-rectangle x BUTTON-Y BUTTON-W BUTTON-H)
      (draw-label dc label BUTTON-FONT TEXT-COLOR
                  (+ x (/ BUTTON-W 2)) BUTTON-Y BUTTON-H (- BUTTON-W BUTTON-PADDING) 'center))

    (send dc set-transformation saved)
    (send dc set-smoothing saved-smoothing)))


;; The window's contents as a bitmap, for tests and for looking at the result.
(define (render-bitmap g w h [hover #f])
  (define bitmap (make-bitmap w h))
  (define dc (new bitmap-dc% [bitmap bitmap]))
  (paint dc g w h hover)
  (send dc set-bitmap #f)
  bitmap)

(module+ test
  (require rackunit)

  ;; centre of a square and of a button, in design units
  (define (square-centre pos)
    (values (+ 16 (* 78 (remainder pos 8)) 38)
            (+ 86 (* 78 (quotient pos 8)) 38)))
  (define (button-centre index)
    (values (+ 16 (* 158 index) 74) 736))

  (test-case "the design size is the layout's size"
    (check-equal? DESIGN-W 654)
    (check-equal? DESIGN-H 766))

  (test-case "hit-test finds squares at the design size"
    (check-equal? (hit-test 54 124 DESIGN-W DESIGN-H) '(square . 0))
    (check-equal? (hit-test 600 670 DESIGN-W DESIGN-H) '(square . 63))
    (for ([pos (in-range 64)])
      (define-values (x y) (square-centre pos))
      (check-equal? (hit-test x y DESIGN-W DESIGN-H) (cons 'square pos))))

  (test-case "hit-test finds the four buttons"
    (for ([index (in-range 4)])
      (define-values (x y) (button-centre index))
      (check-equal? (hit-test x y DESIGN-W DESIGN-H) (cons 'button index))))

  (test-case "gaps, margins and the text area hit nothing"
    (check-false (hit-test 93 124 DESIGN-W DESIGN-H) "gap between columns 0 and 1")
    (check-false (hit-test 54 163 DESIGN-W DESIGN-H) "gap between rows 0 and 1")
    (check-false (hit-test 5 124 DESIGN-W DESIGN-H) "left margin")
    (check-false (hit-test 650 124 DESIGN-W DESIGN-H) "right margin")
    (check-false (hit-test 300 50 DESIGN-W DESIGN-H) "status text")
    (check-false (hit-test 300 713 DESIGN-W DESIGN-H) "between board and buttons")
    (check-false (hit-test 169 736 DESIGN-W DESIGN-H) "gap between buttons")
    (check-false (hit-test -10 -10 DESIGN-W DESIGN-H))
    (check-false (hit-test 300 800 DESIGN-W DESIGN-H)))

  (test-case "hit-test follows the layout when it is scaled down"
    (check-equal? (hit-test 27 62 327 383) '(square . 0))
    (check-equal? (hit-test 300 335 327 383) '(square . 63))
    (check-equal? (hit-test 45 368 327 383) '(button . 0)))

  (test-case "hit-test follows the layout when it is centred in a wider area"
    (check-equal? (hit-test (+ 327 54) 124 1308 DESIGN-H) '(square . 0))
    (check-false (hit-test 54 124 1308 DESIGN-H))
    ;; taller than needed: centred vertically
    (check-equal? (hit-test 54 (+ 100 124) DESIGN-W (+ 200 DESIGN-H)) '(square . 0)))

  (test-case "an area with no size hits nothing and paints nothing"
    (check-false (hit-test 0 0 0 0))
    (define bitmap (make-bitmap 100 100))
    (define dc (new bitmap-dc% [bitmap bitmap]))
    (check-not-exn (λ () (paint dc (make-game 0) 0 0)))
    (define argb (make-bytes 4 255))
    (send bitmap get-argb-pixels 1 1 1 1 argb)
    (check-equal? (bytes-ref argb 0) 0 "still transparent")
    ;; and the drawing context still works afterwards
    (paint dc (make-game 0) 100 100)
    (send bitmap get-argb-pixels 1 1 1 1 argb)
    (check-equal? argb (bytes 255 0 0 0) "black background"))

  (test-case "fit-scale is the largest scale, up to 1, at which the design fits"
    (check-equal? (fit-scale 2000 2000) 1)
    (check-equal? (fit-scale DESIGN-W DESIGN-H) 1)
    (check-equal? (fit-scale DESIGN-W 383) 1/2)
    (check-equal? (fit-scale 327 2000) 1/2))

  (test-case "a label too wide for its place gets a smaller font"
    (define dc (new bitmap-dc% [bitmap (make-bitmap 10 10)]))
    (define (width text font)
      (let-values ([(w h descent extra) (send dc get-text-extent text font #t)]) w))
    (check-eq? (fit-font dc "Quit" BUTTON-FONT 132) BUTTON-FONT)
    (define long "Purple: Computer, and then some more words")
    (check-true (> (width long BUTTON-FONT) 132))
    (check-true (<= (width long (fit-font dc long BUTTON-FONT 132)) 132)))

  (test-case "painting leaves the drawing context as it found it"
    (define dc (new bitmap-dc% [bitmap (make-bitmap 100 100)]))
    (send dc set-smoothing 'unsmoothed)
    (send dc set-scale 2 2)
    (paint dc (make-game 0) 100 100)
    (check-equal? (send dc get-smoothing) 'unsmoothed)
    (let-values ([(sx sy) (send dc get-scale)]) (check-equal? (list sx sy) '(2 2))))

  ;; --- rendering ---

  (define (pixel bitmap x y)
    (define bytes (make-bytes 4))
    (send bitmap get-argb-pixels x y 1 1 bytes)
    (list (bytes-ref bytes 1) (bytes-ref bytes 2) (bytes-ref bytes 3)))

  (define (rgb color) (list (send color red) (send color green) (send color blue)))

  ;; Stones are shaded, so their pixels are judged by kind rather than by
  ;; exact colour.
  (define (brightness p) (apply + p))
  (define (purple? p)
    (let ([r (car p)] [g (cadr p)] [b (caddr p)])
      (and (> b r) (> r g) (>= b 180) (>= (- b g) 60))))
  (define (white? p)
    (and (>= (apply min p) 190) (<= (- (apply max p) (apply min p)) 24)))

  (test-case "a new game is painted with the four opening stones"
    (define bitmap (render-bitmap (make-game 0) DESIGN-W DESIGN-H))
    (define (at pos) (let-values ([(x y) (square-centre pos)]) (pixel bitmap x y)))
    (check-pred purple? (at 27))
    (check-pred purple? (at 36))
    (check-pred white? (at 28))
    (check-pred white? (at 35))
    (check-equal? (at 0) (rgb SQUARE-COLOR))
    (check-equal? (pixel bitmap 2 2) '(0 0 0))
    (check-equal? (pixel bitmap 93 124) '(0 0 0) "the gaps show the background"))

  ;; pixel of bitmap at an offset from the centre of square pos, with the
  ;; design drawn at `scale` and shifted right by `left`
  (define (near bitmap pos dx dy [scale 1] [left 0])
    (define-values (x y) (square-centre pos))
    (pixel bitmap
           (+ left (inexact->exact (round (* scale (+ x dx)))))
           (inexact->exact (round (* scale (+ y dy))))))

  (test-case "stones look lit from the upper left"
    (define bitmap (render-bitmap (make-game 0) DESIGN-W DESIGN-H))
    (for ([pos (in-list '(27 28 35 36))])
      (define lit (near bitmap pos -14 -14))
      (define shaded (near bitmap pos 16 16))
      (check-true (>= (- (brightness lit) (brightness shaded)) 60)
                  (format "square ~a: ~a against ~a" pos lit shaded))
      ;; darker still towards the rim on the far side
      (check-true (< (brightness (near bitmap pos 20 20)) (brightness shaded)))))

  (test-case "a stone casts a soft shadow below itself and none above"
    (define bitmap (render-bitmap (make-game 0) DESIGN-W DESIGN-H))
    (for ([pos (in-list '(27 28))])
      (check-true (< (brightness (near bitmap pos 0 33)) (brightness (rgb SQUARE-COLOR)))
                  "just below the stone")
      (check-equal? (near bitmap pos 0 -35) (rgb SQUARE-COLOR) "just above the stone")
      (check-equal? (near bitmap pos -35 0) (rgb SQUARE-COLOR) "to its left")))

  (test-case "a stone stays inside its square"
    ;; every pixel in the gaps around an occupied square is still background
    (define bitmap (render-bitmap (make-game 0) DESIGN-W DESIGN-H))
    (for* ([pos (in-list '(27 28 35 36))] [offset (in-range -38 39)])
      (check-equal? (near bitmap pos offset 39) '(0 0 0))
      (check-equal? (near bitmap pos 39 offset) '(0 0 0))))

  (test-case "buttons are painted, and the hovered one is lighter"
    (define g (make-game 0))
    (define plain (render-bitmap g DESIGN-W DESIGN-H))
    (define hovered (render-bitmap g DESIGN-W DESIGN-H 2))
    ;; a corner of each button, clear of its label
    (check-equal? (pixel plain (+ 16 4) (+ 718 4)) (rgb BUTTON-COLOR))
    (check-equal? (pixel plain (+ 16 (* 2 158) 4) (+ 718 4)) (rgb BUTTON-COLOR))
    (check-equal? (pixel hovered (+ 16 (* 2 158) 4) (+ 718 4)) (rgb BUTTON-HOVER-COLOR))
    (check-equal? (pixel hovered (+ 16 4) (+ 718 4)) (rgb BUTTON-COLOR)))

  (test-case "painting scales and centres with the area"
    (define g (make-game 0))
    (define small (render-bitmap g 327 383))
    (check-pred purple? (pixel small 144 179))
    (check-pred white? (pixel small 183 179))
    (define wide (render-bitmap g 1308 DESIGN-H))
    (check-pred purple? (pixel wide (+ 327 288) 358))
    (check-equal? (pixel wide 288 358) '(0 0 0)))

  (test-case "the shading follows the stones when the layout is scaled or shifted"
    (define g (make-game 0))
    (define small (render-bitmap g 327 383))
    (define wide (render-bitmap g 1308 DESIGN-H))
    (for ([pos (in-list '(27 28))])
      (check-true (>= (- (brightness (near small pos -14 -14 1/2))
                         (brightness (near small pos 16 16 1/2)))
                      60))
      (check-true (>= (- (brightness (near wide pos -14 -14 1 327))
                         (brightness (near wide pos 16 16 1 327)))
                      60))
      (check-true (< (brightness (near wide pos 0 33 1 327)) (brightness (rgb SQUARE-COLOR)))))))
