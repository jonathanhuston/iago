# Iago: Othello in Racket

Approved by Jonathan on 2026-12-03.

## Intent

Port the Red Othello game (`../othello/othello.red`) to Racket so that one
codebase runs on macOS, Windows and Linux. The game is called Iago.

## Goals

- The same game: human or computer on either side, switchable mid-game,
  forced-pass notices, New Game, Quit.
- The same dark look on every system.
- Stones that look three-dimensional (Jonathan's change on 2026-12-04): shaded
  as if lit from the upper left, with a soft shadow on the square.
- White against Purple (Jonathan's change: purple replaces red, chosen to look
  good on the dark background). White moves first.

## Non-goals

- Mirroring Red's reactive structure (64 faces, reactors).
- Installers or signed builds. The README explains `raco exe`.

## Approaches

1. **One canvas, idiomatic Racket (picked).** A single `canvas%` draws the
   board, stones, status line, counts and buttons. Hit-testing maps clicks to
   squares and buttons. The look is identical on every system because nothing
   depends on native widgets.
2. **Mirror the Red structure.** 64 canvases plus an observer layer standing in
   for reactors. More code, slower repaints, and no benefit in Racket.
3. **Native `button%` and `message%` around a board canvas.** Less drawing
   code, but the buttons would follow the system theme and break the dark look,
   which is the reason the Red version avoided native buttons too.

## Design

- `rules.rkt`: board as a 64-element mutable vector (0-based, row by row;
  1 White, 2 Purple, 3 empty), precomputed rays, `flips-for`, `valid-moves`,
  `count-stones`. Pure functions over any board.
- `search.rkt`: iterative-deepening negamax with alpha-beta, the same weight
  table, move order, endgame switch at 12 empties, and win scaling as the Red
  version. Time limit is a parameter of `choose-move`.
- `game.rkt`: turn flow without any GUI: current player, player kinds, status
  text, pass notice, game over. Testable headlessly.
- `computer.rkt`: the computer's turn. Starts a search off the caller's thread
  and plays its move when it comes back, unless the game has moved on. How work
  is run elsewhere and brought back is passed in, so it tests without a window.
- `main.rkt`: the window. Painting is a function of a drawing context and the
  game state, so it can also render to a bitmap for checking. The search runs
  in a background thread and hands its move back to the GUI thread; a move from
  a search that has been overtaken by New Game or a kind toggle is discarded.
- Tests with `rackunit` in `module+ test` submodules; `raco test .` runs them.

## Builder's calls

- The exact purple (verified by rendering the window to a bitmap).
- Hover highlight on buttons, since they are drawn rather than native.
