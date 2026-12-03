# Iago

Othello in [Racket](https://racket-lang.org/), with a dark interface and a computer opponent. It runs unchanged on macOS, Windows and Linux.

Iago is a port of [othello.red](https://github.com/jonathanhuston/othello), the same game written in Red.

## Running

Install Racket (the full distribution from [download.racket-lang.org](https://download.racket-lang.org/), version 8.0 or later; developed on 9.3). Then:

```sh
racket main.rkt
```

Nothing else needs installing: the game uses only libraries that come with Racket.

- **Windows:** if `racket` is not on your `PATH`, run `"C:\Program Files\Racket\Racket.exe" main.rkt`, or open `main.rkt` in DrRacket and press Run.
- **Linux:** the window needs a desktop session with GTK 3. A distribution's own package may be split up; on Debian and Ubuntu, `sudo apt install racket` brings in the GUI libraries. "Minimal Racket" is not enough.

## Playing

White moves first. Click an empty square to place a stone; clicks on squares that would not flip anything are ignored. If a player has no legal move, the game says so and the turn passes back. The game ends when neither side can move.

The buttons along the bottom:

- **White: Human / Computer** and **Purple: Human / Computer** switch who controls each side. Any combination works, including computer against computer, and you can switch in the middle of a game.
- **New Game** resets the board at any time.
- **Quit** exits, as does closing the window.

The window can be resized, and the board scales with it.

## The computer player

The computer searches with negamax and alpha-beta pruning, deepening one ply at a time until its time budget runs out, then plays the best move from the last depth it finished. It judges positions with a table of square weights that favours corners and edges and avoids the squares next to corners. For the last twelve empty squares it counts stones instead.

The timings are constants in the source:

| Constant | File | Default | Meaning |
| --- | --- | --- | --- |
| `THINK-MS` | `main.rkt` | 1000 | Search time per computer move, in milliseconds. Raise it for a stronger, slower opponent. |
| `MOVE-DELAY-MS` | `game.rkt` | 800 | Pause before each computer move, so you can follow the game. |
| `PASS-DELAY-MS` | `game.rkt` | 2000 | How long a forced-pass notice stays on screen. |

## A standalone program

To make a program that runs without Racket installed:

```sh
raco exe --gui -o Iago main.rkt
raco distribute dist Iago.app      # macOS; on Windows use Iago.exe, on Linux Iago
```

The `dist` folder can then be copied to another machine with the same operating system. `raco exe` builds for the system it runs on, so each of the three has to be built on that system.

## How it is built

| File | What it holds |
| --- | --- |
| `rules.rkt` | The board (a vector of 64 cells), and which stones a move flips. |
| `search.rkt` | The computer player. |
| `game.rkt` | The turn flow: whose move it is, forced passes, the end of the game, who plays each side. It has no window and is told the time, so it can be tested directly. |
| `view.rkt` | Painting and hit-testing. The whole window, buttons included, is drawn onto one drawing context, so it looks the same on every system. |
| `main.rkt` | The window: one canvas, a timer, and a thread for the search so the window stays responsive while the computer thinks. |

Run the tests with:

```sh
raco test .
```

## Differences from the Red version

- Purple instead of red.
- The window stays responsive while the computer thinks, and it can be resized.
- The computer is stronger at the same time budget, because compiled Racket searches several plies deeper than Red does.
- A game that ends on a full board is scored the same way as one that ends because neither side can move. The Red search scores a full board lower, so it can prefer a narrow win that ends early to a wider win that fills the board.
