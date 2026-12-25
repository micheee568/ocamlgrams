# OCamlgrams

OCamlgrams is a timed anagram game written in OCaml with an SDL2 graphical interface. You get a set of 6 or 7 scrambled letters and 60 seconds to make as many words from them as you can. Longer words score more points.

## Features

- **Two game modes:** play with 6 or 7 letters.
- **60-second rounds** with a live timer and score.
- **Guaranteed full-length word:** every set of letters is a scrambled word, and finding that word earns a bonus.
- **Shuffle button** to rearrange the tiles when you're stuck.
- **Feedback on rejected guesses**, explaining why a word didn't count.
- **End-of-round summary** listing each word you found and its points.
- **Saved leaderboards**, one per game mode, that persist between sessions.

## Installation

You need [OCaml and opam](https://ocaml.org/install), plus dune 3.21 or later.

1. Install the SDL2 system libraries. On macOS with Homebrew:

   ```sh
   brew install sdl2 sdl2_ttf sdl2_image
   ```

   On Debian or Ubuntu:

   ```sh
   sudo apt install libsdl2-dev libsdl2-ttf-dev libsdl2-image-dev
   ```

2. Install the OCaml packages:

   ```sh
   opam install dune tsdl tsdl-ttf tsdl-image batteries bisect_ppx ounit2
   ```

## Running the game

From the root of the repository, run:

```sh
dune exec bin/main.exe
```

The game loads its dictionaries, font, and images using relative paths, so it won't work if started from another directory.

## How to play

1. Click **start**, then choose **6 Letters** or **7 Letters**. The timer starts immediately.
2. Type a word using the letters shown, then submit it. You type words rather than dragging or clicking tiles.
3. Keep going until the 60 seconds run out.
4. On the results screen, scroll to review your words. To save your score, type a name and press Return.
5. Click **restart** to play the same mode again, or **home** to return to the start screen.

### Controls

| Action | Keyboard | Button |
| --- | --- | --- |
| Enter letters | Letter keys | |
| Submit word | Return | **enter** |
| Delete last letter | Backspace (Delete on Mac) | |
| Clear the whole word | | **clear** |
| Rearrange tiles | | **shuffle** |

### Rules

- Words must be at least 3 letters long.
- Each tile can be used only once per word.
- Words must be in the game's dictionary.
- Each word counts only once per round.

Rejected guesses don't cost any points.

### Scoring

| Word length | Points |
| --- | --- |
| 3 letters | 100 |
| 4 letters | 400 |
| 5 letters | 1,200 |
| 6 letters | 2,000 |
| 7 letters | 3,000 |

Finding the exact word the tiles were scrambled from earns more: 2,200 points in 6-letter mode or 3,500 in 7-letter mode.

## Running the tests

```sh
dune test
```

## Project structure

| Path | Contents |
| --- | --- |
| `bin/main.ml` | Entry point and main loop |
| `bin/renderer.ml` | Screens, buttons, and input handling |
| `lib/engine.ml` | Dictionaries, word validation, and scoring |
| `lib/game_state.ml` | Round state, timer, tile shuffling, and leaderboards |
| `test/` | OUnit tests for the engine and game state |
| `data/` | Word lists, font, and saved leaderboards |
| `assets/` | Images |

## Authors

Created as a CS 3110 final project by:

- Tyler Lovejoy (tl888)
- Michelle Yang (my568)
- Claire Okamoto (clo46)
- Isaiah Durandisse (id236)
