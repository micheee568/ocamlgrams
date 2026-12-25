# Installing OCamlgrams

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

3. From the root of the repository, run the game:

   ```sh
   dune exec bin/main.exe
   ```

See [README.md](README.md) for how to play.
