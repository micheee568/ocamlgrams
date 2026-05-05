open Gui
open Tsdl
open Final_project_git
open Game_state
open Engine
open Renderer

let () =
  BatRandom.self_init ();
  match Sdl.init Sdl.Init.video with
  | Error (`Msg e) ->
      Sdl.log "Init error: %s" e;
      exit 1
  | Ok () -> (
      match Tsdl_ttf.Ttf.init () with
      | Error (`Msg e) ->
          Sdl.log "TTF init error: %s" e;
          exit 1
      | Ok () -> (
          match
            Sdl.create_window_and_renderer ~w:800 ~h:600 Sdl.Window.windowed
          with
          | Error (`Msg e) ->
              Sdl.log "Window creation error: %s" e;
              exit 1
          | Ok (w, r) ->
              Sdl.set_window_title w "OCamlgrams";
              let font =
                match Tsdl_ttf.Ttf.open_font "data/DejaVuSans.ttf" 24 with
                | Error (`Msg e) -> failwith e
                | Ok f -> f
              in

              let dict = Engine.to_dictionary () in
              let backend =
                ref (Game_state.initial_state dict !Renderer.word_length)
              in
              Renderer.setup_engine dict backend;

              let rec engine_loop () =
                if !current_state = GAMEPLAY then (
                  backend := Game_state.tick_timer !backend;
                  if !backend.phase = RoundOver then current_state := GAME_END);

                match !current_state with
                | START_SCREEN ->
                    Gui.Renderer.draw_start_scene w r font;
                    backend :=
                      Game_state.initial_state dict !Renderer.word_length;
                    engine_loop ()
                | GAMEPLAY ->
                    Renderer.draw_game_scene w r font;
                    engine_loop ()
                | GAME_MODE ->
                    Renderer.draw_choose_game_mode_scene w r font;
                    engine_loop ()
                | GAME_END ->
                    Gui.Renderer.draw_end_game_scene w r font;
                    engine_loop ()
                | LEADERBOARD ->
                    Gui.Renderer.draw_leaderboard_scene w r font;
                    engine_loop ()
                | INSTRUCTIONS ->
                    Gui.Renderer.draw_instructions_scene w r font;
                    engine_loop ()
              in
              engine_loop () |> ignore;
              Tsdl_ttf.Ttf.quit ();
              Sdl.destroy_renderer r;
              Sdl.destroy_window w;
              Sdl.quit ()))
