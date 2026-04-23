open Gui
open Tsdl

let () = match Sdl.init Sdl.Init.video with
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
      Gui.Renderer.draw_start_scene w r font
      ))
