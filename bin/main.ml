open Tsdl

let draw_tile renderer x y size =
  let rect = Sdl.Rect.create ~x ~y ~w:size ~h:size in
  Sdl.set_render_draw_color renderer 255 255 255 255 |> ignore;
  Sdl.render_fill_rect renderer (Some rect) |> ignore

let render_text renderer font text =
  let color = Sdl.Color.create ~r:0 ~g:0 ~b:0 ~a:255 in
  match Tsdl_ttf.Ttf.render_text_solid font text color with
  | Error (`Msg e) -> failwith e
  | Ok surface -> (
      match Sdl.create_texture_from_surface renderer surface with
      | Error (`Msg e) -> failwith e
      | Ok texture ->
          Sdl.free_surface surface;
          texture)

let draw_tile_with_letter renderer font x y size letter =
  (*first add the tile in place*)
  draw_tile renderer x y size;
  (*then put the letter inside the box*)
  let text = render_text renderer font (String.make 1 letter) in
  let rect =
    Sdl.Rect.create
      ~x:(x + (size / 4))
      ~y:(y + (size / 4))
      ~w:(size / 2) ~h:(size / 2)
  in
  Sdl.render_copy renderer text ~dst:rect |> ignore;
  Sdl.destroy_texture text

let main () =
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
              Sdl.set_window_title w "Anagrams Game";
              let font =
                match Tsdl_ttf.Ttf.open_font "data/DejaVuSans.ttf" 24 with
                | Error (`Msg e) -> failwith e
                | Ok f -> f
              in

              let rec loop () =
                let event = Sdl.Event.create () in
                if Sdl.poll_event (Some event) then
                  begin match Sdl.Event.(get event typ) with
                  | e when e = Sdl.Event.quit -> ()
                  | _ -> loop ()
                  end
                else begin
                  Sdl.set_render_draw_color r 50 50 150 255 |> ignore;
                  Sdl.render_clear r |> ignore;

                  draw_tile_with_letter r font 10 150 69 'O';
                  draw_tile_with_letter r font 89 150 69 'C';
                  draw_tile_with_letter r font 168 150 69 'A';
                  draw_tile_with_letter r font 247 150 69 'M';
                  draw_tile_with_letter r font 326 150 69 'L';
                  draw_tile_with_letter r font 405 150 69 'G';
                  draw_tile_with_letter r font 484 150 69 'R';
                  draw_tile_with_letter r font 563 150 69 'A';
                  draw_tile_with_letter r font 642 150 69 'M';
                  draw_tile_with_letter r font 721 150 69 'S';

                  Sdl.render_present r;

                  Sdl.delay 16l;
                  loop ()
                end
              in

              loop ();

              Tsdl_ttf.Ttf.quit ();
              Sdl.destroy_renderer r;
              Sdl.destroy_window w;
              Sdl.quit ()))

let () = main ()
