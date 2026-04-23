open Tsdl

[@@@warning "-21"]

type game_state =
  | START_SCREEN
  | GAMEPLAY
  | GAME_END

let current_state = ref GAME_END

type tile = {
  letter : char;
  mutable position_x : int;
  mutable position_y : int;
  size : int;
}

type button = {
  text : string;
  position_x : int;
  position_y : int;
  width : int;
  height : int;
}

let start : button =
  {
    text = "start";
    position_x = 168;
    position_y = 431;
    width = 158;
    height = 69;
  }

let restart : button =
  {
    text = "restart";
    position_x = 168;
    position_y = 431;
    width = 158;
    height = 69;
  }

let home : button =
  {
    text = "home";
    position_x = 484;
    position_y = 431;
    width = 158;
    height = 69;
  }

type tile_state = {
  tiles : tile list;
  selected : tile option;
}

let make_tile letter x y size = { letter; position_x = x; position_y = y; size }

let make_button t x y width height =
  { text = t; position_x = x; position_y = y; width; height }

let draw_button renderer x y width height =
  let rect = Sdl.Rect.create ~x ~y ~w:width ~h:height in
  Sdl.set_render_draw_color renderer 255 255 255 255 |> ignore;
  Sdl.render_fill_rect renderer (Some rect) |> ignore

let word_to_tiles (chars : char list) : tile list =
  let spacing = 60 in
  let start_x = 220 in
  let y = 100 in

  let size = 50 in

  List.mapi (fun i c -> make_tile c (start_x + (i * spacing)) y size) chars

let state =
  ref
    { tiles = word_to_tiles [ 'A'; 'N'; 'A'; 'G'; 'R'; 'A' ]; selected = None }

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

let draw_button_with_text renderer font x y width height t =
  (* first add the tile in place *)
  draw_button renderer x y width height;
  (*then put the letter inside the box*)
  let text = render_text renderer font t in
  let text_w = width * 5 / 10 in
  let text_h = height * 5 / 10 in
  let rect =
    Sdl.Rect.create
      ~x:(x + ((width - text_w) / 2))
      ~y:(y + ((height - text_h) / 2))
      ~w:text_w ~h:text_h
  in
  Sdl.render_copy renderer text ~dst:rect |> ignore;
  Sdl.destroy_texture text

let draw_tile_with_letter renderer font x y size letter =
  (* first add the tile in place *)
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

let is_inside (click_x : int) (click_y : int) (x : int) (y : int) (w : int)
    (h : int) : bool =
  click_x >= x && click_x <= x + w && click_y >= y && click_y <= y + h

let check_tile (tiles : tile list) (x : int) (y : int) : tile option =
  List.find_opt
    (fun (t : tile) -> is_inside x y t.position_x t.position_y t.size t.size)
    tiles

let on_screen x y = x >= 0 && x <= 750 && y >= 0 && y <= 550

let drag_tile (x : int) (y : int) ts : unit =
  match ts.selected with
  | Some t ->
      if on_screen x y then (
        t.position_x <- x;
        t.position_y <- y)
  | _ -> ()

let handle_event (event : Sdl.event) =
  match !current_state with
  | GAMEPLAY -> (
      match Sdl.Event.get event Sdl.Event.typ with
      | e when e = Sdl.Event.quit -> exit 0
      | e when e = Sdl.Event.mouse_button_down ->
          let x = Sdl.Event.get event Sdl.Event.mouse_button_x in
          let y = Sdl.Event.get event Sdl.Event.mouse_button_y in
          let clicked = check_tile !state.tiles x y in
          state := { !state with selected = clicked }
      | e when e = Sdl.Event.mouse_motion ->
          let x = Sdl.Event.get event Sdl.Event.mouse_button_x in
          let y = Sdl.Event.get event Sdl.Event.mouse_button_y in
          drag_tile x y !state
      | e when e = Sdl.Event.mouse_button_up ->
          state := { !state with selected = None }
      | _ -> ())
  | START_SCREEN -> (
      match Sdl.Event.get event Sdl.Event.typ with
      | e when e = Sdl.Event.quit -> exit 0
      | e when e = Sdl.Event.mouse_button_down ->
          let x = Sdl.Event.get event Sdl.Event.mouse_button_x in
          let y = Sdl.Event.get event Sdl.Event.mouse_button_y in
          if
            is_inside x y start.position_x start.position_y start.width
              start.height
          then current_state := GAMEPLAY
      | _ -> ())
  | GAME_END -> (
      match Sdl.Event.get event Sdl.Event.typ with
      | e when e = Sdl.Event.quit -> exit 0
      | e when e = Sdl.Event.mouse_button_down ->
          let x = Sdl.Event.get event Sdl.Event.mouse_button_x in
          let y = Sdl.Event.get event Sdl.Event.mouse_button_y in
          if
            is_inside x y restart.position_x restart.position_y restart.width
              restart.height
          then current_state := GAMEPLAY
          else if
            is_inside x y home.position_x home.position_y home.width home.height
          then current_state := START_SCREEN
      | _ -> ())

let draw_game_scene (w : Sdl.window) (r : Sdl.renderer) font =
  let rec loop () =
    let event = Sdl.Event.create () in
    (let rec process_events () =
       if Sdl.poll_event (Some event) then (
         handle_event event;
         process_events ())
       else ()
     in
     process_events ();

     Sdl.set_render_draw_color r 50 50 150 255 |> ignore;
     Sdl.render_clear r |> ignore;
     List.iter
       (fun (t : tile) ->
         draw_tile_with_letter r font t.position_x t.position_y t.size t.letter;

         match !state.selected with
         | Some sel when sel = (t : tile) ->
             Sdl.set_render_draw_color r 255 255 0 255 |> ignore;
             draw_tile r t.position_x t.position_y t.size
         | _ -> ())
       !state.tiles);
    Sdl.render_present r;
    Sdl.delay 16l;
    if !current_state = GAMEPLAY then loop () else ()
  in
  loop ()

let draw_start_scene (w : Sdl.window) (r : Sdl.renderer)
    (font : Tsdl_ttf.Ttf.font) =
  let rec loop () =
    Sdl.render_clear r |> ignore;
    let event = Sdl.Event.create () in
    let rec process_events () =
      if Sdl.poll_event (Some event) then (
        handle_event event;
        process_events ())
      else ()
    in
    process_events ();
    draw_tile_with_letter r font 10 100 69 'O';
    draw_tile_with_letter r font 89 100 69 'C';
    draw_tile_with_letter r font 168 100 69 'A';
    draw_tile_with_letter r font 247 100 69 'M';
    draw_tile_with_letter r font 326 100 69 'L';
    draw_tile_with_letter r font 405 100 69 'G';
    draw_tile_with_letter r font 484 100 69 'R';
    draw_tile_with_letter r font 563 100 69 'A';
    draw_tile_with_letter r font 642 100 69 'M';
    draw_tile_with_letter r font 721 100 69 'S';
    draw_button_with_text r font start.position_x start.position_y start.width
      start.height start.text;
    Sdl.set_render_draw_color r 236 106 13 255 |> ignore;
    Sdl.render_present r;
    Sdl.delay 16l;
    if !current_state = START_SCREEN then loop () else ()
  in
  loop ()

let draw_end_game_scene (w : Sdl.window) (r : Sdl.renderer)
    (font : Tsdl_ttf.Ttf.font) =
  let rec loop () =
    Sdl.render_clear r |> ignore;
    let event = Sdl.Event.create () in
    let rec process_events () =
      if Sdl.poll_event (Some event) then (
        handle_event event;
        process_events ())
      else ()
    in
    process_events ();

    draw_button_with_text r font restart.position_x restart.position_y
      restart.width restart.height restart.text;
    draw_button_with_text r font home.position_x home.position_y home.width
      home.height home.text;
    Sdl.set_render_draw_color r 236 106 13 255 |> ignore;
    Sdl.render_present r;
    Sdl.delay 16l;
    if !current_state = GAME_END then loop () else ()
  in
  loop ()
