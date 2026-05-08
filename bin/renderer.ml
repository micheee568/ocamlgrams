open Tsdl
open Tsdl_image
open Final_project_git
open Game_state

[@@@warning "-21"]

(* different state of the game. used for switching screens *)
type game_state =
  | START_SCREEN
  | GAME_MODE
  | GAMEPLAY
  | GAME_END
  | LEADERBOARD
  | INSTRUCTIONS

(* used for scroll in game end screen *)
let scroll_y = ref 0

(* used for scroll in game end screen *)
let max_scroll = ref 3000

(* different state of the game. used for switching screens *)
let current_state = ref START_SCREEN

(* keeps track of typed user guesses *)
let user_input = ref ""

(* dictionary of valid words *)
let global_dict = ref []

(* backend of the game *)
let global_backend = ref None

(* Boolean checking if the player wants their score to be submitted to the
   leaderboard *)
let score_submitted = ref false

(* Load scoreboards from the data folder *)
let six_board = ref (Game_state.load_leaderboard 6)
let seven_board = ref (Game_state.load_leaderboard 7)

(* display board for leaderboard scene*)
let display_board = ref !six_board

(* Game_state tile type with a character, x and y position and a size of the
   tile *)
type tile = Final_project_git.Game_state.tile

(* Button with text, x y position, width, height and an on_cick variable *)
type button = {
  text : string;
  position_x : int;
  position_y : int;
  width : int;
  height : int;
  on_click : unit -> unit;
}

let scroll_y = ref 0
let current_state = ref START_SCREEN
let word_array_to_string (lst : string list) = String.concat "\n" lst
let user_input = ref ""
let word_length = ref 7
let global_dict = ref []
let global_backend = ref None

(* Refs for message after each guess. *)
let flash_message = ref ""
let flash_expiry = ref 0l
let flash_duration_ms = 700l

(* Makes a button with a given information *)
let make_button t x y width height on_click =
  { text = t; position_x = x; position_y = y; width; height; on_click }

(* Handle an update to score. Also update message if guess invalid. *)
let score_event () =
  match !global_backend with
  | Some be_ref ->
      let result = Game_state.process_guess !user_input !global_dict !be_ref in
      (match result with
      | Game_state.Invalid msg ->
          flash_message := msg;
          flash_expiry := Int32.add (Sdl.get_ticks ()) flash_duration_ms
      | Game_state.Duplicate ->
          flash_message := "Already found that word!";
          flash_expiry := Int32.add (Sdl.get_ticks ()) flash_duration_ms
      | Game_state.Valid _ -> flash_message := "");
      user_input := ""
  | None -> ()

(* Start button for start screen *)
let start =
  make_button "start" 60 481 158 69 (fun () -> current_state := GAME_MODE)

(* Leaderboard button for start screen *)
let leaderboard : button =
  {
    text = "leaderboard";
    position_x = 580;
    position_y = 481;
    width = 158;
    height = 69;
    on_click = (fun () -> current_state := LEADERBOARD);
  }

(* Instructions button for start screen*)
let instructions : button =
  {
    text = "instructions";
    position_x = 320;
    position_y = 481;
    width = 158;
    height = 69;
    on_click = (fun () -> current_state := INSTRUCTIONS);
  }

(* Six button for leaderboard screen to display top scorers on six letter
   mode *)
let six : button =
  {
    text = "six letters";
    position_x = 130;
    position_y = 481;
    width = 158;
    height = 69;
    on_click = (fun () -> display_board := !six_board);
  }

(* Seven button for leaderboard screen to display top scorers on six letter
   mode *)
let seven : button =
  {
    text = "seven letters";
    position_x = 330;
    position_y = 481;
    width = 158;
    height = 69;
    on_click = (fun () -> display_board := !seven_board);
  }

(* Quit button for leaderboard screen to go back to the home page *)
let quit : button =
  {
    text = "quit";
    position_x = 530;
    position_y = 481;
    width = 158;
    height = 69;
    on_click = (fun () -> current_state := START_SCREEN);
  }

(* Restart button for game end screen *)
let restart =
  make_button "restart" 168 400 158 69 (fun () ->
      (match !global_backend with
      | Some be_ref ->
          be_ref := Game_state.initial_state !global_dict !word_length
      | None -> ());
      user_input := "";
      score_submitted := false;
      scroll_y := 0;
      current_state := GAMEPLAY)

(* Home button for game end screen *)
let home : button =
  {
    text = "home";
    position_x = 484;
    position_y = 400;
    width = 158;
    height = 69;
    on_click =
      (fun () ->
        current_state := START_SCREEN;
        score_submitted := false);
  }

(* Shuffle button for gameplay screen *)
let shuffle : button =
  {
    text = "shuffle";
    position_x = 130;
    position_y = 400;
    width = 158;
    height = 69;
    on_click = (fun () -> ());
  }

(* Clear button for gameplay screen *)
let clear : button =
  {
    text = "clear";
    position_x = 330;
    position_y = 400;
    width = 158;
    height = 69;
    on_click = (fun () -> ());
  }

(* Enter button for gameplay screen *)
let enter : button =
  {
    text = "enter";
    position_x = 530;
    position_y = 400;
    width = 158;
    height = 69;
    on_click = (fun () -> ());
  }

(* The states of all the tiles in gameplay *)
type tile_state = {
  tiles : tile list;
  selected : tile option;
}

(* Sets up the engine with a given dictionary and backend ref *)
let setup_engine dict backend_ref =
  global_dict := dict;
  global_backend := Some backend_ref

(* Makes a tile with a given information*)
let make_tile letter x y size = { letter; position_x = x; position_y = y; size }

(* Makes a button with a given information. *)
let draw_button renderer x y width height =
  let rect = Sdl.Rect.create ~x ~y ~w:width ~h:height in
  Sdl.set_render_draw_color renderer 255 255 255 255 |> ignore;
  Sdl.render_fill_rect renderer (Some rect) |> ignore

(** Makes a tile list with a given character list *)
let word_to_tiles (chars : char list) : tile list =
  let spacing = 60 in
  let start_x = 220 in
  let y = 275 in

  let size = 50 in

  List.mapi (fun i c -> make_tile c (start_x + (i * spacing)) y size) chars

(* Draws a tile with a given [renderer], [x], [y] coordinate, and [size] *)
let draw_tile renderer x y size =
  let rect = Sdl.Rect.create ~x ~y ~w:size ~h:size in
  Sdl.set_render_draw_color renderer 211 211 211 255 |> ignore;
  Sdl.render_fill_rect renderer (Some rect) |> ignore

(* Renders text on screen with a given [renderer], [font], and [text] *)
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

(* Draws a button with text using [draw_button] and [render_text] *)
let draw_button_with_text renderer font x y width height t =
  (* first add the tile in place *)
  draw_button renderer x y width height;
  (*then put the letter inside the box*)
  let text = render_text renderer font t in
  (match Sdl.query_texture text with
  | Ok (_, _, (real_w, real_h)) ->
      (* Center the real text size inside the button *)
      let rect =
        Sdl.Rect.create
          ~x:(x + ((width - real_w) / 2))
          ~y:(y + ((height - real_h) / 2))
          ~w:real_w ~h:real_h
      in
      Sdl.render_copy renderer text ~dst:rect |> ignore
  | Error _ -> ());
  Sdl.destroy_texture text

(* Draws a tile with text using [draw_tile] and [render_text] *)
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

(* Checks if a click located at [click_x], [click_y] is inside a specified bound
   that is specified by a starting [x], [y] coordinate, a width [w] and a height
   [h]*)
let is_inside (click_x : int) (click_y : int) (x : int) (y : int) (w : int)
    (h : int) : bool =
  click_x >= x && click_x <= x + w && click_y >= y && click_y <= y + h

(* [check_tile] checks to see if an [x], [y] coordinate is inside a tile in
   [tiles] *)

(* Checks to see if an [x], [y] coordinate is inside the screen *)
let check_tile (tiles : tile list) (x : int) (y : int) : tile option =
  List.find_opt
    (fun (t : tile) -> is_inside x y t.position_x t.position_y t.size t.size)
    tiles

(* let check_tile (tiles : tile list) (x : int) (y : int) : tile option =
   List.find_opt (fun (t : tile) -> is_inside x y t.position_x t.position_y
   t.size t.size) tiles *)

let on_screen x y = x >= 0 && x <= 750 && y >= 0 && y <= 550

let shuffle =
  make_button "shuffle" 130 400 158 69 (fun () ->
      match !global_backend with
      | None -> ()
      | Some be_ref ->
          let be = !be_ref in
          let shuffled = Game_state.shuffle_tiles be.tiles in
          be_ref := { be with tiles = shuffled })

let clear = make_button "clear" 330 400 158 69 (fun () -> user_input := "")
let enter = make_button "enter" 530 400 158 69 (fun () -> score_event ())

let six_letter_button =
  make_button "6 Letters" 168 481 158 69 (fun () ->
      word_length := 6;
      (match !global_backend with
      | Some be_ref ->
          be_ref := Game_state.initial_state !global_dict !word_length
      | None -> ());
      user_input := "";
      current_state := GAMEPLAY)

let seven_letter_button =
  make_button "7 Letters" 484 481 158 69 (fun () ->
      word_length := 7;
      (match !global_backend with
      | Some be_ref ->
          be_ref := Game_state.initial_state !global_dict !word_length
      | None -> ());
      user_input := "";
      current_state := GAMEPLAY)

(* All buttons for out entire game *)
let start_buttons = [ start; leaderboard; instructions ]
let game_mode_buttons = [ six_letter_button; seven_letter_button ]
let gameplay_buttons = [ shuffle; clear; enter ]
let end_buttons = [ restart; home ]
let leaderboard_buttons = [ six; seven; quit ]

let draw_board_slots renderer =
  let size = 50 in
  let tile_spacing = 60 in
  let n = !word_length in
  let x0 = 220 in
  let y = 100 in

  for i = 0 to n - 1 do
    let x = x0 + (i * tile_spacing) in
    draw_tile renderer x y size
  done

(*checks to see if click specified by the [x], [y] coordinate is inside one of
  the buttons in the game *)
let handle_click x y =
  let active_buttons =
    match !current_state with
    | START_SCREEN -> start_buttons
    | GAME_MODE -> game_mode_buttons
    | GAMEPLAY -> gameplay_buttons
    | GAME_END -> end_buttons
    | LEADERBOARD -> leaderboard_buttons
    | INSTRUCTIONS -> [ quit ]
  in
  List.iter
    (fun b ->
      if is_inside x y b.position_x b.position_y b.width b.height then
        b.on_click ())
    active_buttons

(* Gets the position of a mouse click [event] *)
let get_mouse_position event =
  ( Sdl.Event.get event Sdl.Event.mouse_button_x,
    Sdl.Event.get event Sdl.Event.mouse_button_y )

(* Handles an [event] that occurs in the game *)
let handle_event (event : Sdl.event) =
  match !current_state with
  | GAMEPLAY -> (
      match Sdl.Event.get event Sdl.Event.typ with
      | e when e = Sdl.Event.quit -> exit 0
      | e when e = Sdl.Event.key_down ->
          let key = Sdl.Event.get event Sdl.Event.keyboard_keycode in

          if key = Sdl.K.return then score_event ()
          else if key = Sdl.K.backspace then (
            if String.length !user_input > 0 then
              user_input :=
                String.sub !user_input 0 (String.length !user_input - 1))
          else
            let name = Sdl.get_key_name key in
            if String.length name = 1 then
              user_input := !user_input ^ String.lowercase_ascii name
      | e when e = Sdl.Event.mouse_button_down ->
          let x, y = get_mouse_position event in
          handle_click x y
      | e when e = Sdl.Event.mouse_motion -> ()
      | e when e = Sdl.Event.mouse_button_up -> ()
      | _ -> ())
  | START_SCREEN -> (
      match Sdl.Event.get event Sdl.Event.typ with
      | e when e = Sdl.Event.quit -> exit 0
      | e when e = Sdl.Event.mouse_button_down ->
          let x, y = get_mouse_position event in
          handle_click x y
      | _ -> ())
  | GAME_MODE -> (
      match Sdl.Event.get event Sdl.Event.typ with
      | e when e = Sdl.Event.quit -> exit 0
      | e when e = Sdl.Event.mouse_button_down ->
          let x, y = get_mouse_position event in
          handle_click x y
      | _ -> ())
  | GAME_END -> (
      match Sdl.Event.get event Sdl.Event.typ with
      | e when e = Sdl.Event.quit -> exit 0
      | e when e = Sdl.Event.mouse_wheel ->
          let delta = Sdl.Event.get event Sdl.Event.mouse_wheel_y in
          scroll_y := !scroll_y - (delta * 20);
          if !scroll_y < 0 then scroll_y := 0;
          if !scroll_y > !max_scroll then scroll_y := !max_scroll
      | e when e = Sdl.Event.mouse_button_down ->
          let x, y = get_mouse_position event in
          handle_click x y
      | e when e = Sdl.Event.key_down ->
          if not !score_submitted then
            let key = Sdl.Event.get event Sdl.Event.keyboard_keycode in
            if key = Sdl.K.return then (
              if !user_input <> "" then (
                (match !global_backend with
                | Some be_ref ->
                    let final_score = !be_ref.score in
                    let entry =
                      !user_input ^ " : " ^ string_of_int final_score
                    in
                    if !word_length = 6 then begin
                      six_board :=
                        Game_state.sort_leaderboard (!six_board @ [ entry ]);
                      Game_state.save_leaderboard 6 !six_board
                    end
                    else begin
                      seven_board :=
                        Game_state.sort_leaderboard (!seven_board @ [ entry ]);
                      Game_state.save_leaderboard 7 !seven_board
                    end;

                    display_board :=
                      if !word_length = 6 then !six_board else !seven_board
                | None -> ());
                score_submitted := true))
            else if key = Sdl.K.backspace then (
              if String.length !user_input > 0 then
                user_input :=
                  String.sub !user_input 0 (String.length !user_input - 1))
            else
              let name = Sdl.get_key_name key in
              if String.length name = 1 then user_input := !user_input ^ name
      | _ -> ())
  | LEADERBOARD -> (
      match Sdl.Event.get event Sdl.Event.typ with
      | e when e = Sdl.Event.quit -> exit 0
      | e when e = Sdl.Event.mouse_wheel ->
          let delta = Sdl.Event.get event Sdl.Event.mouse_wheel_y in
          scroll_y := !scroll_y - (delta * 20);
          if !scroll_y < 0 then scroll_y := 0;
          if !scroll_y > !max_scroll then scroll_y := !max_scroll
      | e when e = Sdl.Event.mouse_button_down ->
          let x, y = get_mouse_position event in
          handle_click x y
      | _ -> ())
  | INSTRUCTIONS -> (
      match Sdl.Event.get event Sdl.Event.typ with
      | e when e = Sdl.Event.quit -> exit 0
      | e when e = Sdl.Event.mouse_button_down ->
          let x, y = get_mouse_position event in
          handle_click x y
      | _ -> ())

(* Draws the gameplay scene with the given window [w], renderer [r], and
   [font] *)
let draw_game_scene (w : Sdl.window) (r : Sdl.renderer)
    (font : Tsdl_ttf.Ttf.font) =
  let texture =
    match Image.load "assets/caml2.png" with
    | Error (`Msg e) ->
        Sdl.log "Load error: %s" e;
        None
    | Ok surface -> (
        let tex = Sdl.create_texture_from_surface r surface in
        Sdl.free_surface surface;
        match tex with
        | Ok t -> Some t
        | _ -> None)
  in
  let rec loop () =
    let event = Sdl.Event.create () in

    while Sdl.poll_event (Some event) do
      handle_event event
    done;

    Sdl.set_render_draw_color r 50 50 150 255 |> ignore;
    Sdl.render_clear r |> ignore;

    draw_board_slots r;

    match !global_backend with
    | None -> ()
    | Some be_ref ->
        let be = !be_ref in
        List.iter
          (fun (t : Game_state.tile) ->
            draw_tile_with_letter r font t.position_x t.position_y t.size
              t.letter;

            match be.selected with
            | Some sel when sel = t ->
                Sdl.set_render_draw_color r 255 255 0 255 |> ignore;
                draw_tile r t.position_x t.position_y t.size
            | _ -> ())
          be.tiles;

        let time_left = Game_state.get_time_left be in

        (* Helper: draw a white pill behind a text texture *)
        let draw_label_with_bg r font x y text_str =
          let tex = render_text r font text_str in
          match Sdl.query_texture tex with
          | Ok (_, _, (real_w, real_h)) ->
              let pad_x = 10 and pad_y = 4 in
              Sdl.set_render_draw_color r 255 255 255 255 |> ignore;
              Sdl.render_fill_rect r
                (Some
                   (Sdl.Rect.create ~x:(x - pad_x) ~y:(y - pad_y)
                      ~w:(real_w + (pad_x * 2))
                      ~h:(real_h + (pad_y * 2))))
              |> ignore;
              Sdl.render_copy r tex
                ~dst:(Sdl.Rect.create ~x ~y ~w:real_w ~h:real_h)
              |> ignore;
              Sdl.destroy_texture tex
          | Error _ -> Sdl.destroy_texture tex
        in
        (* Score Label*)
        draw_label_with_bg r font 20 20
          (Printf.sprintf "Current Score: %d" be.score);
        (* Timer Label*)
        draw_label_with_bg r font 620 20
          (Printf.sprintf "Time Left: %d" time_left);

        (match texture with
        | Some tex ->
            begin match Sdl.query_texture tex with
            | Ok (_, _, (w_img, h_img)) ->
                let screen_w, screen_h = (800, 600) in
                let dst =
                  Sdl.Rect.create
                    ~x:((screen_w - (w_img * 1 / 4)) / 2)
                    ~y:((screen_h - (h_img * 1 / 3)) / 2)
                    ~w:(w_img * 1 / 4)
                    ~h:(h_img * 1 / 4)
                in
                Sdl.render_copy r tex ~dst |> ignore
            | Error _ -> ()
            end
        | None -> ());

        let input_str = "> " ^ !user_input in
        let input_tex = render_text r font input_str in
        let input_w = String.length input_str * 15 in
        Sdl.render_copy r input_tex
          ~dst:(Sdl.Rect.create ~x:250 ~y:480 ~w:input_w ~h:40)
        |> ignore;

        if Game_state.get_time_left be <= 0 then (
          current_state := GAME_END;
          user_input := "");

        [ shuffle; clear; enter ]
        |> List.iter (fun b ->
            draw_button_with_text r font b.position_x b.position_y b.width
              b.height b.text);
        if !flash_message <> "" && Sdl.get_ticks () < !flash_expiry then begin
          let msg_tex = render_text r font !flash_message in
          match Sdl.query_texture msg_tex with
          | Ok (_, _, (real_w, real_h)) ->
              let x = (800 - real_w) / 2 in
              let y = 365 in
              let color_tex =
                let color = Sdl.Color.create ~r:255 ~g:255 ~b:255 ~a:255 in
                match
                  Tsdl_ttf.Ttf.render_text_solid font !flash_message color
                with
                | Error _ -> msg_tex
                | Ok surf -> (
                    Sdl.destroy_texture msg_tex;
                    match Sdl.create_texture_from_surface r surf with
                    | Ok t ->
                        Sdl.free_surface surf;
                        t
                    | Error _ ->
                        Sdl.free_surface surf;
                        msg_tex)
              in
              Sdl.render_copy r color_tex
                ~dst:(Sdl.Rect.create ~x ~y ~w:real_w ~h:real_h)
              |> ignore;
              Sdl.destroy_texture color_tex
          | Error _ -> Sdl.destroy_texture msg_tex
        end;
        Sdl.render_present r;
        Sdl.delay 16l;
        if !current_state = GAMEPLAY then loop () else ()
  in
  loop ()

(* Draws the start scene with the given window [w], renderer [r], and [font] *)
let draw_start_scene (w : Sdl.window) (r : Sdl.renderer)
    (font : Tsdl_ttf.Ttf.font) =
  let texture =
    match Image.load "assets/caml.png" with
    | Error (`Msg e) ->
        Sdl.log "Load error: %s" e;
        None
    | Ok surface -> (
        let tex = Sdl.create_texture_from_surface r surface in
        Sdl.free_surface surface;
        match tex with
        | Ok t -> Some t
        | _ -> None)
  in
  let rec loop () =
    Sdl.set_render_draw_color r 236 106 13 255 |> ignore;
    Sdl.render_clear r |> ignore;
    let event = Sdl.Event.create () in
    let rec process_events () =
      if Sdl.poll_event (Some event) then (
        handle_event event;
        process_events ())
      else ()
    in
    process_events ();
    let start_x = 10 in
    let spacing = 79 in
    let y = 50 in
    let size = 69 in
    [ 'O'; 'C'; 'A'; 'M'; 'L'; 'G'; 'R'; 'A'; 'M'; 'S' ]
    |> List.mapi (fun i c -> (start_x + (i * spacing), c))
    |> List.iter (fun (x, c) -> draw_tile_with_letter r font x y size c);
    (match texture with
    | Some tex ->
        begin match Sdl.query_texture tex with
        | Ok (_, _, (w_img, h_img)) ->
            let screen_w, screen_h = (800, 600) in
            let dst =
              Sdl.Rect.create
                ~x:((screen_w - (w_img * 1 / 2)) / 2)
                ~y:((screen_h - (h_img * 1 / 2)) / 2)
                ~w:(w_img * 1 / 2)
                ~h:(h_img * 1 / 2)
            in
            Sdl.render_copy r tex ~dst |> ignore
        | Error _ -> ()
        end
    | None -> ());
    draw_button_with_text r font start.position_x start.position_y start.width
      start.height start.text;
    draw_button_with_text r font leaderboard.position_x leaderboard.position_y
      leaderboard.width leaderboard.height leaderboard.text;
    draw_button_with_text r font instructions.position_x instructions.position_y
      instructions.width instructions.height instructions.text;
    Sdl.render_present r;
    Sdl.delay 16l;
    if !current_state = START_SCREEN then loop () else ()
  in
  loop ();
  match texture with
  | Some t -> Sdl.destroy_texture t
  | None -> ()

(* Draws the scene that allows the user to select which gamemode they want to
   play with the given window [w], renderer [r], and [font] *)
let draw_choose_game_mode_scene w r font =
  let title_tex = render_text r font "Select the gamemode you want to play" in
  let rec loop () =
    let event = Sdl.Event.create () in

    while Sdl.poll_event (Some event) do
      handle_event event
    done;

    Sdl.set_render_draw_color r 236 106 13 255 |> ignore;
    Sdl.render_clear r |> ignore;

    let rect = Sdl.Rect.create ~x:125 ~y:50 ~w:550 ~h:60 in
    Sdl.render_copy r title_tex ~dst:rect |> ignore;

    draw_button_with_text r font six_letter_button.position_x
      six_letter_button.position_y six_letter_button.width
      six_letter_button.height six_letter_button.text;

    draw_button_with_text r font seven_letter_button.position_x
      seven_letter_button.position_y seven_letter_button.width
      seven_letter_button.height seven_letter_button.text;

    Sdl.render_present r;
    Sdl.delay 16l;

    if !current_state = GAME_MODE then loop ()
  in

  loop ()

(* Draws the game end scene with the given window [w], renderer [r], and
   [font] *)
let draw_end_game_scene (w : Sdl.window) (r : Sdl.renderer)
    (font : Tsdl_ttf.Ttf.font) =
  let rec loop () =
    let event = Sdl.Event.create () in

    while Sdl.poll_event (Some event) do
      handle_event event
    done;

    Sdl.render_clear r |> ignore;
    let clip_area = Sdl.Rect.create ~x:0 ~y:129 ~w:800 ~h:270 in
    Sdl.render_set_clip_rect r (Some clip_area) |> ignore;

    match !global_backend with
    | None -> ()
    | Some be_ref ->
        let be = !be_ref in

        let word_count = List.length be.found_words in
        let header_lines =
          [
            "Score: " ^ string_of_int be.score;
            " ";
            "Your words (" ^ string_of_int word_count ^ ")";
          ]
        in
        let num_headers = List.length header_lines in
        let word_rows = be.found_words in
        let total_rows = num_headers + List.length word_rows in
        let row_height = 40 in
        let list_top = 150 in
        let list_bottom = 399 in
        let visible_height = list_bottom - list_top in
        let content_height = total_rows * row_height in
        max_scroll := max 0 (content_height - visible_height);

        List.iteri
          (fun i line ->
            if line <> " " then begin
              let text_tex = render_text r font line in
              match Sdl.query_texture text_tex with
              | Ok (_, _, (real_w, real_h)) ->
                  let line_y = 150 + (i * 40) - !scroll_y in
                  let text_rect =
                    Sdl.Rect.create
                      ~x:(400 - (real_w / 2))
                      ~y:line_y ~w:real_w ~h:real_h
                  in
                  Sdl.render_copy r text_tex ~dst:text_rect |> ignore;
                  Sdl.destroy_texture text_tex
              | _ -> Sdl.destroy_texture text_tex
            end)
          header_lines;

        List.iteri
          (fun i word ->
            let row_y = 150 + ((num_headers + i) * 40) - !scroll_y in

            let word_str = String.uppercase_ascii word in
            let word_score =
              Engine.score (word, BatString.to_list word) be.secret
            in
            let word_tex =
              render_text r font (word_str ^ "   " ^ string_of_int word_score)
            in

            match Sdl.query_texture word_tex with
            | Ok (_, _, (real_w, real_h)) ->
                let rect =
                  Sdl.Rect.create
                    ~x:(400 - (real_w / 2))
                    ~y:row_y ~w:real_w ~h:real_h
                in
                Sdl.render_copy r word_tex ~dst:rect |> ignore;
                Sdl.destroy_texture word_tex
            | _ -> Sdl.destroy_texture word_tex)
          word_rows;
        Sdl.render_set_clip_rect r None |> ignore;

        let text = render_text r font "Time's Up!" in
        let text_w = 300 in
        let text_h = 69 in
        let rect =
          Sdl.Rect.create
            ~x:(250 + ((300 - text_w) / 2))
            ~y:(50 + ((69 - text_h) / 2))
            ~w:text_w ~h:text_h
        in
        Sdl.render_copy r text ~dst:rect |> ignore;
        Sdl.destroy_texture text;
        draw_button_with_text r font restart.position_x restart.position_y
          restart.width restart.height restart.text;
        draw_button_with_text r font home.position_x home.position_y home.width
          home.height home.text;
        if not !score_submitted then (
          let input_str = "> " ^ !user_input in
          let input_tex = render_text r font input_str in
          let input_w = String.length input_str * 15 in
          let current_board =
            if !word_length = 6 then !six_board else !seven_board
          in
          let entries =
            match current_board with
            | _ :: _ :: rest -> rest
            | _ -> []
          in
          let final_score = be.score in
          let rank =
            1
            + List.length
                (List.filter
                   (fun e ->
                     let s =
                       match List.rev (String.split_on_char ':' e) with
                       | sc :: _ -> (
                           try int_of_string (String.trim sc) with _ -> -1)
                       | [] -> -1
                     in
                     s > final_score)
                   entries)
          in
          let place_text =
            match rank with
            | 1 -> "1st"
            | 2 -> "2nd"
            | 3 -> "3rd"
            | n -> string_of_int n ^ "th"
          in
          let text =
            render_text r font
              ("Enter name for leaderboard (" ^ place_text ^ "):")
          in
          let text_w = 400 in
          let text_h = 30 in
          let rect =
            Sdl.Rect.create
              ~x:(250 + ((300 - text_w) / 2))
              ~y:480 ~w:text_w ~h:text_h
          in
          Sdl.render_copy r text ~dst:rect |> ignore;
          Sdl.destroy_texture text;
          Sdl.render_copy r input_tex
            ~dst:(Sdl.Rect.create ~x:250 ~y:530 ~w:input_w ~h:40)
          |> ignore);
        Sdl.set_render_draw_color r 236 106 13 255 |> ignore;
        Sdl.render_present r;
        Sdl.delay 16l;
        if !current_state = GAME_END then loop () else ()
  in
  loop ()

(* Draws the instructions manual with the given window [w], renderer [r], and
   [font]*)

let draw_instructions_scene (w : Sdl.window) (r : Sdl.renderer)
    (font : Tsdl_ttf.Ttf.font) =
  let lines =
    [
      "Create as many words as possible using";
      "the 6 (or 7) letter tiles presented to you.";
      " ";
      "You do not need to drag the tiles, simply type";
      "the word using your keyboard.";
      " ";
      "Press the Enter button or click the return key to submit.";
      "Press the Clear button or click the delete key to delete.";
      " ";
      "Click Shuffle to rearrange the tiles.";
    ]
  in
  let rec loop () =
    let event = Sdl.Event.create () in
    while Sdl.poll_event (Some event) do
      handle_event event
    done;

    Sdl.set_render_draw_color r 236 106 13 255 |> ignore;
    Sdl.render_clear r |> ignore;

    let header_tex = render_text r font "INSTRUCTION MANUAL" in
    let header_rect = Sdl.Rect.create ~x:200 ~y:30 ~w:400 ~h:55 in
    Sdl.render_copy r header_tex ~dst:header_rect |> ignore;
    Sdl.destroy_texture header_tex;
    List.iteri
      (fun i line ->
        if line <> " " then begin
          let tex = render_text r font line in
          match Sdl.query_texture tex with
          | Ok (_, _, (real_w, real_h)) ->
              let y = 110 + (i * 35) in
              let rect =
                Sdl.Rect.create ~x:((800 - real_w) / 2) ~y ~w:real_w ~h:real_h
              in
              Sdl.render_copy r tex ~dst:rect |> ignore;
              Sdl.destroy_texture tex
          | Error _ -> Sdl.destroy_texture tex
        end)
      lines;
    draw_button_with_text r font quit.position_x quit.position_y quit.width
      quit.height quit.text;

    Sdl.render_present r;
    Sdl.delay 16l;
    if !current_state = INSTRUCTIONS then loop ()
  in
  loop ()

(* Draws the leaderboard with the given window [w], renderer [r], and [font] *)
let draw_leaderboard_scene (w : Sdl.window) (r : Sdl.renderer)
    (font : Tsdl_ttf.Ttf.font) =
  let rec loop () =
    let event = Sdl.Event.create () in

    while Sdl.poll_event (Some event) do
      handle_event event
    done;

    Sdl.render_clear r |> ignore;
    let clip_area = Sdl.Rect.create ~x:0 ~y:129 ~w:800 ~h:330 in
    Sdl.render_set_clip_rect r (Some clip_area) |> ignore;
    let output = !display_board in
    max_scroll := (List.length output + 3) * 20;
    List.iteri
      (fun i word ->
        let text_tex = render_text r font word in
        match Sdl.query_texture text_tex with
        | Ok (_, _, (real_w, real_h)) ->
            let line_y = 150 + (i * 40) - !scroll_y in
            let text_rect =
              Sdl.Rect.create
                ~x:(400 - (real_w / 2))
                ~y:line_y ~w:real_w ~h:real_h
            in
            Sdl.render_copy r text_tex ~dst:text_rect |> ignore;
            Sdl.destroy_texture text_tex
        | _ -> Sdl.destroy_texture text_tex)
      output;
    Sdl.render_set_clip_rect r None |> ignore;

    let text = render_text r font "Leaderboard" in
    let text_w = 300 in
    let text_h = 69 in
    let rect =
      Sdl.Rect.create
        ~x:(250 + ((300 - text_w) / 2))
        ~y:(50 + ((69 - text_h) / 2))
        ~w:text_w ~h:text_h
    in
    Sdl.render_copy r text ~dst:rect |> ignore;
    Sdl.destroy_texture text;
    draw_button_with_text r font six.position_x six.position_y six.width
      six.height six.text;
    draw_button_with_text r font seven.position_x seven.position_y seven.width
      seven.height seven.text;
    draw_button_with_text r font quit.position_x quit.position_y quit.width
      quit.height quit.text;
    Sdl.set_render_draw_color r 236 106 13 255 |> ignore;
    Sdl.render_present r;
    Sdl.delay 16l;
    if !current_state = LEADERBOARD then loop () else ()
  in
  loop ()
