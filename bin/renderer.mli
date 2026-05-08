(** Represents the possible states of the game. *)
type game_state =
  | START_SCREEN
  | GAME_MODE
  | GAMEPLAY
  | GAME_END
  | LEADERBOARD
  | INSTRUCTIONS

(** A button with a label, position, dimensions, and a click handler. *)
type button = {
  text : string;
  position_x : int;
  position_y : int;
  width : int;
  height : int;
  on_click : unit -> unit;
}

(** The current screen being displayed. *)
val current_state : game_state ref

(** The text the player has typed so far. *)
val user_input : string ref

(** The current word length mode (6 or 7). *)
val word_length : int ref

(** The active dictionary. *)
val global_dict : Final_project_git.Engine.dictionary ref

(** The active game backend reference. *)
val global_backend : Final_project_git.Game_state.t ref option ref

(** Stores the dictionary and backend reference. *)
val setup_engine :
  Final_project_git.Engine.dictionary ->
  Final_project_git.Game_state.t ref ->
  unit

(** Runs the start-screen render loop until the state changes away from
    START_SCREEN. *)
val draw_start_scene :
  Tsdl.Sdl.window -> Tsdl.Sdl.renderer -> Tsdl_ttf.Ttf.font -> unit

(** Runs the mode-selection render loop until the state changes away from
    GAME_MODE. *)
val draw_choose_game_mode_scene :
  Tsdl.Sdl.window -> Tsdl.Sdl.renderer -> Tsdl_ttf.Ttf.font -> unit

(** Runs the main gameplay render loop until the state changes away from
    GAMEPLAY. *)
val draw_game_scene :
  Tsdl.Sdl.window -> Tsdl.Sdl.renderer -> Tsdl_ttf.Ttf.font -> unit

(** Runs the game-over render loop until the state changes away from GAME_END.
*)
val draw_end_game_scene :
  Tsdl.Sdl.window -> Tsdl.Sdl.renderer -> Tsdl_ttf.Ttf.font -> unit

(** Runs the leaderboard render loop until the state changes away from
    LEADERBOARD. *)
val draw_leaderboard_scene :
  Tsdl.Sdl.window -> Tsdl.Sdl.renderer -> Tsdl_ttf.Ttf.font -> unit

(** Runs the instructions render loop until the state changes away from
    INSTRUCTIONS. *)
val draw_instructions_scene :
  Tsdl.Sdl.window -> Tsdl.Sdl.renderer -> Tsdl_ttf.Ttf.font -> unit
