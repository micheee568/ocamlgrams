open Tsdl
open Engine

type tile = {
  letter : char;
  mutable position_x : int;
  mutable position_y : int;
  size : int;
}

type game_phase =
  | Playing
  | RoundOver
  | BetweenRounds

type t = {
  phase : game_phase;
  deadline_ms : int32;
  mutable score : int;
  secret : Engine.secret;
  tiles : tile list;
  selected : tile option;
}

let round_duration_ms = 60000l

let initial_state dict : t =
  {
    phase = Playing;
    deadline_ms = Int32.add (Sdl.get_ticks ()) round_duration_ms;
    score = 0;
    secret = Engine.get_word dict;
    tiles = failwith "need to fix";
    selected = None;
  }

(** [tick_timer] transitions phase to RoundOver if the deadline has passed. *)
let tick_timer (gs : t) : t =
  match gs.phase with
  | RoundOver -> gs
  | Playing ->
      if Sdl.get_ticks () >= gs.deadline_ms then { gs with phase = RoundOver }
      else gs
  | BetweenRounds -> failwith "TODO: tick_timer between rounds"

let process_guess (guess_string : string) (dict : Engine.dictionary) (state : t)
    : unit =
  let guess_characters =
    BatString.to_list (String.lowercase_ascii guess_string)
  in
  let guess : Engine.guess = (guess_string, guess_characters) in

  let is_valid = Engine.is_valid_guess guess state.secret dict in
  ()
