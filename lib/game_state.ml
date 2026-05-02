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
  mutable found_words : string list;
  secret : Engine.secret;
  tiles : tile list;
  selected : tile option;
}
(**[t] represents the state of the game*)

type guess_result =
  | Valid of int
  | Duplicate
  | Invalid of string

let tile_size = 50
let tile_spacing = 60
let x_val = 220
let y_val = 100
let round_duration_ms = 60000l

(**[initial_state] is the initial state of the game when the user first starts
   playing*)
let initial_state (dict : Engine.dictionary) (word_len : int) : t =
  let word, chars = Engine.get_word dict word_len in
  let scrambled = BatList.shuffle chars in

  {
    phase = Playing;
    deadline_ms = Int32.add (Sdl.get_ticks ()) round_duration_ms;
    score = 0;
    found_words = [];
    secret = (word, chars);
    tiles =
      List.mapi
        (fun i c ->
          {
            letter = c;
            position_x = x_val + (i * tile_spacing);
            position_y = y_val;
            size = tile_size;
          })
        scrambled;
    selected = None;
  }

(** [tick_timer] transitions phase to RoundOver if the deadline has passed. *)
let tick_timer (gs : t) : t =
  match gs.phase with
  | Playing ->
      if Sdl.get_ticks () >= gs.deadline_ms then { gs with phase = RoundOver }
      else gs
  | _ -> gs

(** [process_guess] checks if a given guess is valid and updates the score*)
let process_guess (guess_string : string) (dict : Engine.dictionary) (state : t)
    : guess_result =
  let guess_lowercase = String.lowercase_ascii guess_string in

  if List.mem guess_lowercase state.found_words then Duplicate
  else
    let guess_characters = BatString.to_list guess_lowercase in

    let guess : Engine.guess = (guess_lowercase, guess_characters) in

    let is_valid, msg = Engine.is_valid_guess guess state.secret dict in

    if is_valid then begin
      let points = Engine.score guess state.secret in
      state.score <- state.score + points;
      state.found_words <- guess_lowercase :: state.found_words;
      Valid points
    end
    else Invalid msg

(** [reset_round] starts a new round with a new timer and new *)
let reset_round (dict : Engine.dictionary) (state : t) (word_len : int) : t =
  {
    state with
    phase = Playing;
    deadline_ms = Int32.add (Sdl.get_ticks ()) round_duration_ms;
    found_words = [];
    secret = Engine.get_word dict word_len;
    tiles = failwith "TODO: fix this";
    selected = None;
  }

let get_time_left (state : t) : int =
  let difference = Int32.sub state.deadline_ms (Sdl.get_ticks ()) in
  max 0 (Int32.to_int difference / 1000)

let shuffle_tiles (tiles : tile list) : tile list =
  let letters = List.map (fun t -> t.letter) tiles in
  let arr = Array.of_list letters in
  let n = Array.length arr in
  for i = n - 1 downto 1 do
    let j = Random.int (i + 1) in
    let tmp = arr.(i) in
    arr.(i) <- arr.(j);
    arr.(j) <- tmp
  done;
  let shuffled = Array.to_list arr in
  List.map2 (fun t l -> { t with letter = l }) tiles shuffled


(** [get_leaderboard_filename] returns the file path based on word length *)
let get_leaderboard_filename len =
  if len = 6 then "data/leaderboard6.txt"
  else "data/leaderboard7.txt"

(** [default_leaderboard] provides a base list if no save file exists yet *)
let default_leaderboard len =
  if len = 6 then ["Top scorers for 6 letter mode"; "  "]
  else ["Top scorers for 7 letter mode"; "  "]

(** [load_leaderboard] reads the leaderboard from the data folder. 
    If the file doesn't exist, it returns the default leaderboard. *)
let load_leaderboard len =
  let filename = get_leaderboard_filename len in
  try
    let ic = open_in filename in
    let rec read_lines acc =
      try
        let line = input_line ic in
        read_lines (line :: acc)
      with End_of_file ->
        close_in ic;
        List.rev acc
    in
    let lines = read_lines [] in
    if lines = [] then default_leaderboard len else lines
  with Sys_error _ ->
    default_leaderboard len

(** [save_leaderboard] writes the current leaderboard list to the data folder. *)
let save_leaderboard len board =
  let filename = get_leaderboard_filename len in
  try
    let oc = open_out filename in
    List.iter (fun line -> output_string oc (line ^ "\n")) board;
    close_out oc
  with Sys_error e ->
    print_endline ("Failed to save leaderboard: " ^ e)

(** [extract_score] gets the integer score from a string like "Name : 100" *)
let extract_score entry =
  match List.rev (String.split_on_char ':' entry) with
  | score_str :: _ -> (
      try int_of_string (String.trim score_str)
      with Failure _ -> -1 
    )
  | [] -> -1

(** [sort_leaderboard] ignores the first two header lines, sorts the rest descending, and recombines them *)
let sort_leaderboard board =
  match board with
  | header1 :: header2 :: entries ->
      let sorted_entries = 
        List.sort (fun a b -> compare (extract_score b) (extract_score a)) entries
      in
      header1 :: header2 :: sorted_entries
  | _ -> board