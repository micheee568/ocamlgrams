(** A tile represents a single letter displayed on screen. *)
type tile = {
  letter : char;
  mutable position_x : int;
  mutable position_y : int;
  size : int;
}

(** Represents the phase of an active game round. *)
type game_phase =
  | Playing
  | RoundOver
  | BetweenRounds

(** Represents the state of the game. *)
type t = {
  phase : game_phase;
  deadline_ms : int32;
  mutable score : int;
  mutable found_words : string list;
  secret : Engine.secret;
  tiles : tile list;
  selected : tile option;
}

(** The result of processing a player's guess. *)
type guess_result =
  | Valid of int  (** The guess was valid and earned this many points. *)
  | Duplicate  (** The word has already been found. *)
  | Invalid of string  (** The guess was invalid; the string explains why. *)

(** Creates a new game state using a random word of the given length drawn from
    the dictionary. *)
val initial_state : Engine.dictionary -> int -> t

(** Returns the state with its phase set to RoundOver if time has run out,
    otherwise returns it unchanged. *)
val tick_timer : t -> t

(** Checks a guess string with the current state and dictionary, updates the
    score and found words, and returns the corresponding guess result. *)
val process_guess : string -> Engine.dictionary -> t -> guess_result

(** Starts a new round, resetting the timer, found words, and secret word while
    preserving the cumulative score. *)
val reset_round : Engine.dictionary -> t -> int -> t

(** Returns the number of whole seconds remaining before the round ends. *)
val get_time_left : t -> int

(** Returns a new tile list with the same positions but letters randomly
    assorted. *)
val shuffle_tiles : tile list -> tile list

(** Reads the leaderboard from the data folder. If the file doesn't exist, it
    returns the default leaderboard. *)
val load_leaderboard : int -> string list

(** Writes the current leaderboard list to the data folder. *)
val save_leaderboard : int -> string list -> unit

(** Returns the leaderboard with the entry lines sorted in descending order by
    score, preserving the two header lines at the top. *)
val sort_leaderboard : string list -> string list
