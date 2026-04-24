open OUnit2
open Final_project_git
open Engine
open Game_state

(* ---------- helpers ---------- *)

let string_of_phase = function
  | Playing -> "Playing"
  | RoundOver -> "RoundOver"
  | BetweenRounds -> "BetweenRounds"

let string_of_result = function
  | Valid p -> "Valid(" ^ string_of_int p ^ ")"
  | Duplicate -> "Duplicate"
  | Invalid msg -> "Invalid(" ^ msg ^ ")"

(* testing game_state logic *)

let test_logic dict =
  [
    ( "test initial state has empty found_words" >:: fun _ ->
      let state = initial_state dict in
      assert_equal [] state.found_words ~printer:(fun _ -> "[]") );
  ]

let make_init_est name dict =
  name >:: fun _ ->
  let state = initial_state dict in
  assert_equal Playing state.phase ~printer:string_of_phase;
  assert_equal 0 state.score ~printer:string_of_int

let test_scoring dict =
  "test_scoring" >:: fun _ ->
  let state = initial_state dict in
  let word, _ = state.secret in
  let result = process_guess word dict state in
  assert_equal (Valid 2100) result ~printer:string_of_result;
  assert_equal 2100 state.score ~printer:string_of_int
