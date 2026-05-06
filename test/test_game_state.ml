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

let dict =
  [
    (3, Engine.read_dict "../data/len3.txt");
    (4, Engine.read_dict "../data/len4.txt");
    (5, Engine.read_dict "../data/len5.txt");
    (6, Engine.read_dict "../data/len6.txt");
    (7, Engine.read_dict "../data/len7.txt");
  ]

let fake_state () =
  {
    phase = Playing;
    deadline_ms = Int32.max_int;
    score = 0;
    found_words = [];
    secret = ("abased", [ 'a'; 'b'; 'a'; 's'; 'e'; 'd' ]);
    tiles =
      [
        { letter = 'a'; position_x = 220; position_y = 100; size = 50 };
        { letter = 'b'; position_x = 280; position_y = 100; size = 50 };
        { letter = 'a'; position_x = 340; position_y = 100; size = 50 };
        { letter = 's'; position_x = 400; position_y = 100; size = 50 };
        { letter = 'e'; position_x = 460; position_y = 100; size = 50 };
        { letter = 'd'; position_x = 520; position_y = 100; size = 50 };
      ];
    selected = None;
  }

let fake_state_7 () =
  {
    phase = Playing;
    deadline_ms = Int32.max_int;
    score = 0;
    found_words = [];
    secret = ("abasing", [ 'a'; 'b'; 'a'; 's'; 'i'; 'n'; 'g' ]);
    tiles =
      [
        { letter = 'a'; position_x = 220; position_y = 100; size = 50 };
        { letter = 'b'; position_x = 280; position_y = 100; size = 50 };
        { letter = 'a'; position_x = 340; position_y = 100; size = 50 };
        { letter = 's'; position_x = 400; position_y = 100; size = 50 };
        { letter = 'i'; position_x = 460; position_y = 100; size = 50 };
        { letter = 'n'; position_x = 520; position_y = 100; size = 50 };
        { letter = 'g'; position_x = 580; position_y = 100; size = 50 };
      ];
    selected = None;
  }

(* ---------- initial_state ---------- *)

let initial_state_tests =
  "initial_state"
  >::: [
         ( "initial phase is Playing" >:: fun _ ->
           let state = fake_state () in
           assert_equal Playing state.phase ~printer:string_of_phase );
         ( "initial score is 0" >:: fun _ ->
           let state = fake_state () in
           assert_equal 0 state.score ~printer:string_of_int );
         ( "initial found_words is empty" >:: fun _ ->
           let state = fake_state () in
           assert_equal [] state.found_words ~printer:(fun _ -> "[]") );
         ( "initial selected is None" >:: fun _ ->
           let state = fake_state () in
           assert_equal None state.selected ~printer:(fun _ -> "None") );
         ( "initial tiles has 6 tiles for word_len 6" >:: fun _ ->
           let state = fake_state () in
           assert_equal 6 (List.length state.tiles) ~printer:string_of_int );
         ( "initial tiles has 7 tiles for word_len 7" >:: fun _ ->
           let state = fake_state_7 () in
           assert_equal 7 (List.length state.tiles) ~printer:string_of_int );
         ( "secret word length matches word_len 6" >:: fun _ ->
           let state = fake_state () in
           let word, _ = state.secret in
           assert_equal 6 (String.length word) ~printer:string_of_int );
         ( "secret word length matches word_len 7" >:: fun _ ->
           let state = fake_state_7 () in
           let word, _ = state.secret in
           assert_equal 7 (String.length word) ~printer:string_of_int );
         ( "tiles all have size 50" >:: fun _ ->
           let state = fake_state () in
           List.iter
             (fun t -> assert_equal 50 t.size ~printer:string_of_int)
             state.tiles );
         ( "deadline_ms is positive" >:: fun _ ->
           let state = fake_state () in
           assert_equal true
             (Int32.compare state.deadline_ms 0l > 0)
             ~printer:string_of_bool );
       ]

(* ---------- get_time_left ---------- *)

let get_time_left_tests =
  "get_time_left"
  >::: [
         ( "state with max deadline has time left" >:: fun _ ->
           let state = fake_state () in
           let t = get_time_left state in
           assert_equal true (t > 0) ~printer:string_of_bool );
         ( "state with past deadline returns 0" >:: fun _ ->
           let state = fake_state () in
           let expired = { state with deadline_ms = 0l } in
           assert_equal 0 (get_time_left expired) ~printer:string_of_int );
       ]

(* ---------- tick_timer ---------- *)

let tick_timer_tests =
  "tick_timer"
  >::: [
         ( "new state is Playing" >:: fun _ ->
           let state = fake_state () in
           let ticked = tick_timer state in
           assert_equal Playing ticked.phase ~printer:string_of_phase );
         ( "passed deadline is RoundOver" >:: fun _ ->
           let state = fake_state () in
           let expired = { state with deadline_ms = 0l } in
           let ticked = tick_timer expired in
           assert_equal RoundOver ticked.phase ~printer:string_of_phase );
         ( "RoundOver stays RoundOver" >:: fun _ ->
           let state = fake_state () in
           let round_over = { state with phase = RoundOver } in
           let ticked = tick_timer round_over in
           assert_equal RoundOver ticked.phase ~printer:string_of_phase );
         ( "BetweenRounds stays BetweenRounds" >:: fun _ ->
           let state = fake_state () in
           let between = { state with phase = BetweenRounds } in
           let ticked = tick_timer between in
           assert_equal BetweenRounds ticked.phase ~printer:string_of_phase );
       ]

(* ---------- process_guess ---------- *)

let process_guess_tests =
  "process_guess"
  >::: [
         ( "guessing the secret word scores 2100" >:: fun _ ->
           let state = fake_state () in
           let word, _ = state.secret in
           let result = process_guess word dict state in
           assert_equal (Valid 2100) result ~printer:string_of_result );
         ( "guessing the secret updates score" >:: fun _ ->
           let state = fake_state () in
           let word, _ = state.secret in
           let _ = process_guess word dict state in
           assert_equal 2100 state.score ~printer:string_of_int );
         ( "guessing the secret adds to found_words" >:: fun _ ->
           let state = fake_state () in
           let word, _ = state.secret in
           let _ = process_guess word dict state in
           assert_equal true
             (List.mem word state.found_words)
             ~printer:string_of_bool );
         ( "duplicate guess returns Duplicate" >:: fun _ ->
           let state = fake_state () in
           let word, _ = state.secret in
           let _ = process_guess word dict state in
           let result = process_guess word dict state in
           assert_equal Duplicate result ~printer:string_of_result );
         ( "duplicate does not increase score" >:: fun _ ->
           let state = fake_state () in
           let word, _ = state.secret in
           let _ = process_guess word dict state in
           let score_before = state.score in
           let _ = process_guess word dict state in
           assert_equal score_before state.score ~printer:string_of_int );
         ( "invalid letters returns Invalid" >:: fun _ ->
           let state = fake_state () in
           let result = process_guess "zzz" dict state in
           match result with
           | Invalid _ -> ()
           | _ -> assert_failure "expected Invalid" );
         ( "too short guess returns Invalid" >:: fun _ ->
           let state = fake_state () in
           let result = process_guess "ab" dict state in
           match result with
           | Invalid _ -> ()
           | _ -> assert_failure "expected Invalid" );
         ( "uppercase guess is treated as lowercase" >:: fun _ ->
           let state = fake_state () in
           let word, _ = state.secret in
           let upper = String.uppercase_ascii word in
           let result = process_guess upper dict state in
           assert_equal (Valid 2100) result ~printer:string_of_result );
       ]

(* ---------- shuffle_tiles ---------- *)

let shuffle_tiles_tests =
  "shuffle_tiles"
  >::: [
         ( "shuffle preserves number of tiles" >:: fun _ ->
           let state = fake_state () in
           let shuffled = shuffle_tiles state.tiles in
           assert_equal (List.length state.tiles) (List.length shuffled)
             ~printer:string_of_int );
         ( "shuffle preserves all letters" >:: fun _ ->
           let state = fake_state () in
           let original_letters =
             List.sort compare (List.map (fun t -> t.letter) state.tiles)
           in
           let shuffled = shuffle_tiles state.tiles in
           let shuffled_letters =
             List.sort compare (List.map (fun t -> t.letter) shuffled)
           in
           assert_equal original_letters shuffled_letters ~printer:(fun lst ->
               String.concat "" (List.map (String.make 1) lst)) );
         ( "shuffle preserves tile positions" >:: fun _ ->
           let state = fake_state () in
           let original_positions =
             List.map (fun t -> (t.position_x, t.position_y)) state.tiles
           in
           let shuffled = shuffle_tiles state.tiles in
           let shuffled_positions =
             List.map (fun t -> (t.position_x, t.position_y)) shuffled
           in
           assert_equal original_positions shuffled_positions ~printer:(fun _ ->
               "positions") );
         ( "shuffle on empty list returns empty list" >:: fun _ ->
           let shuffled = shuffle_tiles [] in
           assert_equal [] shuffled ~printer:(fun _ -> "[]") );
       ]

(* ---------- leaderboard ---------- *)

let leaderboard_tests =
  "leaderboard"
  >::: [
         ( "load_leaderboard 6 returns a non-empty list" >:: fun _ ->
           let board = load_leaderboard 6 in
           assert_equal true (List.length board > 0) ~printer:string_of_bool );
         ( "load_leaderboard 7 returns a non-empty list" >:: fun _ ->
           let board = load_leaderboard 7 in
           assert_equal true (List.length board > 0) ~printer:string_of_bool );
         ( "load_leaderboard 6 has at least 2 header lines" >:: fun _ ->
           let board = load_leaderboard 6 in
           assert_equal true (List.length board >= 2) ~printer:string_of_bool );
         ( "load_leaderboard 7 has at least 2 header lines" >:: fun _ ->
           let board = load_leaderboard 7 in
           assert_equal true (List.length board >= 2) ~printer:string_of_bool );
         ( "sort_leaderboard preserves headers" >:: fun _ ->
           let board =
             [
               "Top scorers for 6 letter mode"; "  "; "alice : 100"; "bob : 200";
             ]
           in
           let sorted = sort_leaderboard board in
           assert_equal "Top scorers for 6 letter mode" (List.nth sorted 0)
             ~printer:(fun s -> s);
           assert_equal "  " (List.nth sorted 1) ~printer:(fun s -> s) );
         ( "sort_leaderboard sorts entries descending" >:: fun _ ->
           let board =
             [
               "Top scorers for 6 letter mode";
               "  ";
               "alice : 100";
               "bob : 500";
               "carol : 300";
             ]
           in
           let sorted = sort_leaderboard board in
           assert_equal "bob : 500" (List.nth sorted 2) ~printer:(fun s -> s);
           assert_equal "carol : 300" (List.nth sorted 3) ~printer:(fun s -> s);
           assert_equal "alice : 100" (List.nth sorted 4) ~printer:(fun s -> s)
         );
         ( "sort_leaderboard with only headers returns unchanged" >:: fun _ ->
           let board = [ "header1"; "header2" ] in
           let sorted = sort_leaderboard board in
           assert_equal board sorted ~printer:(fun _ -> "board") );
         ( "sort_leaderboard with empty list returns empty" >:: fun _ ->
           let sorted = sort_leaderboard [] in
           assert_equal [] sorted ~printer:(fun _ -> "[]") );
         ( "load_leaderboard 6 returns a non-empty list" >:: fun _ ->
           let board = load_leaderboard 6 in
           assert_equal true (List.length board > 0) ~printer:string_of_bool );
         ( "load_leaderboard 7 returns a non-empty list" >:: fun _ ->
           let board = load_leaderboard 7 in
           assert_equal true (List.length board > 0) ~printer:string_of_bool );
         ( "save and reload leaderboard 6 round trips" >:: fun _ ->
           let board = [ "Header 1"; "Header 2"; "alice : 100" ] in
           save_leaderboard 6 board;
           let loaded = load_leaderboard 6 in
           (* Check length first to avoid Failure("nth") *)
           assert_equal 3 (List.length loaded) ~printer:string_of_int;
           assert_equal "alice : 100" (List.nth loaded 2) ~printer:(fun s -> s)
         );
         ( "save and reload leaderboard 7 round trips" >:: fun _ ->
           let board = [ "Header 1"; "Header 2"; "bob : 200" ] in
           save_leaderboard 7 board;
           let loaded = load_leaderboard 7 in
           assert_equal 3 (List.length loaded) ~printer:string_of_int;
           assert_equal "bob : 200" (List.nth loaded 2) ~printer:(fun s -> s) );
         ( "sort_leaderboard preserves headers" >:: fun _ ->
           let board =
             [
               "Top scorers for 6 letter mode"; "  "; "alice : 100"; "bob : 200";
             ]
           in
           let sorted = sort_leaderboard board in
           assert_equal "Top scorers for 6 letter mode" (List.nth sorted 0)
             ~printer:(fun s -> s);
           assert_equal "  " (List.nth sorted 1) ~printer:(fun s -> s) );
         ( "sort_leaderboard sorts entries descending" >:: fun _ ->
           let board =
             [
               "Top scorers for 6 letter mode";
               "  ";
               "alice : 100";
               "bob : 500";
               "carol : 300";
             ]
           in
           let sorted = sort_leaderboard board in
           assert_equal "bob : 500" (List.nth sorted 2) ~printer:(fun s -> s);
           assert_equal "carol : 300" (List.nth sorted 3) ~printer:(fun s -> s);
           assert_equal "alice : 100" (List.nth sorted 4) ~printer:(fun s -> s)
         );
         ( "sort_leaderboard with only headers returns unchanged" >:: fun _ ->
           let board = [ "header1"; "header2" ] in
           let sorted = sort_leaderboard board in
           assert_equal board sorted ~printer:(fun _ -> "board") );
         ( "sort_leaderboard with empty list returns empty" >:: fun _ ->
           let sorted = sort_leaderboard [] in
           assert_equal [] sorted ~printer:(fun _ -> "[]") );
       ]

(* ---------- extract_score ---------- *)

let extract_score_tests =
  "extract_score_indirect"
  >::: [
         ( "sort handles entry with no colon gracefully" >:: fun _ ->
           let board = [ "header1"; "header2"; "nocoon"; "alice : 100" ] in
           let sorted = sort_leaderboard board in
           assert_equal true (List.length sorted = 4) ~printer:string_of_bool );
         ( "sort handles entry with non-numeric score" >:: fun _ ->
           let board = [ "header1"; "header2"; "alice : abc"; "bob : 200" ] in
           let sorted = sort_leaderboard board in
           assert_equal "bob : 200" (List.nth sorted 2) ~printer:(fun s -> s) );
         ( "sort handles negative scores" >:: fun _ ->
           let board = [ "header1"; "header2"; "alice : -50"; "bob : 200" ] in
           let sorted = sort_leaderboard board in
           assert_equal "bob : 200" (List.nth sorted 2) ~printer:(fun s -> s) );
         ( "sort handles equal scores" >:: fun _ ->
           let board = [ "header1"; "header2"; "alice : 100"; "bob : 100" ] in
           let sorted = sort_leaderboard board in
           assert_equal true (List.length sorted = 4) ~printer:string_of_bool );
         ( "sort handles single entry" >:: fun _ ->
           let board = [ "header1"; "header2"; "alice : 100" ] in
           let sorted = sort_leaderboard board in
           assert_equal "alice : 100" (List.nth sorted 2) ~printer:(fun s -> s)
         );
         ( "sort handles many entries" >:: fun _ ->
           let board =
             [
               "header1";
               "header2";
               "a : 10";
               "b : 50";
               "c : 30";
               "d : 80";
               "e : 20";
             ]
           in
           let sorted = sort_leaderboard board in
           assert_equal "d : 80" (List.nth sorted 2) ~printer:(fun s -> s);
           assert_equal "b : 50" (List.nth sorted 3) ~printer:(fun s -> s);
           assert_equal "c : 30" (List.nth sorted 4) ~printer:(fun s -> s) );
       ]

(* ---------- tile fields ---------- *)

let tile_tests =
  "tile_fields"
  >::: [
         ( "tile has correct letter" >:: fun _ ->
           let state = fake_state () in
           let first = List.nth state.tiles 0 in
           assert_equal 'a' first.letter ~printer:(String.make 1) );
         ( "tile has correct position_x" >:: fun _ ->
           let state = fake_state () in
           let first = List.nth state.tiles 0 in
           assert_equal 220 first.position_x ~printer:string_of_int );
         ( "tile has correct position_y" >:: fun _ ->
           let state = fake_state () in
           let first = List.nth state.tiles 0 in
           assert_equal 100 first.position_y ~printer:string_of_int );
         ( "tiles have increasing x positions" >:: fun _ ->
           let state = fake_state () in
           let positions = List.map (fun t -> t.position_x) state.tiles in
           let rec is_increasing = function
             | [] | [ _ ] -> true
             | a :: b :: rest -> a < b && is_increasing (b :: rest)
           in
           assert_equal true (is_increasing positions) ~printer:string_of_bool
         );
       ]

(* ---------- suite ---------- *)

let suite =
  "game_state_tests"
  >::: [
         initial_state_tests;
         get_time_left_tests;
         tick_timer_tests;
         process_guess_tests;
         shuffle_tiles_tests;
         leaderboard_tests;
         extract_score_tests;
         tile_tests;
       ]

let () = run_test_tt_main suite
