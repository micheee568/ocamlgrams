open OUnit2
open Final_project_git
open Engine

(* ---------- helpers ---------- *)

let test_data_path = "../data/test.txt"

(** Build a [secret] from a lowercase string. Lowercase here because
    [valid_letters] indexes into a 26-slot array starting at 'a', so uppercase
    input would produce negative indices. *)
let mk_secret (s : string) : secret =
  let lower = String.lowercase_ascii s in
  (lower, BatString.to_list lower)

let mk_guess = mk_secret

let test_dict () : dictionary =
  [
    (3, Hashtbl.create 1);
    (4, Hashtbl.create 1);
    (5, Hashtbl.create 1);
    (6, read_dict test_data_path);
  ]

(* ---------- valid_length with secret word being length 6---------- *)

let valid_length_6_tests =
  "valid_length"
  >::: [
         ( "len 2 is invalid" >:: fun _ ->
           assert_equal false (valid_length 2 6) ~printer:string_of_bool );
         ( "len 3 is valid" >:: fun _ ->
           assert_equal true (valid_length 3 6) ~printer:string_of_bool );
         ( "len 4 is valid" >:: fun _ ->
           assert_equal true (valid_length 4 6) ~printer:string_of_bool );
         ( "len 5 is valid" >:: fun _ ->
           assert_equal true (valid_length 5 6) ~printer:string_of_bool );
         ( "len 6 is valid" >:: fun _ ->
           assert_equal true (valid_length 6 6) ~printer:string_of_bool );
         ( "len 7 is invalid" >:: fun _ ->
           assert_equal false (valid_length 7 6) ~printer:string_of_bool );
         ( "len 0 is invalid" >:: fun _ ->
           assert_equal false (valid_length 0 6) ~printer:string_of_bool );
         ( "negative len is invalid" >:: fun _ ->
           assert_equal false (valid_length (-1) 6) ~printer:string_of_bool );
       ]

(* ---------- valid_length with secret word being length 7---------- *)
let valid_length_7_tests =
  "valid_length"
  >::: [
         ( "len 2 is invalid" >:: fun _ ->
           assert_equal false (valid_length 2 7) ~printer:string_of_bool );
         ( "len 3 is valid" >:: fun _ ->
           assert_equal true (valid_length 3 7) ~printer:string_of_bool );
         ( "len 4 is valid" >:: fun _ ->
           assert_equal true (valid_length 4 7) ~printer:string_of_bool );
         ( "len 5 is valid" >:: fun _ ->
           assert_equal true (valid_length 5 7) ~printer:string_of_bool );
         ( "len 6 is valid" >:: fun _ ->
           assert_equal true (valid_length 6 7) ~printer:string_of_bool );
         ( "len 7 is valid" >:: fun _ ->
           assert_equal true (valid_length 7 7) ~printer:string_of_bool );
         ( "len 0 is invalid" >:: fun _ ->
           assert_equal false (valid_length 0 7) ~printer:string_of_bool );
         ( "negative len is invalid" >:: fun _ ->
           assert_equal false (valid_length (-1) 7) ~printer:string_of_bool );
       ]

(* ---------- valid_letters ---------- *)

(* Secret "abased" has letters: a, b, a, s, e, d -> counts: a=2, b=1, s=1, e=1,
   d=1 *)

let valid_letters_tests =
  "valid_letters"
  >::: [
         ( "guess equals secret is valid" >:: fun _ ->
           let s = mk_secret "abased" in
           assert_equal true (valid_letters s s) ~printer:string_of_bool );
         ( "shorter subset is valid" >:: fun _ ->
           let s = mk_secret "abased" in
           let g = mk_guess "bead" in
           assert_equal true (valid_letters g s) ~printer:string_of_bool );
         ( "single letter subset is valid" >:: fun _ ->
           let s = mk_secret "abased" in
           let g = mk_guess "a" in
           assert_equal true (valid_letters g s) ~printer:string_of_bool );
         ( "empty guess is valid" >:: fun _ ->
           let s = mk_secret "abased" in
           let g = mk_guess "" in
           assert_equal true (valid_letters g s) ~printer:string_of_bool );
         ( "using both a's is valid" >:: fun _ ->
           let s = mk_secret "abased" in
           let g = mk_guess "aba" in
           assert_equal true (valid_letters g s) ~printer:string_of_bool );
         ( "using three a's is invalid (only 2 in secret)" >:: fun _ ->
           let s = mk_secret "abased" in
           let g = mk_guess "aaa" in
           assert_equal false (valid_letters g s) ~printer:string_of_bool );
         ( "using two b's is invalid (only 1 in secret)" >:: fun _ ->
           let s = mk_secret "abased" in
           let g = mk_guess "bb" in
           assert_equal false (valid_letters g s) ~printer:string_of_bool );
         ( "letter not in secret is invalid" >:: fun _ ->
           let s = mk_secret "abased" in
           let g = mk_guess "z" in
           assert_equal false (valid_letters g s) ~printer:string_of_bool );
         ( "partially-valid guess with one bad letter is invalid" >:: fun _ ->
           let s = mk_secret "abased" in
           let g = mk_guess "bedz" in
           assert_equal false (valid_letters g s) ~printer:string_of_bool );
         ( "triple-letter secret allows triple guess" >:: fun _ ->
           let s = mk_secret "aahing" in
           (* a=2, h=1, i=1, n=1, g=1 *)
           let g = mk_guess "aah" in
           assert_equal true (valid_letters g s) ~printer:string_of_bool );
         ( "guessing more of a repeated letter than available is invalid"
         >:: fun _ ->
           let s = mk_secret "aahing" in
           let g = mk_guess "aaa" in
           assert_equal false (valid_letters g s) ~printer:string_of_bool );
         ( "aarrgh allows two a's and two r's" >:: fun _ ->
           let s = mk_secret "aarrgh" in
           let g = mk_guess "aarr" in
           assert_equal true (valid_letters g s) ~printer:string_of_bool );
         ( "aarrgh disallows three r's" >:: fun _ ->
           let s = mk_secret "aarrgh" in
           let g = mk_guess "rrr" in
           assert_equal false (valid_letters g s) ~printer:string_of_bool );
         ( "abacus: guess uses all letters in different order" >:: fun _ ->
           let s = mk_secret "abacus" in
           let g = mk_guess "scuaba" in
           assert_equal true (valid_letters g s) ~printer:string_of_bool );
         ( "secret does not mutate across calls" >:: fun _ ->
           (* valid_letters rebuilds counts each call, so calling twice on the
              same secret must give consistent results. *)
           let s = mk_secret "abased" in
           let g = mk_guess "bead" in
           let _ = valid_letters g s in
           assert_equal true (valid_letters g s) ~printer:string_of_bool );
       ]

(* ---------- read_dict ---------- *)

let read_dict_tests =
  "read_dict"
  >::: [
         ( "reads all 10 words from test.txt" >:: fun _ ->
           let tbl = read_dict test_data_path in
           assert_equal 10 (Hashtbl.length tbl) ~printer:string_of_int );
         ( "AAHING is present" >:: fun _ ->
           let tbl = read_dict test_data_path in
           assert_equal true (Hashtbl.mem tbl "aahing") ~printer:string_of_bool
         );
         ( "ABASED is present" >:: fun _ ->
           let tbl = read_dict test_data_path in
           assert_equal true (Hashtbl.mem tbl "abased") ~printer:string_of_bool
         );
         ( "ABACUS is present" >:: fun _ ->
           let tbl = read_dict test_data_path in
           assert_equal true (Hashtbl.mem tbl "abacus") ~printer:string_of_bool
         );
         ( "uppercase abased is NOT present (file is lowercase)" >:: fun _ ->
           let tbl = read_dict test_data_path in
           assert_equal false (Hashtbl.mem tbl "ABASED") ~printer:string_of_bool
         );
         ( "made-up word is not present" >:: fun _ ->
           let tbl = read_dict test_data_path in
           assert_equal false (Hashtbl.mem tbl "ZZZZZZ") ~printer:string_of_bool
         );
       ]

(* ---------- is_valid_guess ---------- *)

let mk_mixed (word : string) : guess =
  let lower = String.lowercase_ascii word in
  (lower, BatString.to_list lower)

let is_valid_guess_tests =
  "is_valid_guess"
  >::: [
         ( "length too short -> rejected with length message" >:: fun _ ->
           let dict = test_dict () in
           let s = mk_mixed "ABASED" in
           let g = mk_mixed "AB" in
           let ok, msg = is_valid_guess g s dict in
           assert_equal false ok ~printer:string_of_bool;
           assert_equal "Words must be between 3 and 6 letters." msg
             ~printer:(fun s -> s) );
         ( "length too long -> rejected with length message" >:: fun _ ->
           let dict = test_dict () in
           let s = mk_mixed "ABASED" in
           let g = mk_mixed "ABASEDX" in
           let ok, msg = is_valid_guess g s dict in
           assert_equal false ok ~printer:string_of_bool;
           assert_equal "Words must be between 3 and 6 letters." msg
             ~printer:(fun s -> s) );
         ( "uses letter not in secret -> rejected with orientation message"
         >:: fun _ ->
           let dict = test_dict () in
           let s = mk_mixed "ABASED" in
           (* secret letters: a,b,s,e,d; "zzz" has no overlap *)
           let g = mk_mixed "ZZZ" in
           let ok, msg = is_valid_guess g s dict in
           assert_equal false ok ~printer:string_of_bool;
           assert_equal "Not a proper orientation of the given letters." msg
             ~printer:(fun s -> s) );
         ( "valid letters but not a real word -> rejected with dict message"
         >:: fun _ ->
           let dict = test_dict () in
           let s = mk_mixed "ABASED" in
           (* "bad" uses only secret letters and is 3 chars, but is not in our
              tiny test.txt dictionary. *)
           let g = mk_mixed "BAD" in
           let ok, msg = is_valid_guess g s dict in
           assert_equal false ok ~printer:string_of_bool;
           assert_equal "Word is not in our dictionaries." msg
             ~printer:(fun s -> s) );
         ( "fully valid guess -> accepted" >:: fun _ ->
           let dict = test_dict () in
           (* Secret has to cover every letter in ABACUS for the valid_letters
              check: a,b,a,c,u,s. Use ABACUS itself as its own secret. *)
           let s = mk_mixed "ABACUS" in
           let g = mk_mixed "ABACUS" in
           let ok, msg = is_valid_guess g s dict in
           assert_equal true ok ~printer:string_of_bool;
           assert_equal "valid guess" msg ~printer:(fun s -> s) );
       ]

(* ---------- is_secret ---------- *)

let is_secret_tests =
  "is_secret"
  >::: [
         ( "guess matches secret -> true" >:: fun _ ->
           let s = mk_secret "abased" in
           let g = mk_guess "abased" in
           assert_equal true (is_secret g s) ~printer:string_of_bool );
         ( "guess does not match secret -> false" >:: fun _ ->
           let s = mk_secret "abased" in
           let g = mk_guess "abacus" in
           assert_equal false (is_secret g s) ~printer:string_of_bool );
         ( "shorter word is not secret -> false" >:: fun _ ->
           let s = mk_secret "abased" in
           let g = mk_guess "aba" in
           assert_equal false (is_secret g s) ~printer:string_of_bool );
         ( "empty string is not secret -> false" >:: fun _ ->
           let s = mk_secret "abased" in
           let g = mk_guess "" in
           assert_equal false (is_secret g s) ~printer:string_of_bool );
       ]

(* ---------- score ---------- *)

let score_tests =
  "score"
  >::: [
         ( "3 letter word scores 100" >:: fun _ ->
           let s = mk_secret "abased" in
           let g = mk_guess "aba" in
           assert_equal 100 (score g s) ~printer:string_of_int );
         ( "4 letter word scores 400" >:: fun _ ->
           let s = mk_secret "abased" in
           let g = mk_guess "bead" in
           assert_equal 400 (score g s) ~printer:string_of_int );
         ( "5 letter word scores 1200" >:: fun _ ->
           let s = mk_secret "abased" in
           let g = mk_guess "based" in
           assert_equal 1200 (score g s) ~printer:string_of_int );
         ( "6 letter non-secret scores 2000" >:: fun _ ->
           let s = mk_secret "aarrgh" in
           let g = mk_guess "abacus" in
           assert_equal 2000 (score g s) ~printer:string_of_int );
         ( "6 letter secret scores 2200" >:: fun _ ->
           let s = mk_secret "abased" in
           let g = mk_guess "abased" in
           assert_equal 2200 (score g s) ~printer:string_of_int );
         ( "7 letter non-secret scores 3000" >:: fun _ ->
           let s = mk_secret "aarrghh" in
           let g = mk_guess "abacuss" in
           assert_equal 3000 (score g s) ~printer:string_of_int );
         ( "7 letter secret scores 3500" >:: fun _ ->
           let s = mk_secret "abasing" in
           let g = mk_guess "abasing" in
           assert_equal 3500 (score g s) ~printer:string_of_int );
       ]

(* ---------- random_word ---------- *)

let random_word_tests =
  "random_word"
  >::: [
         ( "returns a string from the table" >:: fun _ ->
           let tbl = read_dict test_data_path in
           let word = random_word tbl in
           assert_equal true (Hashtbl.mem tbl word) ~printer:string_of_bool );
         ( "returns a non-empty string" >:: fun _ ->
           let tbl = read_dict test_data_path in
           let word = random_word tbl in
           assert_equal true (String.length word > 0) ~printer:string_of_bool );
         ( "random_word on empty table raises Failure" >:: fun _ ->
           let tbl = Hashtbl.create 0 in
           assert_raises (Failure "random_word: empty table") (fun () ->
               random_word tbl) );
       ]

(* ---------- suite ---------- *)

let suite =
  "word_game_tests"
  >::: [
         valid_length_6_tests;
         valid_length_7_tests;
         valid_letters_tests;
         read_dict_tests;
         is_valid_guess_tests;
         is_secret_tests;
         score_tests;
         random_word_tests;
       ]

let () = run_test_tt_main suite
