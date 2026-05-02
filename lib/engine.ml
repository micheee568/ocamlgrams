type table = (string, string) Hashtbl.t
type dictionary = (int * table) list
type secret = string * char list
type guess = secret

(** [read_dict] is a table contained in the file with path [filename].*)
let read_dict (filename : string) : table =
  let tbl = Hashtbl.create 500 in
  BatFile.lines_of filename
  |> BatEnum.iter (fun word ->
      let w = String.lowercase_ascii word in
      Hashtbl.replace tbl w w);
  tbl

(** [to_dictionary] is a dictionary of the four data files *)
let to_dictionary () : dictionary =
  [
    (3, "data/len3.txt");
    (4, "data/len4.txt");
    (5, "data/len5.txt");
    (6, "data/len6.txt");
    (7, "data/len7.txt");
  ]
  |> List.map (fun (len, path) -> (len, read_dict path))

(*[ "data/len3.txt"; "data/len4.txt"; "data/len5.txt"; "data/len6.txt" ]*)
(*List.map (fun str -> (Char.code str.[11] - Char.code '0', read_dict str))*)

(** [random_word] is a random string from [tbl]. *)
let random_word (tbl : table) : string =
  if Hashtbl.length tbl = 0 then failwith "random_word: empty table"
  else BatRandom.choice (BatHashtbl.keys tbl)

(** [get_word] is a random six letter word and a list of its letters NOTE: Need
    to get the game state in this, with word length*)
let get_word (dict : dictionary) (len : int) : secret =
  let fn =
    match len with
    | 6 -> "data/len6_keys.txt"
    | 7 -> "data/len7_keys.txt"
    | _ -> failwith "get_word not valid length"
  in
  let tbl = read_dict fn in
  let word = random_word tbl in
  let chars = BatString.to_list word in
  (word, chars)

(** [valid_length] is if n is between 3 and the game mode length. *)
let valid_length (len : int) (secret_len : int) : bool =
  len > 2 && len <= secret_len

(** [valid_letters] is whether the [g] is a valid configuration of [s]. NOTE:
    Totally could have array be a part of game state so we don't have to remake
    it. *)
let valid_letters (g : guess) (s : secret) : bool =
  let counts = Array.make 26 0 in
  List.iter
    (fun c ->
      let i = Char.code c - Char.code 'a' in
      counts.(i) <- counts.(i) + 1)
    (snd s);
  try
    List.iter
      (fun c ->
        let i = Char.code c - Char.code 'a' in
        if i < 0 || i > 25 then raise Exit;
        
        if counts.(i) = 0 then raise Exit;
        counts.(i) <- counts.(i) - 1)
      (snd g);
    true
  with Exit -> false

(** [is_valid_guess] is a boolean and string explanation pair corresponding to
    whether [s] is valid. Validity is based on whether the word is in the
    dictionaries, and whether [s] is in [dict] and whether [s] uses only letters
    in [secret]. *)
let is_valid_guess (g : guess) (s : secret) (dict : dictionary) : bool * string
    =
  let len = List.length (snd g) in
  let secret_len = String.length (fst s) in
  if not (valid_length len secret_len) then
    (false, Printf.sprintf "words must be between 3 and %d letters" secret_len)
  else if not (valid_letters g s) then
    (false, "not a proper orientation of the given letters")
  else
    let tbl = List.assoc len dict in
    match Hashtbl.find_opt tbl (fst g) with
    | Some _ -> (true, "valid guess")
    | None -> (false, "word is not in our dictionaries")

(** [is_secret] is whether a guess [g] is the same word as the secret [s]. *)
let is_secret (g : guess) (s : secret) : bool = String.equal (fst g) (fst s)

(** [score] is the score associated with guess [g]. *)
let score (g : guess) (s : secret) : int =
  match String.length (fst g) with
  | 3 -> 100
  | 4 -> 400
  | 5 -> 1200
  | 6 -> if is_secret g s then 2100 else 2000
  | 7 -> if is_secret g s then 3300 else 3000
  | _ -> failwith "is_secret invalid guess length"
