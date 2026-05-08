type table = (string, string) Hashtbl.t
type dictionary = (int * table) list
type secret = string * char list
type guess = secret

(* Returns a table contained in the file with path [filename].*)
let read_dict (filename : string) : table =
  let tbl = Hashtbl.create 500 in
  BatFile.lines_of filename
  |> BatEnum.iter (fun word ->
      let w = String.lowercase_ascii word in
      Hashtbl.replace tbl w w);
  tbl

(* Returns a dictionary of the five data files *)
let to_dictionary () : dictionary =
  [
    (3, "data/len3.txt");
    (4, "data/len4.txt");
    (5, "data/len5.txt");
    (6, "data/len6.txt");
    (7, "data/len7.txt");
  ]
  |> List.map (fun (len, path) -> (len, read_dict path))

(* Returns a random string from the table. *)
let random_word (tbl : table) : string =
  if Hashtbl.length tbl = 0 then failwith "random_word: empty table"
  else BatRandom.choice (BatHashtbl.keys tbl)

(* Returns a random six letter word and a list of its letters*)
let get_word (dict : dictionary) (len : int) : secret =
  let fn =
    match len with
    | 6 -> "data/len6_keys_filtered.txt"
    | 7 -> "data/len7_keys_filtered.txt"
    | _ -> failwith "get_word not valid length"
  in
  let tbl = read_dict fn in
  let word = random_word tbl in
  let chars = BatString.to_list word in
  (word, chars)

(* Checks if length is between 3 and the game mode length. *)
let valid_length (len : int) (secret_len : int) : bool =
  len > 2 && len <= secret_len

(** Checks whether the the guess is a valid configuration of secret word.*)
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

(** Returns a pair of a boolean and a message indicating whether the guess is a
    valid guess against the secret using the dictionary. *)
let is_valid_guess (g : guess) (s : secret) (dict : dictionary) : bool * string
    =
  let len = List.length (snd g) in
  let secret_len = String.length (fst s) in
  if not (valid_length len secret_len) then
    (false, Printf.sprintf "Words must be between 3 and %d letters." secret_len)
  else if not (valid_letters g s) then
    (false, "Not a proper orientation of the given letters.")
  else
    let tbl = List.assoc len dict in
    match Hashtbl.find_opt tbl (fst g) with
    | Some _ -> (true, "valid guess")
    | None -> (false, "Word is not in our dictionaries.")

(* Checks whether a guess is the same word as the secret. *)
let is_secret (g : guess) (s : secret) : bool = String.equal (fst g) (fst s)

(* Returns the score associated with guess. *)
let score (g : guess) (s : secret) : int =
  match String.length (fst g) with
  | 3 -> 100
  | 4 -> 400
  | 5 -> 1200
  | 6 -> if is_secret g s then 2200 else 2000
  | 7 -> if is_secret g s then 3500 else 3000
  | _ -> failwith "is_secret invalid guess length"
