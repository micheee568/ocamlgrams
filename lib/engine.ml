type table = (string, string option) Hashtbl.t
type dictionary = (int * table) list
type secret = string * char list

(** [read_dict] is a table contained in the file with path [filename].*)
let read_dict (filename : string) : table =
  let tbl = Hashtbl.create 500 in
  BatFile.lines_of filename
  |> BatEnum.iter (fun word -> Hashtbl.replace tbl word (Some word));
  tbl

(** [to_dictionary] is a dictionary of the four data files *)
let to_dictionary () : dictionary =
  [
    "../data/len3.txt";
    "../data/len4.txt";
    "../data/len5.txt";
    "../data/len6.txt";
  ]
  |> List.map (fun str -> (Char.code str.[11] - Char.code '0', read_dict str))

(** [random_word] is a random string from [tbl]*)
let random_word (tbl : table) : string =
  if Hashtbl.length tbl = 0 then failwith "random_word: empty table"
  else BatRandom.choice (BatHashtbl.keys tbl)

(** [get_word] is a random six letter word and a list of its letters *)
let get_word (dict : dictionary) : secret =
  let tbl = List.assoc 6 dict in
  let word = random_word tbl in
  let chars = BatString.to_list word in
  (word, chars)
