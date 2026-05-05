(** A table is a hash table mapping strings to strings. *)
type table = (string, string) Hashtbl.t

(** A dictionary is an association list mapping word lengths to their respective
    tables. *)
type dictionary = (int * table) list

(** A secret is the target word paired with its list of characters. *)
type secret = string * char list

(** A guess is the guessed word and its lsit of characteres characters. *)
type guess = secret

(** Reads a word list from the given filename and returns a table mapping each
    lowercase word to itself. *)
val read_dict : string -> table

(** Builds and returns the full game dictionary from the data files for word
    lengths 3, 4, 5, 6, 7. *)
val to_dictionary : unit -> dictionary

(** Returns a random word from the given table. *)
val random_word : table -> string

(** Returns a random secret word of a given length from the dictionary, along
    with its character list. *)
val get_word : dictionary -> int -> secret

(** Returns true if the given length is between 3 and the secret length
    (inclusive). *)
val valid_length : int -> int -> bool

(** Returns true if every character in the guess can be validly formed using the
    characters of the secret. *)
val valid_letters : guess -> secret -> bool

(** Returns a pair of a boolean and a message indicating whether the guess is a
    valid guess against the secret using the dictionary. *)
val is_valid_guess : guess -> secret -> dictionary -> bool * string

(** Returns true if the guessed word exactly matches the secret word. *)
val is_secret : guess -> secret -> bool

(** Returns the point value for a valid guess. *)
val score : guess -> secret -> int
