open Types

type syllables = { arr : Syllable.t array; word : word }
(** with context *)

type constituent = syllables array
(** One syntactic constituent *)

type line = constituent array

let metrical (l : line) : bool = assert false
