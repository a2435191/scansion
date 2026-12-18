open Types

let string_of_vowel : vowel -> string = function
  | AA -> "AA"
  | AE -> "AE"
  | AH -> "AH"
  | AO -> "AO"
  | AW -> "AW"
  | AY -> "AY"
  | EH -> "EH"
  | ER -> "ER"
  | EY -> "EY"
  | IH -> "IH"
  | IY -> "IY"
  | OW -> "OW"
  | OY -> "OY"
  | UH -> "UH"
  | UW -> "UW"

let string_of_stress : parsed_stress -> string = function
  | Zero -> "0"
  | One -> "1"
  | Two -> "2"

let string_of_nonvowel : nonvowel -> string = function
  | B -> "B"
  | CH -> "CH"
  | D -> "D"
  | DH -> "DH"
  | F -> "F"
  | G -> "G"
  | HH -> "HH"
  | JH -> "JH"
  | K -> "K"
  | L -> "L"
  | M -> "M"
  | N -> "N"
  | NG -> "NG"
  | P -> "P"
  | R -> "R"
  | S -> "S"
  | SH -> "SH"
  | T -> "T"
  | TH -> "TH"
  | V -> "V"
  | W -> "W"
  | Y -> "Y"
  | Z -> "Z"
  | ZH -> "ZH"

let string_of_phone_info : phone_info -> string = function
  | Nonvowel nv -> string_of_nonvowel nv
  | Vowel (v, stress) -> string_of_vowel v ^ string_of_stress stress

let string_of_syllable_parse_info : syllable_parse_info -> string = function
  | Phone p -> string_of_phone_info p
  | Syllable_boundary -> "-"

let string_of_syllable_parse_infos syllables_flat =
  String.concat " " (List.map string_of_syllable_parse_info syllables_flat)

let string_of_word { text; which_variant } =
  if which_variant = 1 then text
  else text ^ "(" ^ string_of_int which_variant ^ ")"

let string_of_word_parse_info { word; syllables_flat } =
  string_of_word word ^ "  " ^ string_of_syllable_parse_infos syllables_flat

let print_syllable (syll : Syllable.t) =
  String.concat "-" Array.(to_list (map string_of_phone_info syll.phones))

let print_syllables sylls =
  String.concat " | " Array.(to_list (map print_syllable sylls))

(** Generic printing functions *)

let print_array f arr =
  if Array.length arr = 0 then "[||]"
  else "[| " ^ String.concat "; " Array.(to_list (map f arr)) ^ " |]"

let print_string s = "\"" ^ String.escaped s ^ "\""

let print_list f = function
  | [] -> "[]"
  | l -> "[ " ^ String.concat "; " (List.map f l) ^ " ]"
