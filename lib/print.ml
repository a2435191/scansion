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

let string_of_stress : stress -> string = function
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
  | Syllable_boundary -> "-"

let string_of_word_info { word; which_variant; phones; comment } =
  let num_string =
    if which_variant = 1 then "" else "(" ^ string_of_int which_variant ^ ")"
  in
  let comment_string =
    match comment with None -> [] | Some c -> [ "# " ^ c ]
  in

  String.concat " "
    (((word ^ num_string) :: "" :: List.map string_of_phone_info phones)
    @ comment_string)
