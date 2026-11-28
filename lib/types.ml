(** All the phones marked as "vowel" in cmudict.phones. Important for our
    purposes is that they can take a stress *)
type vowel =
  | AA
  | AE
  | AH
  | AO
  | AW
  | AY
  | EH
  | ER
  | EY
  | IH
  | IY
  | OW
  | OY
  | UH
  | UW

(** Vowel stress *)
type stress = Zero | One | Two

(** All the phones not marked as "vowel" in cmudict.phones, including
    semivowels. They don't take a stress *)
type nonvowel =
  | B
  | CH
  | D
  | DH
  | F
  | G
  | HH
  | JH
  | K
  | L
  | M
  | N
  | NG
  | P
  | R
  | S
  | SH
  | T
  | TH
  | V
  | W
  | Y
  | Z
  | ZH

type phone_info = Vowel of (vowel * stress) | Nonvowel of nonvowel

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

let vowel_of_string : string -> vowel option = function
  | "AA" -> Some AA
  | "AE" -> Some AE
  | "AH" -> Some AH
  | "AO" -> Some AO
  | "AW" -> Some AW
  | "AY" -> Some AY
  | "EH" -> Some EH
  | "ER" -> Some ER
  | "EY" -> Some EY
  | "IH" -> Some IH
  | "IY" -> Some IY
  | "OW" -> Some OW
  | "OY" -> Some OY
  | "UH" -> Some UH
  | "UW" -> Some UW
  | _ -> None

let string_of_stress : stress -> string = function
  | Zero -> "0"
  | One -> "1"
  | Two -> "2"

let stress_of_string : string -> stress option = function
  | "0" -> Some Zero
  | "1" -> Some One
  | "2" -> Some Two
  | _ -> None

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

let nonvowel_of_string : string -> nonvowel option = function
  | "B" -> Some B
  | "CH" -> Some CH
  | "D" -> Some D
  | "DH" -> Some DH
  | "F" -> Some F
  | "G" -> Some G
  | "HH" -> Some HH
  | "JH" -> Some JH
  | "K" -> Some K
  | "L" -> Some L
  | "M" -> Some M
  | "N" -> Some N
  | "NG" -> Some NG
  | "P" -> Some P
  | "R" -> Some R
  | "S" -> Some S
  | "SH" -> Some SH
  | "T" -> Some T
  | "TH" -> Some TH
  | "V" -> Some V
  | "W" -> Some W
  | "Y" -> Some Y
  | "Z" -> Some Z
  | "ZH" -> Some ZH
  | _ -> None
