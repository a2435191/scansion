open Types

(* Just a place to dump string -> 'a option functions *)

let stress_of_string_opt = function
  | "0" -> Some Zero
  | "1" -> Some One
  | "2" -> Some Two
  | _ -> None

let vowel_of_string_opt = function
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

let nonvowel_of_string_opt = function
  | "B" -> Some B
  | "D" -> Some D
  | "F" -> Some F
  | "G" -> Some G
  | "K" -> Some K
  | "L" -> Some L
  | "M" -> Some M
  | "N" -> Some N
  | "P" -> Some P
  | "R" -> Some R
  | "S" -> Some S
  | "T" -> Some T
  | "V" -> Some V
  | "W" -> Some W
  | "Y" -> Some Y
  | "Z" -> Some Z
  | "CH" -> Some CH
  | "DH" -> Some DH
  | "HH" -> Some HH
  | "JH" -> Some JH
  | "NG" -> Some NG
  | "SH" -> Some SH
  | "TH" -> Some TH
  | "ZH" -> Some ZH
  | _ -> None
