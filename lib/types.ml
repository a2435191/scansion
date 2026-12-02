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

let mk_vowel v s = Vowel (v, s)
let mk_nonvowel nv = Nonvowel nv

type word_info = {
  word : string;
  which_variant : int;
  rev_phones : phone_info list;
  comment : string option;
}
