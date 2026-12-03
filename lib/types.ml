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

(** The sonorants are the nasals, liquids, and semivowels.

    See
    - https://en.wikipedia.org/wiki/Sonorant,
    - https://github.com/cmusphinx/cmudict/blob/master/cmudict.phones,
    - http://web.archive.org/web/20250914143610/https://www.phon.ucl.ac.uk/home/sampa/english.htm
*)
let sonorant : nonvowel -> bool = function
  (* nasals *)
  | M (* as in _mock_ *)
  | N (* _knock_ *)
  | NG (* _thing_ *)
  (* liquids *)
  | R (* _wrong_ *)
  | L (* _long_ *)
  (* semivowels *)
  | W (* _wasp_ *)
  | Y (* _yacht_ *) ->
      true
  | _ -> false

type phone_info = Vowel of (vowel * stress) | Nonvowel of nonvowel
type syllable_parse_info = Phone of phone_info | Syllable_boundary

let mk_vowel v s = Vowel (v, s)
let mk_nonvowel nv = Nonvowel nv
let mk_phone p = Phone p

type word = { text : string; which_variant : int }

type word_parse_info = {
  word : word;
  syllables_flat : syllable_parse_info list;
}

type syllables = { vowel : vowel; stress : stress; phones : phone_info array }
