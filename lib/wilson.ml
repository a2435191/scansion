(* Parse Wilson's pronunciation key and convert it to CMUDict format *)

(** Emily Wilson's pronunciation key *)
type phone =
  | A  (** a as in cat *)
  | AH  (** ah as in father *)
  | AI  (** ai as in light *)
  | AW  (** aw as in raw *)
  | AY  (** ay as in day *)
  | DEW  (** dew as in dew *)
  | E  (** e as in pet *)
  | EE  (** ee as in street *)
  | EHR  (** ehr as in air *)
  | ER  (** er as in bird *)
  | EU  (** eu as in lurk *)
  | G  (** g as in good *)
  | I  (** i as in sit *)
  | J  (** j as in joke *)
  | K  (** k as in kite *)
  | O  (** o as in pot *)
  | OH  (** oh as in no *)
  | OO  (** oo as in boot *)
  | OR  (** or as in bore *)
  | OW  (** ow as in now *)
  | OY  (** oy as in toy *)
  | S  (** s as in mess *)
  | TS  (** ts as in ants *)
  | U  (** u as in us *)
  | UR  (** ur as in sir *)
  | YOU  (** you as in you *)
  | ZH  (** zh as in vision *)

let phone_of_str_opt = function
  | "AH" -> Some AH
  | "AI" -> Some AI
  | "AW" -> Some AW
  | "AY" -> Some AY
  | "A" -> Some A (* parse prefixes last *)
  | "DEW" -> Some DEW
  | "EE" -> Some EE
  | "EHR" -> Some EHR
  | "ER" -> Some ER
  | "EU" -> Some EU
  | "E" -> Some E
  | "G" -> Some G
  | "I" -> Some I
  | "J" -> Some J
  | "K" -> Some K
  | "OH" -> Some OH
  | "OO" -> Some OO
  | "OR" -> Some OR
  | "OW" -> Some OW
  | "OY" -> Some OY
  | "O" -> Some O
  | "S" -> Some S
  | "TS" -> Some TS
  | "UR" -> Some UR
  | "U" -> Some U
  | "YOU" -> Some YOU
  | "ZH" -> Some ZH
  | _ -> None

type syllable = { phones : phone list; stressed : bool }

open Parser.Notation
open Parser

let parse_phone : phone Parser.t =
  bind_with_fn (next 1) phone_of_str_opt ~name:"parse_phone <1>"
  ||| bind_with_fn (next 2) phone_of_str_opt ~name:"parse_phone <2>"
  ||| bind_with_fn (next 3) phone_of_str_opt ~name:"parse_phone <3>"

let parse_syllable : syllable Parser.t =
  let* phones = many1 parse_phone in
  let* stressed = is_ok (expect_char '`') in
  pure { phones; stressed }
