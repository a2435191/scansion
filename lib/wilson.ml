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

(** Convert a phone to a CMU phone *)
let convert_phone : phone -> (Types.nonvowel, Types.vowel) Either.t list =
  let open Types in
  function
  | A -> [ Right AE ]
  | AH -> [ Right AA ]
  | AI -> [ Right AY ]
  | AW -> [ Right AA ]
  | AY -> [ Right EY ]
  | DEW -> [ Left D; Right UW ]
  | E -> [ Right EH ]
  | EE -> [ Right IY ]
  | EHR -> [ Right EH; Left R ]
  | ER -> [ Right ER ]
  | EU -> [ Right UH ] (* different from "lurk" in the CMU dict *)
  | G -> [ Left G ]
  | I -> [ Right IH ]
  | J -> [ Right OW ]
  | K -> [ Left K ]
  | O -> [ Right AA ]
  | OH -> [ Right OW ]
  | OO -> [ Right UW ]
  | OR -> [ Right AO ]
  | OW -> [ Right AW ]
  | OY -> [ Right OY ]
  | S -> [ Left S ]
  | TS -> [ Left T; Left S ]
  | U -> [ Right AH ]
  | UR -> [ Right ER ]
  | YOU -> [ Right UW ]
  | ZH -> [ Left ZH ]

let vowel_of_phone p : Types.vowel option =
  List.find_map Either.find_right (convert_phone p)

let phone_of_str_opt = function
  | "ah" -> Some AH
  | "ai" -> Some AI
  | "aw" -> Some AW
  | "ay" -> Some AY
  | "a" -> Some A (* parse prefixes last *)
  | "dew" -> Some DEW
  | "ee" -> Some EE
  | "ehr" -> Some EHR
  | "er" -> Some ER
  | "eu" -> Some EU
  | "e" -> Some E
  | "g" -> Some G
  | "i" -> Some I
  | "j" -> Some J
  | "k" -> Some K
  | "oh" -> Some OH
  | "oo" -> Some OO
  | "or" -> Some OR
  | "ow" -> Some OW
  | "oy" -> Some OY
  | "o" -> Some O
  | "s" -> Some S
  | "ts" -> Some TS
  | "ur" -> Some UR
  | "u" -> Some U
  | "you" -> Some YOU
  | "zh" -> Some ZH
  | _ -> None

type syllable = { phones : phone list; stressed : bool }

let convert_syllable { phones; stressed } : Syllable.t =
  let open Types in
  let vowel_so_far = ref None in
  let phones =
    phones
    |> List.concat_map (fun phone ->
        convert_phone phone
        |> List.map (function
          | Either.Left nv -> Nonvowel nv
          | Either.Right v ->
              if Option.is_some !vowel_so_far then
                failwith "convert_syllable: two vowels in the same syllable";
              vowel_so_far := Some v;
              Vowel (v, if stressed then One else Zero)))
    |> Array.of_list
  in
  let vowel =
    match !vowel_so_far with
    | None -> failwith "convert_syllable: no vowel found"
    | Some v -> v
  in
  { vowel; stress = (if stressed then Stressed else Unstressed); phones }

open Parser.Notation
open Parser

let parse_phone =
  bind_with_fn (next 1) phone_of_str_opt ~name:"parse_phone <1>"
  ||| bind_with_fn (next 2) phone_of_str_opt ~name:"parse_phone <2>"
  ||| bind_with_fn (next 3) phone_of_str_opt ~name:"parse_phone <3>"

let parse_syllable =
  let* phones = many1 parse_phone in
  let* stressed = is_ok (expect_char '`') in
  pure { phones; stressed }

let parse_syllables =
  let* hd = parse_syllable in
  let* tl = many (expect_char '-' >>= fun () -> parse_syllable) in
  pure (hd :: tl)

let parse_line =
  let* word =
    nonempty_word (function 'a' .. 'z' | 'A' .. 'Z' -> true | _ -> false)
  in
  let* () = expect " : (" in
  let* sylls = parse_syllables in
  let* () = expect_char ')' in
  pure (word, sylls)
