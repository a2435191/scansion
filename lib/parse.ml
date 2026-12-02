open Types
open Parser
open Parser.Notation

let parse_stress : stress Parser.t =
  bind_with_fn (next 1)
    (function
      | "0" -> Some Zero | "1" -> Some One | "2" -> Some Two | _ -> None)
    ~name:"<inside parse_stress>"

let parse_vowel : vowel Parser.t =
  bind_with_fn (next 2)
    (function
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
      | _ -> None)
    ~name:"<inside parse_vowel>"

let parse_nonvowel : nonvowel Parser.t =
  let of_one = function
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
    | _ -> None
  in
  let of_two = function
    | "CH" -> Some CH
    | "DH" -> Some DH
    | "HH" -> Some HH
    | "JH" -> Some JH
    | "NG" -> Some NG
    | "SH" -> Some SH
    | "TH" -> Some TH
    | "ZH" -> Some ZH
    | _ -> None
  in
  (* look at 2-ahead FIRST otherwise e.g. TH will parse as T and then fail later *)
  bind_with_fn (next 2) of_two ~name:"of_two"
  ||| bind_with_fn (next 1) of_one ~name:"of_one"

let parse_phone_info : phone_info Parser.t =
  mk_nonvowel <$> parse_nonvowel ||| (mk_vowel <$> parse_vowel <*> parse_stress)

(** Errors on an empty list *)
let parse_phone_infos : phone_info list Parser.t =
  many1 (space >>= fun () -> parse_phone_info)

let is_word_char : char -> bool = function
  | 'a' .. 'z' | '\'' | '-' | '.' -> true
  | _ -> false

let parse_paren_num : int Parser.t =
  expect '(' >>= fun () ->
  num >>= fun n ->
  expect ')' <&> fun () -> n

(** match ` # comment` *)
let parse_comment : string option Parser.t =
  (space >>= fun () ->
  expect '#' >>= fun () ->
  space >>= fun () ->
  (nonempty_word (fun _ -> true) ||| pure "") <&> Option.some) [@ocamlformat "disable"]
  ||| pure None

let parse_line : word_info Parser.t =
  nonempty_word is_word_char >>= fun word ->
  (parse_paren_num ||| pure 1) [@ocamlformat "disable"] >>= fun which_variant ->
  parse_phone_infos >>= fun phones ->
  parse_comment >>= fun comment ->
  end_ <&> fun () -> { word; which_variant; phones; comment }
