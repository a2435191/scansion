open Types

let int_of_stress : stress -> int = function Zero -> 0 | One -> 1 | Two -> 2

let stress_of_int : int -> stress option = function
  | 0 -> Some Zero
  | 1 -> Some One
  | 2 -> Some Two
  | _ -> None

let string_of_stress : stress -> string = function
  | Zero -> "0"
  | One -> "1"
  | Two -> "2"

type index = int
type 't parser = string -> index -> (int * 't) option

let parse_stress : stress parser =
 fun str start ->
  if start + 1 > String.length str then None
  else
    match str.[start] with
    | '0' -> Some (1, Zero)
    | '1' -> Some (1, One)
    | '2' -> Some (1, Two)
    | _ -> None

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

let parse_vowel : vowel parser =
 fun str start ->
  if start + 2 > String.length str then None
  else
    let c0 = str.[start] and c1 = str.[start + 1] in
    (match (c0, c1) with
      | 'A', 'A' -> Some AA
      | 'A', 'E' -> Some AE
      | 'A', 'H' -> Some AH
      | 'A', 'O' -> Some AO
      | 'A', 'W' -> Some AW
      | 'A', 'Y' -> Some AY
      | 'E', 'H' -> Some EH
      | 'E', 'R' -> Some ER
      | 'E', 'Y' -> Some EY
      | 'I', 'H' -> Some IH
      | 'I', 'Y' -> Some IY
      | 'O', 'W' -> Some OW
      | 'O', 'Y' -> Some OY
      | 'U', 'H' -> Some UH
      | 'U', 'W' -> Some UW
      | _ -> None)
    |> Option.map (Pair.make 2)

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

let parse_nonvowel : nonvowel parser =
 fun str start ->
  let len = String.length str in
  if start + 1 > len then None
  else if start + 2 > len || str.[start + 1] = ' ' then
    (match str.[start] with
      | 'B' -> Some B
      | 'D' -> Some D
      | 'F' -> Some F
      | 'G' -> Some G
      | 'K' -> Some K
      | 'L' -> Some L
      | 'M' -> Some M
      | 'N' -> Some N
      | 'P' -> Some P
      | 'R' -> Some R
      | 'S' -> Some S
      | 'T' -> Some T
      | 'V' -> Some V
      | 'W' -> Some W
      | 'Y' -> Some Y
      | 'Z' -> Some Z
      | _ -> None)
    |> Option.map (Pair.make 1)
  else
    let c0 = str.[start] and c1 = str.[start + 1] in
    (match (c0, c1) with
      | 'C', 'H' -> Some CH
      | 'D', 'H' -> Some DH
      | 'H', 'H' -> Some HH
      | 'J', 'H' -> Some JH
      | 'N', 'G' -> Some NG
      | 'S', 'H' -> Some SH
      | 'T', 'H' -> Some TH
      | 'Z', 'H' -> Some ZH
      | _ -> None)
    |> Option.map (Pair.make 2)

let expect_char c : unit parser =
 fun str start ->
  let len = String.length str in
  if start + 1 > len || str.[start] != c then None else Some (1, ())

let expect_space = expect_char ' '

let parse_phone_info : phone_info parser =
 fun str start ->
  match parse_nonvowel str start with
  | Some (len, nv) -> Some (len, Nonvowel nv)
  | None -> (
      match parse_vowel str start with
      | None -> None
      | Some (len1, v) -> (
          match parse_stress str (start + len1) with
          | None -> None
          | Some (len2, stress) -> Some (len1 + len2, Vowel (v, stress))))

let parse_rev_phone_infos : phone_info list parser =
 fun str start ->
  let len = String.length str in
  let rec go consumed_so_far acc =
    let i = start + consumed_so_far in
    if i > len then None
    else if i = len then Some (consumed_so_far, acc)
    else
      match expect_space str i with
      | None -> None
      | Some _ -> (
          match parse_phone_info str (i + 1) with
          | None -> Some (consumed_so_far, acc)
          | Some (delta, p_info) ->
              go (consumed_so_far + 1 + delta) (p_info :: acc))
  in
  assert (start <= len);
  match go 0 [] with
  | None | Some (_, []) -> None
  | Some (delta, phones) -> Some (delta, phones)
(* NOTE: [phones] is in reverse order of appearance *)

let is_word_char : char -> bool = function
  | 'a' .. 'z' | '\'' | '-' | '.' -> true
  | _ -> false

let parse_word is_allowed : string parser =
 fun str start ->
  let len = String.length str in
  if start + 1 > len then None
  else
    let rec go i chars =
      assert (i <= len);
      if i = len then chars
      else
        let c = str.[i] in
        if is_allowed c then go (i + 1) (c :: chars) else chars
    in
    let chars = go start [] in
    let len = List.length chars in
    Some (len, String.of_seq List.(to_seq (rev chars)))

let is_num_char : char -> bool = function '0' .. '9' -> true | _ -> false

let parse_num : int parser =
 fun str start ->
  let len = String.length str in
  if start > len then None
  else if start = len then None
  else if not (is_num_char str.[start]) then None
  else
    let rec go n_consumed acc =
      let i = start + n_consumed in
      assert (i <= len);
      if i = len then (n_consumed, acc)
      else
        let c = str.[i] in
        if is_num_char c then
          let digit = Char.(code c - code '0') in
          go (n_consumed + 1) ((10 * acc) + digit)
        else (n_consumed, acc)
    in
    Some (go 0 0)

(** Returns 1 if fails to parse *)
let parse_opt_paren_num : int parser =
 fun str start ->
  let len = String.length str in
  if start > len then None
  else
    match expect_char '(' str start with
    | None -> Some (0, 1)
    | Some _ -> (
        match parse_num str (start + 1) with
        | None -> Some (0, 1)
        | Some (delta, n) -> (
            match expect_char ')' str (start + 1 + delta) with
            | None -> Some (0, 1)
            | Some _ -> Some (delta + 2, n)))

type word_info = {
  word : string;
  which_variant : int;
  rev_phones : phone_info list;
  comment : string option;
}

let string_of_word_info { word; which_variant; rev_phones; comment } =
  let num_string =
    if which_variant = 1 then "" else "(" ^ string_of_int which_variant ^ ")"
  in
  let comment_string =
    match comment with None -> [] | Some c -> [ "# " ^ c ]
  in

  String.concat " "
    (((word ^ num_string) :: List.rev_map string_of_phone_info rev_phones)
    @ comment_string)

(** match ` # comment` *)
let parse_comment : string parser =
 fun str start ->
  let len = String.length str in
  match expect_space str start with
  | None -> None
  | Some _ -> (
      match expect_char '#' str (start + 1) with
      | None -> None
      | Some _ -> (
          match expect_space str (start + 2) with
          | None -> None
          | Some _ -> (
              match parse_word (fun _ -> true) str (start + 3) with
              | None -> if len = start + 3 then Some (3, "") else assert false
              | Some (delta, word) -> Some (3 + delta, word))))

let parse_line : word_info parser =
 fun str start ->
  match parse_word is_word_char str start with
  | None -> None
  | Some (delta, word) -> (
      match parse_opt_paren_num str (start + delta) with
      | None -> None
      | Some (delta2, which_variant) -> (
          match parse_rev_phone_infos str (start + delta + delta2) with
          | None -> None
          | Some (delta3, rev_phones) ->
              let delta4, comment =
                match parse_comment str (start + delta + delta2 + delta3) with
                | None -> (0, None)
                | Some (d, c) -> (d, Some c)
              in
              let delta_total = delta + delta2 + delta3 + delta4 in
              if start + delta_total = String.length str then
                let info = { word; which_variant; rev_phones; comment } in
                Some (delta_total, info)
              else None))
