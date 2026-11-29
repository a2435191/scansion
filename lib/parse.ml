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

let phone_info_of_string s =
  match nonvowel_of_string s with
  | Some nv -> Some (Nonvowel nv)
  | None ->
      let open String in
      if length s = 3 then
        let vowel_str, stress_str = String.cut_first 2 s in
        Option.(
          product (vowel_of_string vowel_str) (stress_of_string stress_str)
          |> map (fun pair -> Vowel pair))
      else None
(* Option.product (vowel_of_string (sub s 0 2)) (int_of_string_opt (sub )) *)

let string_of_phone_info : phone_info -> string = function
  | Nonvowel nv -> string_of_nonvowel nv
  | Vowel (v, stress) -> string_of_vowel v ^ string_of_stress stress

type word_info = {
  word : string;
  which_variant : int;
  phones : phone_info list;
  comment : string option;
}

let string_of_word_info { word; which_variant; phones; comment } =
  let num_string =
    if which_variant = 1 then "" else "(" ^ string_of_int which_variant ^ ")"
  in
  let comment_string =
    match comment with None -> [] | Some c -> [ "# " ^ c ]
  in

  String.concat " "
    (((word ^ num_string) :: List.map string_of_phone_info phones)
    @ comment_string)

let re_line =
  Str.regexp {|\([a-z'.-]+\)\(([0-9]+)\)?\( [A-Z0-9]+\)+\( # (.*)\)?|}

let matched_group_opt n s =
  try Some (Str.matched_group n s) with Not_found -> None

let map_opt f l =
  let exception E in
  try
    Some
      (List.map
         (fun e -> match f e with Some y -> y | None -> raise_notrace E)
         l)
  with E -> None

let parse_num_with_parens s =
  let len = String.length s in
  assert (len >= 3);
  assert (s.[0] = '(');
  assert (s.[len - 1] = ')');
  let num_str = String.sub s 1 (len - 2) in
  int_of_string_opt num_str

let parse line =
  let ( >>= ) = Option.bind in
  if Str.string_match re_line line 0 then (
    matched_group_opt 1 line >>= fun word ->
    Option.fold ~none:(Some 1) ~some:parse_num_with_parens
      (matched_group_opt 2 line)
    >>= fun which_variant ->
    matched_group_opt 3 line >>= fun all_phones_str ->
    assert (String.starts_with ~prefix:" " all_phones_str);
    let phone_strs = String.(split_on_char ' ' (drop_first 1 all_phones_str)) in
    Option.map
      (fun phones ->
        let comment = matched_group_opt 4 line in
        { word; which_variant; phones; comment })
      (map_opt phone_info_of_string phone_strs))
  else (
    print_endline "did not match";
    None)
