open Types
open Parse0
open Parser
open Parser.Notation

let parse_stress : parsed_stress Parser.t =
  bind_with_fn (next 1) stress_of_string_opt ~name:"stress_of_string_opt"

let parse_vowel : vowel Parser.t =
  bind_with_fn (next 2) vowel_of_string_opt ~name:"vowel_of_string_opt"

let parse_nonvowel : nonvowel Parser.t =
  (* look at 2-ahead FIRST otherwise e.g. TH will parse as T and then fail later *)
  bind_with_fn (next 2) nonvowel_of_string_opt
    ~name:"nonvowel_of_string_opt <2>"
  ||| bind_with_fn (next 1) nonvowel_of_string_opt
        ~name:"nonvowel_of_string_opt <1>"

let parse_phone_info : phone_info Parser.t =
  (mk_nonvowel <$> parse_nonvowel) [@ocamlformat "disable"]
  ||| (mk_vowel <$> parse_vowel <*> parse_stress)

let parse_syllable_parse_info : syllable_parse_info Parser.t =
  ((expect_char '-') <&> fun () -> Syllable_boundary) [@ocamlformat "disable"]
  ||| (mk_phone <$> parse_phone_info)

(** Errors on an empty list *)
let parse_syllables_flat : syllable_parse_info list Parser.t =
  many1 (space >>= fun () -> parse_syllable_parse_info)

let is_word_char : char -> bool = function
  | 'A' .. 'Z' | '\'' | '.' | '_' | '-' | '0' .. '9' -> true
  | _ -> false

let parse_paren_num : int Parser.t =
  let* () = expect_char '(' in
  let* n = num in
  let* () = expect_char ')' in
  pure n

let parse_only_comment : unit Parser.t =
  let* () = expect_char '#' in
  let* _ = many any_char in
  end_

let parse_line : word_parse_info option Parser.t =
  Fun.const None <$> parse_only_comment
  |||
  let* text = nonempty_word is_word_char in
  let* which_variant = parse_paren_num ||| pure 1 in
  let* () = space in
  let* syllables_flat = parse_syllables_flat in

  let* () = ignore <$> many space in
  let* () = parse_only_comment ||| pure () in
  let* () = end_ in
  pure (Some { word = { text; which_variant }; syllables_flat })
