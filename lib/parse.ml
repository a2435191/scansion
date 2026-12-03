open Types
open Parse0
open Parser
open Parser.Notation

let parse_stress : stress Parser.t =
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
  ((expect_char '-') <&> fun () -> Syllable_boundary) [@ocamlformat "disable"]
  ||| (mk_nonvowel <$> parse_nonvowel)
  ||| (mk_vowel <$> parse_vowel <*> parse_stress)

(** Errors on an empty list *)
let parse_phone_infos : phone_info list Parser.t =
  many1 (space >>= fun () -> parse_phone_info)

let is_word_char : char -> bool = function 'A' .. 'Z' -> true | _ -> false

let parse_paren_num : int Parser.t =
  let* () = expect_char '(' in
  let* n = num in
  let* () = expect_char ')' in
  pure n

(* (** match ` # comment` *)
let parse_comment : string option Parser.t =
  (expect " # " >>= fun () ->
  (nonempty_word (fun _ -> true) ||| pure "") <&> Option.some) [@ocamlformat "disable"]
  ||| pure None *)

let parse_line : word_info Parser.t =
  let* word = nonempty_word is_word_char in
  let* which_variant = parse_paren_num ||| pure 1 in
  let* () = space in
  let* phones = parse_phone_infos in
  (* let* comment = parse_comment in *)
  let* () = end_ in
  pure { word; which_variant; phones; comment = None }
