open Scansion

let check_line line =
  match Parser.eval Parse.parse_line line with
  | Error e ->
      Parser.print_err e;
      None
  | Ok word_info ->
      let to_string = Print.string_of_word_parse_info word_info in
      if to_string = line then Some word_info
      else (
        Printf.eprintf
          "`%s` -> parsed -> to string is not itself; got `%s` instead\n%!" line
          to_string;
        None)

open Types

type syllable = phone_info list

let break_by_syllable l : syllable list =
  let open List in
  let rec go curr_rev_syll acc = function
    | [] ->
        assert (not (is_empty curr_rev_syll));
        rev curr_rev_syll :: acc
    | [ Syllable_boundary ] -> invalid_arg "Ended on a syllable boundary!"
    | Syllable_boundary :: tl -> go [] (rev curr_rev_syll :: acc) tl
    | Phone p :: tl -> go (p :: curr_rev_syll) acc tl
  in
  if List.is_empty l then [] else rev (go [] [] l)

let count_vowels (s : syllable) =
  List.fold_left (fun acc -> function Vowel _ -> acc + 1 | _ -> acc) 0 s

let () =
  let all = ref [] in
  let break = ref false in
  while not !break do
    match In_channel.input_line stdin with
    | None -> break := true
    | Some line -> (
        match check_line line with
        | None -> exit 1
        | Some word_info -> all := word_info :: !all)
  done;
  all := List.rev !all;
  (* let total = ref 0 in *)
  List.iter
    (fun wi ->
      (* let p () = Printf.printf "%s\n%!" (Print.string_of_word_info wi) in *)
      let syllables = break_by_syllable wi.syllables_flat in
      assert (not (List.is_empty syllables));
      (* List.iter (fun s -> if count_vowels s > 1 then p ()) syllables; *)
      let concat_map s f l = String.concat s (List.map f l) in
      Printf.printf "%d | %s | %s\n%!" (List.length syllables)
        (Print.string_of_word wi.word)
        (concat_map " - " (concat_map " " Print.string_of_phone_info) syllables);
      ignore (Sys.opaque_identity ()))
    !all
(* Printf.printf "%d\n%!" !total *)
(* let mean = float_of_int !total /. float_of_int (List.length !all) in
  Printf.printf "%f\n%!" mean *)
(* let () =
  while true do
    match In_channel.input_line stdin with
    | None -> exit 0
    | Some line -> check_line line
  done *)

let () =
  let open Loader in
  let filename = "data/cmudict.dict" in
  let ic = open_in filename in
  let store =
    try load ic
    with e ->
      close_in_noerr ic;
      raise e
  in
  Printf.printf "%d words, %d definitions\n%!" (n_words store)
    (n_definitions store)
