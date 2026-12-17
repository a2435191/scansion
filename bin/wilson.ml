open Scansion
open Types

(* Read a list of Wilson-style pronunciations from stdin and output the converted
   CMUdict lines to stdout *)

let convert_from_line line =
  match Parser.eval Wilson.parse_line line with
  | Error e ->
      Parser.print_err e;
      exit 1
  | Ok ans -> ans

let () =
  In_channel.fold_lines
    (fun () line ->
      let word, syllables = convert_from_line line in
      let syllables_flat =
        List.tl (* kinda dumb way to intersperse [Syllable_boundary]s *)
          (List.concat_map
             (fun syll ->
               let phone_infos = Wilson.convert_syllable syll in
               Syllable_boundary :: List.map mk_phone phone_infos)
             syllables)
      in
      let parse_info : word_parse_info =
        { word = { text = word; which_variant = 1 }; syllables_flat }
      in
      print_endline (Print.string_of_word_parse_info parse_info))
    () stdin
