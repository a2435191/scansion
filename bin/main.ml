open Scansion

let check_line line =
  match Parse.parse line with
  | None -> Printf.eprintf "Failed to parse input `%s`\n%!" line
  | Some word_info ->
      let to_string = Parse.string_of_word_info word_info in
      if to_string = line then print_endline line
      else
        Printf.eprintf
          "`%s` -> parsed -> to string is not itself; got `%s` instead\n%!" line
          to_string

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
