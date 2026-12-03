open Scansion

let check_line line =
  match Parser.eval Parse.parse_line line with
  | Error e -> Parser.print_err e
  | Ok word_info ->
      let to_string = Print.string_of_word_info word_info in
      if to_string = line then print_endline line
      else
        Printf.eprintf
          "`%s` -> parsed -> to string is not itself; got `%s` instead\n%!" line
          to_string

let () =
  while true do
    match In_channel.input_line stdin with
    | None -> exit 0
    | Some line -> check_line line
  done
