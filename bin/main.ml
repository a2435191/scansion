open Scansion

let () =
  while true do
    match In_channel.input_line stdin with
    | None -> exit 0
    | Some line -> (
        match Parse.parse_line line 0 with
        | None -> Printf.eprintf "Failed to parse input `%s`\n%!" line
        | Some (_, word_info) ->
            print_endline (Parse.string_of_word_info word_info))
  done
