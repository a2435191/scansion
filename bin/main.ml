open Scansion

let () =
  while true do
    match In_channel.input_line stdin with
    | None -> exit 0
    | Some line -> (
        let parsed = Parser.eval Parse.parse_line line in
        match parsed with
        | Error e ->
            Printf.printf "Parse error in line `%s`, index %d:\n%s\n%!" e.str
              e.loc
              (Option.value e.reason ~default:"<no message provided>")
        | Ok word_info ->
            let to_string = Print.string_of_word_info word_info in
            let roundtrips = Parser.eval Parse.parse_line to_string = parsed in
            assert roundtrips)
    (* print_endline line) *)
  done
