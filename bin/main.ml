open Scansion

let () =
  while true do
    match In_channel.input_line stdin with
    | None -> exit 0
    | Some line -> (
        let parsed = Parse.parse_line line 0 in
        match parsed with
        | None -> Printf.printf "Failed to parse input `%s`\n%!" line
        | Some (_, word_info) ->
            let to_string = Parse.string_of_word_info word_info in
            let roundtrips = Parse.parse_line to_string 0 = parsed in
            assert roundtrips)
    (* print_endline line) *)
  done
