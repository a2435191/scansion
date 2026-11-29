open Scansion

let check_line line =
  match Parse.parse line with
  | None -> Printf.eprintf "Failed to parse input `%s`\n%!" line
  | Some word_info ->
      let to_string = Parse.string_of_word_info word_info in
      let roundtrips = to_string = line in
      assert roundtrips

let () =
  while true do
    match In_channel.input_line stdin with
    | None -> exit 0
    | Some line -> check_line line
  done
