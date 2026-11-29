open Types

type 'v t = (string * 'v list) list
(** [`v t] is the type of stores with values [`v] *)

let add word value (store : 'v t) : 'v t =
  let existing_values = Option.value ~default:[] (List.assoc_opt word store) in
  let new_values = value :: existing_values in
  let store' = List.remove_assoc word store in
  (word, new_values) :: store'

exception Parse_failure of string

let load ch =
  let _, store =
    In_channel.fold_lines
      (fun (lines_read, store) line ->
        if lines_read mod 1000 = 0 then
          Printf.eprintf "Read %d lines\n%!" lines_read;
        match Parse.parse line with
        | None -> raise (Parse_failure line)
        | Some word_info -> (lines_read + 1, add word_info.word word_info store))
      (0, []) ch
  in
  store
