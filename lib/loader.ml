open Types
module M = Map.Make (String)

type 'v t = 'v list M.t
(** [`v t] is the type of stores with values [`v] *)

let add word value (store : 'v t) : 'v t = M.add_to_list word value store

exception Parse_failure of Parser.err

let load ch =
  let _, store =
    In_channel.fold_lines
      (fun (lines_read, store) line ->
        if lines_read mod 1000 = 0 then
          Printf.eprintf "Read %d lines\n%!" lines_read;
        match Parser.eval Parse.parse_line line with
        | Error e -> raise (Parse_failure e)
        | Ok word_info ->
            (lines_read + 1, add word_info.word.text word_info store))
      (0, M.empty) ch
  in
  store

let n_words (store : 'v t) = M.cardinal store

let n_definitions (store : 'v t) =
  M.fold (fun _ v acc -> acc + List.length v) store 0
