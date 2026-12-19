open Types

(* Parse English poetry into words *)

let split_list fn l =
  let rec go curr_run_rev acc = function
    | [] -> List.rev curr_run_rev :: acc
    | hd :: tl ->
        if fn hd then go [] (List.rev curr_run_rev :: acc) tl
        else go (hd :: curr_run_rev) acc tl
  in
  List.rev (go [] [] l)

let string_of_list = Fun.compose String.of_seq List.to_seq
let list_of_string = Fun.compose List.of_seq String.to_seq

let split_string fn s =
  List.map string_of_list (split_list fn (list_of_string s))

let punctuation = function
  | '.' | ',' | ';' | ':' | '?' | '!' | '"'
  | '-' (* break up compound words HACK *)
  | '(' | ')' ->
      true
  | _ -> false

(* Remove non-ASCII sequences *)
let punctuation_replacements =
  [
    ("—", " ");
    (* double quotes *)
    ("“", "\"");
    ("”", "\"");
    (* single quotes can't be replaced by "'" because that's a part of many words *)
    ("’", " ");
    ("‘", " ");
  ]

let split line =
  let open List in
  (* Approximate syntactic constituents by splitting on punctuation *)
  let line =
    List.fold_left
      (fun acc (sub, by) -> String.replace_all ~sub ~by acc)
      line punctuation_replacements
  in
  let constituent_blocks = split_string punctuation line in
  let constituents = map (String.split_on_char ' ') constituent_blocks in

  constituents
  |> map (map String.trim)
  |> map (filter (Fun.negate String.is_empty))
  |> filter (Fun.negate is_empty)

let from_channel ic =
  In_channel.fold_lines (fun acc line -> split line :: acc) [] ic |> List.rev

let from_file name =
  let ic = open_in name in
  try from_channel ic
  with e ->
    close_in_noerr ic;
    raise e

let map_constituent (type a) (store : a Loader.t) constituent =
  let exception Unknown_word of (string * a Loader.t) in
  List.map
    (fun word ->
      match Loader.M.find_opt word store with
      | None -> raise (Unknown_word (word, store))
      | Some a -> a)
    constituent
