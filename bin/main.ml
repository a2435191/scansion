open Scansion

let () = Printexc.record_backtrace true

let check_line line =
  match Parser.eval Parse.parse_line line with
  | Error e ->
      Parser.print_err e;
      None
  | Ok word_info ->
      let to_string = Print.string_of_word_parse_info word_info in
      if to_string = line then Some word_info
      else (
        Printf.eprintf
          "`%s` -> parsed -> to string is not itself; got `%s` instead\n%!" line
          to_string;
        None)

open Types
open Halle_keyser

type extra_dictionaries = {
  files : string list;
  words : (string * string) list;
  override_files : string list;
  override_words : (string * string) list;
}

let parse_args () =
  let files_rev = ref [] and words_rev = ref [] in
  let override_files_rev = ref [] and override_words_rev = ref [] in

  let add_file ref = Arg.String (fun s -> ref := s :: !ref) in
  let add_direct ref =
    Arg.Rest_all
      (function
      | [ word; info ] -> ref := (word, info) :: !ref
      | _ -> raise (Arg.Bad "Expected exactly two arguments"))
  in

  let file_doc =
    "Add words and their pronunciation information from a dictionary file."
  and direct_doc = "Add a word and its pronunciation information."
  and override_doc = " Overrides definitions specified with `-wf` and `-w`." in

  Arg.parse
    [
      ("-wf", add_file files_rev, file_doc);
      ("-w", add_direct words_rev, direct_doc);
      ("-of", add_file override_files_rev, file_doc ^ override_doc);
      ("-o", add_direct override_words_rev, direct_doc ^ override_doc);
    ]
    (fun s -> raise (Arg.Bad s))
    "";

  {
    files = List.rev !files_rev;
    words = List.rev !words_rev;
    override_files = List.rev !override_files_rev;
    override_words = List.rev !override_words_rev;
  }

let dict_of_file filename =
  let ic = open_in filename in
  try
    Loader.load
      ~callback:(fun _ line _ ->
        if not (Option.is_some (check_line line)) then exit 1)
      ic
  with e ->
    close_in_noerr ic;
    raise e

(* Some simple words should not be classed as having stress at all *)
let override_words : (string * string) list =
  [ ("BY", "B AY0"); ("BUT", "B AH0 T"); ("THEIR", "DH EH0 R") ]

let dictionary_of_str_list (l : (string * string) list) :
    word_parse_info Loader.t =
  List.fold_left
    (fun acc (k, v) -> Loader.M.add_to_list k v acc)
    Loader.M.empty
    (List.map
       (Pair.map_snd (fun s ->
            let syllables_flat =
              match
                Parser.eval Parse.parse_syllables_flat (" " ^ s)
                (* add space HACK *)
              with
              | Ok sylls -> sylls
              | Error _ -> failwith ("Failed to parse `" ^ s ^ "`")
            in
            {
              syllables_flat;
              word = { text = s; which_variant = -1 (* HACK *) };
            }))
       l)

let dictionary_of_files_and_defs sources : word_parse_info Loader.t =
  let load_union files direct_defs =
    let from_files = List.map dict_of_file files
    and from_direct = dictionary_of_str_list direct_defs in
    List.fold_left
      (Loader.M.union (fun _ old new_ -> Some (old @ new_)))
      Loader.M.empty
      (from_direct :: from_files)
  in

  let initial_dict = load_union sources.files sources.words in
  let override_dict =
    load_union sources.override_files sources.override_words
  in
  Loader.M.union (fun _ _ override -> Some override) initial_dict override_dict

let map_product f l1 l2 = List.(concat_map (fun a -> map (f a) l2)) l1

let product_many (ls : 'a list list) : 'a list list =
  List.fold_right (fun l acc -> map_product List.cons l acc) ls [ [] ]

let print_list f = function
  | [] -> "[]"
  | l -> "[ " ^ String.concat "; " (List.map f l) ^ " ]"

let print_array f arr =
  if Array.length arr = 0 then "[||]"
  else "[| " ^ String.concat "; " Array.(to_list (map f arr)) ^ " |]"

let print_string s = "\"" ^ String.escaped s ^ "\""

exception Word_not_found of string

let print_syllable (syll : Syllable.t) =
  String.concat "-" Array.(to_list (map Print.string_of_phone_info syll.phones))

let print_syllables sylls =
  String.concat " | " Array.(to_list (map print_syllable sylls))

let not_found_rev = ref []

let process_line dictionary line =
  Printf.eprintf "process_line %s\n%!" (print_string line);
  let words =
    List.map String.uppercase_ascii (List.flatten (Poem.split line))
  in
  Printf.eprintf "%s\n%!" (print_list print_string words);

  (* syllables for each word syllabization in the poem for each word *)
  let syllables =
    List.map
      (fun word ->
        let parse_infos =
          try Loader.M.find word dictionary
          with Not_found ->
            not_found_rev := word :: !not_found_rev;
            Printf.printf "Word not found: `%s`\n%!" word;

            raise (Word_not_found word)
        in
        List.map (fun x -> Syllable.of_parse_infos x.syllables_flat) parse_infos)
      words
  in
  Printf.eprintf "%s\n\n\n%!"
    (print_list
       (print_list
          (print_list (fun (s : Syllable.t) ->
               print_array Print.string_of_phone_info s.phones)))
       syllables);

  let syllables_product =
    product_many syllables |> List.(map (Fun.compose Array.of_list concat))
  in
  (* List.iter
    (fun sylls -> Printf.eprintf "%s\n%!" (print_syllables sylls))
    syllables_product; *)

  let assignments =
    List.map
      (fun sylls ->
        let ret = Halle_keyser.stress_assignments sylls in
        Printf.eprintf "%s  ->  %s\n%!" (print_syllables sylls)
          (print_list string_of_assignment ret);
        ret)
      syllables_product
  in
  let ok_assignments =
    List.(map (filter Halle_keyser.(run_rule alt3_ok))) assignments
  in
  let oks = List.map (fun assns -> assns <> []) ok_assignments in
  let ok = Option.is_some (List.find_opt Fun.id oks) in

  ok

let process_lines dictionary lines =
  List.iteri
    (fun i line ->
      let ok = process_line dictionary line in
      if not ok then
        Printf.printf "%3d: %s - %s\n%!" (i + 1) (if ok then "Y" else "N") line)
    lines

(* run e.g. `dune exec bin/main.exe data/examples/* > test.out` *)
let () =
  let sources = parse_args () in
  let dictionary = dictionary_of_files_and_defs sources in

  Fun.protect
    (fun () ->
      let lines = In_channel.input_lines stdin in
      process_lines dictionary lines)
    ~finally:(fun () -> close_in_noerr stdin)
