open Scansion

let () = Printexc.record_backtrace true

let check_line line =
  match Parser.eval Parse.parse_line line with
  | Error e ->
      Parser.print_err e;
      failwith "Error in check_line"
  | Ok None -> ()
  | Ok (Some word_info) ->
      let to_string = Print.string_of_word_parse_info word_info in
      (* HACK to ignore comments at the end *)
      if not String.(starts_with ~prefix:to_string line) then
        failwith
          (Printf.sprintf
             "`%s` -> parsed -> to string is not itself; got `%s` instead\n%!"
             line to_string)

open Types
open Halle_keyser

type config = {
  files : string list;
  words : (string * string) list;
  override_files : string list;
  override_words : (string * string) list;
  print_metric_lines : bool;
  print_non_metric_lines : bool;
  print_assignments_info : bool;
  crash_on_missing : bool;
}

let parse_args () =
  let files_rev = ref [] and words_rev = ref [] in
  let override_files_rev = ref [] and override_words_rev = ref [] in
  let print_metric_lines = ref true
  and print_non_metric_lines = ref true
  and print_assignments_info = ref false
  and crash_on_missing = ref true in

  let cons l x = l := x :: !l in

  let add_file list_ref = Arg.String (cons list_ref) in
  let add_direct list_ref =
    let tmp = ref None in
    Arg.Tuple
      [
        String (fun arg1 -> tmp := Some arg1);
        String (fun arg2 -> cons list_ref (Option.get !tmp, arg2));
      ]
  in

  let file_doc =
    "Add words and their pronunciation information from a dictionary file."
  and direct_doc = "Add a word and its pronunciation information."
  and override_doc = " Overrides definitions specified with `-wf` and `-w`." in

  let set_flag ref = Arg.Bool (fun b -> ref := b) in

  let usage_msg = "" in
  let specs =
    [
      ("-wf", add_file files_rev, file_doc);
      ("-w", add_direct words_rev, direct_doc);
      ("-of", add_file override_files_rev, file_doc ^ override_doc);
      ("-o", add_direct override_words_rev, direct_doc ^ override_doc);
      ( "-print-metric",
        set_flag print_metric_lines,
        "Print metric lines to stdout (default true)" );
      ( "-print-non-metric",
        set_flag print_non_metric_lines,
        "Print non-metric lines to stdout (default true)" );
      ( "-print-assignments-info",
        set_flag print_assignments_info,
        "Print assignment info to stderr (default false)" );
      ( "-crash-on-missing",
        set_flag crash_on_missing,
        "Crash on encountering a word not in the loaded dictionary files \
         (default true)" );
    ]
  in
  let handle_anon s =
    let msg =
      Printf.sprintf
        "Expected all arguments to have flags before them but got `%s`" s
    in
    raise (Arg.Bad msg)
  in
  Arg.parse specs handle_anon usage_msg;

  if List.(is_empty !files_rev && is_empty !words_rev) then (
    Printf.printf "%s" (Arg.usage_string specs usage_msg);
    exit 0);

  (* Printf.eprintf "Done with parsing args\n%!"; *)
  {
    files = List.rev !files_rev;
    words = List.rev !words_rev;
    override_files = List.rev !override_files_rev;
    override_words = List.rev !override_words_rev;
    print_metric_lines = !print_metric_lines;
    print_non_metric_lines = !print_non_metric_lines;
    print_assignments_info = !print_assignments_info;
    crash_on_missing = !crash_on_missing;
  }

let dict_of_file filename =
  let ic = open_in filename in
  try Loader.load ~callback:(fun _ line _ -> check_line line) ic
  with e ->
    close_in_noerr ic;
    raise e

let dict_of_list (l : (string * string) list) : word_parse_info Loader.t =
  let words_and_parsed_syllables =
    List.map
      (fun (text, s) ->
        let text = String.uppercase_ascii text in
        let syllables_flat =
          match
            Parser.eval Parse.parse_syllables_flat (" " ^ s)
            (* add space HACK *)
          with
          | Ok sylls -> sylls
          | Error _ -> failwith ("Failed to parse `" ^ s ^ "`")
        in
        let parsed =
          { syllables_flat; word = { text; which_variant = -1 (* HACK *) } }
        in
        (text, parsed))
      l
  in
  List.fold_left
    (fun acc (k, v) -> Loader.M.add_to_list k v acc)
    Loader.M.empty words_and_parsed_syllables

let load_dicts sources : word_parse_info Loader.t =
  let load_union files direct_defs =
    let from_files = List.map dict_of_file files
    and from_direct = dict_of_list direct_defs in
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

exception Word_not_found of string

let not_found_rev = ref []

type complexity = Unmetrical | Metrical of int  (** Number of violations *)

let is_metrical = function Unmetrical -> false | Metrical _ -> true

let process_line config dictionary line =
  if config.print_assignments_info then
    Printf.eprintf "process_line %s\n%!" (Print.string line);
  let words =
    List.map String.uppercase_ascii (List.flatten (Poem.split line))
  in

  (* syllables for each word syllabization in the poem for each word *)
  let syllables =
    List.map
      (fun word ->
        let parse_infos =
          try Loader.M.find word dictionary
          with Not_found ->
            not_found_rev := word :: !not_found_rev;
            if config.crash_on_missing then raise (Word_not_found word)
            else Printf.eprintf "%s\n%!" word;
            []
        in
        List.map (fun x -> Syllable.of_parse_infos x.syllables_flat) parse_infos)
      words
  in
  (* Printf.eprintf "%s\n\n\n%!"
    (Print.list
       (Print.list
          (Print.list (fun (s : Syllable.t) ->
               Print.array Print.string_of_phone_info s.phones)))
       syllables); *)

  let syllables_product =
    product_many syllables |> List.(map (Fun.compose Array.of_list concat))
  in
  (* List.iter
    (fun sylls -> Printf.eprintf "%s\n%!" (Print.syllables sylls))
    syllables_product; *)

  let assignments =
    List.concat_map
      (fun sylls ->
        let ret = Halle_keyser.stress_assignments sylls in
        if config.print_assignments_info then
          Printf.eprintf "%s  ->  %s\n%!" (Print.syllables sylls)
            (Print.list string_of_assignment ret);
        ret)
      syllables_product
  in

  let complexity rule =
    let n_violations =
      List.map
        (fun assn -> List.length (Halle_keyser.violations rule assn))
        assignments
    in
    match n_violations with
    | [] -> None
    | hd :: tl -> Some (List.fold_left min hd tl)
  in

  match complexity Halle_keyser.alt3_ok with
  | None -> Unmetrical
  | Some alt3_violations ->
      if alt3_violations > 0 then Unmetrical
      else begin
        assert (alt3_violations = 0);
        (* Different to how the scoring is done in Halle-Keyser *)
        let alt2_violations = Option.get (complexity Halle_keyser.alt2_ok)
        and alt1_violations = Option.get (complexity Halle_keyser.alt1_ok) in
        assert (alt1_violations >= alt2_violations);
        Metrical (alt1_violations + alt2_violations)
      end

let process_lines config dictionary lines =
  let index_width_chars = String.length (string_of_int (List.length lines)) in
  List.iteri
    (fun i line ->
      let complexity = process_line config dictionary line in
      let ok = is_metrical complexity in
      if
        (ok && config.print_metric_lines)
        || ((not ok) && config.print_non_metric_lines)
      then
        Printf.printf "%*d: %s - %s\n%!" index_width_chars (i + 1)
          (if ok then "Y" else "N")
          line)
    lines

(* run e.g. `dune exec bin/main.exe data/examples/* > test.out` *)
let () =
  let config = parse_args () in
  let dictionary = load_dicts config in

  (* Printf.eprintf "Done with parsing dictionary\n%!"; *)
  Fun.protect
    (fun () ->
      let lines = In_channel.input_lines stdin in
      process_lines config dictionary lines)
    ~finally:(fun () -> close_in_noerr stdin)
