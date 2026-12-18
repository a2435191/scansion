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

let parse_args args =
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
    args;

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

let additional_words : (string * string) list =
  [
    ("BOOKES", "B UW1 K - EH0 S");
    ("BLAK", "B L AE1 K");
    ("MILLERE", "M IH1 - L ER0");
    ("NONES", "N OW1 N Z");
    (* compare with "TH R IY0 - P ER1 - S AH0 N - IH0 D" *)
    ("THREE-PERSON'D", "TH R IY0 - P ER1 - S AH0 N D");
    (* not sure how accurate these are *)
    ("WYLUGH", "W IH1 - L OW2");
    ("ASSH", "AE1 SH");
    ("CHASTEYN", "CH AE1 S - T EY0 N");
    ("LAURER", "L AO1 - R AH0 L");
    ("BYSSHE", "B IH1 SH");
    ("LOVED", "L AH1 - V AH0 D");
    (* Unstressed simple words *)
    ("I", "AY0");
    ("YOU", "Y UW0");
    (* Shakespeare *)
    ("DIMM'D", "D IH1 M D");
    ("UNTRIMM'D", "AH0 N - T R IH1 M D");
    ("OW'ST", "OW1 S T");
    ("WANDER'ST", "W AA1 N - D ER0 S T");
    ("GROW'ST", "G R OW1 S T");
    (* Odyssey ch. 1 *)
    (* added manually with help from v0.7 CMU PronounceDict (http://www.speech.cs.cmu.edu/cgi-bin/cmudict) *)
    ("ACHAEAN", "AH0 - K IY1 - AH0 N");
    ("AEGISTHUS", "IY0 - JH IH1 S - TH AH1 S");
    ("ANCHIALUS", "AH0 N - K IY1 - AH0 L - UH0 S");
    ("ANTINOUS", "AH0 N - T IH1 N - UW0 - UH2 S");
    ("ARGOS", "AA1 R - G OW0 S");
    ("ATHENA'S", "AE0 - TH IY1 - N AH0 S");
    ("BANQUETERS", "B AE1 NG - K W AH0 T - ER2 S");
    ("CYCLOPES", "S AY1 - K L OW2 P S");
    ("DEATHLESS", "D EH1 TH - L AH0 S");
    ("DISTAFF", "D IH1 - S T AE2 F");
    ("DULICHIUM", "D UW0 - L IH1 - K IY0 - UH0 M");
    ("EPHYRA", "AH0 - F AY1 - R UH2");
    ("EURYCLEIA", "Y ER2 - IH0 - K L EY1 - UH0");
    ("EURYMACHUS", "Y ER2 - IH1 M - UH0 - K AH0 S");
    ("FOOTSTOOL", "F UH1 T - S T UW2 L");
    ("FRIENDLESS", "F R EH1 N D - L AH1 S");
    ("HOUSE=SLAVES", "HH AW1 S - S L EY0 V Z");
    ("GAUZY", "G AA1 - Z IY0");
    ("GODLIKE", "G AA1 D - L AY2 K");
    ("ILUS", "AY1 - L AH0 S");
    ("LAERTES", "L EY0 - EY1 R - T IY0 S");
    ("LORDLY", "L AO1 R D - L IY0");
    ("MENELAUS", "M EH2 - N AH0 - L EY1 - AH0 S");
    ("MENTES", "M EH1 N - T IY0 Z");
    ("MOODILY", "M UW1 D - IH0 - L IY2");
    ("ODYSSEUS'", "OW0 - D IH1 - S IY0 - AH0 S - IH0 S");
    ("OGYGIA", "OW0 - JH IH1 - JH IY0 - AH2")
    (* different from Wilson's notes *);
    ("PHEMIUS", "F IY1 - M IY0 - AH0 S");
    ("PHORCYS", "F AO1 R - K IH0 S");
    ("POLYPHEMUS", "P AH1 - L IH0 - F IH1 - M IH0 S");
    ("SAUNTERED", "S AO1 N - T ER0 D");
    ("SAME", "S AY1 - M IY0");
    ("TAPHIAN", "T EY1 - F IY0 - AH0 N");
    ("TAPHIANS", "T EY1 - F IY0 - AH0 N S");
    ("TELEMACHUS", "T EH0 - L EH1 - M IH0 - K AH0 S");
    ("TELEMACHUS'", "T EH0 - L EH1 - M IH0 - K AH2 S - IH0 S");
    ("TEMESE", "T EH1 - M AH0 - S IY2");
    ("THOöSA", "TH OW0 - W OW1 - S AH0");
    ("UNSTOPPABLY", "AH0 N - S T AA1 P - AH0 B - L IY0");
    ("ZACYNTHUS", "Z AH0 - K IH1 N - TH AH0 S");
    ("ZEUS'", "Z UW1 S - IH0 S");
    (* Simple words that can be unstressed *)
    ("HAVE", "HH AE0 V");
    ("US", "AH0 S");
    ("ME", "M IY0");
    ("FOR", "F AO0 R");
    ("TO", "T UW0");
    ("AS", "AE0 Z");
    ("INSPIRED", "IH0 N - S P AY1 R D");
  ]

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

let additional_words_dictionary = dictionary_of_str_list additional_words
let override_dictionary = dictionary_of_str_list override_words

let dictionary : word_parse_info Loader.t =
  Loader.M.(
    let merged =
      union
        (fun _ base new_ -> Some (base @ new_))
        base_dictionary additional_words_dictionary
    in
    union (fun _ _ override -> Some override) merged override_dictionary)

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

let process_line line =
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

let process_lines filename lines =
  if List.is_empty lines then
    Printf.eprintf "Warning: read no lines from `%s`\n%!" filename
  else (
    Printf.printf "`%s`:\n%!" filename;
    List.iteri
      (fun i line ->
        let ok = process_line line in
        if not ok then
          Printf.printf "%3d: %s - %s\n%!" (i + 1)
            (if ok then "Y" else "N")
            line)
      lines)

type inp = Stdin | File of string

(* run e.g. `dune exec bin/main.exe data/examples/* > test.out` *)
let () =
  let inputs =
    match List.drop 1 (Array.to_list Sys.argv) with
    | [] ->
        Printf.eprintf "Reading from stdin\n%!";
        [ Stdin ]
    | args -> List.map (fun s -> File s) args
  in
  let n_inputs = List.length inputs in
  List.iteri
    (fun i inp ->
      let name, ch =
        match inp with
        | Stdin -> ("<stdin>", stdin)
        | File path -> (path, open_in path)
      in
      Fun.protect
        (fun () ->
          let lines = In_channel.input_lines ch in
          process_lines name lines)
        ~finally:(fun () -> close_in_noerr ch);

      if i + 1 < n_inputs then print_newline ())
    inputs
