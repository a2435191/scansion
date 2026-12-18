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

(* let () =
  let all = ref [] in
  let break = ref false in
  while not !break do
    match In_channel.input_line stdin with
    | None -> break := true
    | Some line -> (
        match check_line line with
        | None -> exit 1
        | Some word_info -> all := word_info :: !all)
  done;
  all := List.rev !all;
  (* let total = ref 0 in *)
  List.iter
    (fun wi ->
      (* let p () = Printf.printf "%s\n%!" (Print.string_of_word_info wi) in *)
      (* let syllables = break_by_syllable wi.syllables_flat in *)
      (* assert (not (List.is_empty syllables));
      (* List.iter (fun s -> if count_vowels s > 1 then p ()) syllables; *)
      let concat_map s f l = String.concat s (List.map f l) in
      Printf.printf "%d | %s | %s\n%!" (List.length syllables)
        (Print.string_of_word wi.word)
        (concat_map " - " (concat_map " " Print.string_of_phone_info) syllables); *)
      ignore (Sys.opaque_identity ()))
    !all *)
(* Printf.printf "%d\n%!" !total *)
(* let mean = float_of_int !total /. float_of_int (List.length !all) in
  Printf.printf "%f\n%!" mean *)
(* let () =
  while true do
    match In_channel.input_line stdin with
    | None -> exit 0
    | Some line -> check_line line
  done *)

(* let () =
  let filename = "data/cmudict.rep" in
  let ic = open_in filename in
  let store =
    try
      Loader.load
        ~callback:(fun _ line _ ->
          if not (Option.is_some (check_line line)) then exit 1)
        ic
    with e ->
      close_in_noerr ic;
      raise e
  in
  Printf.printf "%d words, %d definitions\n%!" (Loader.n_words store)
    (Loader.n_definitions store) *)

(* let poems = Poem.from_file "data/examples/halle-keyser-31.txt" in
  List.iter
    (fun constituents ->
      print_endline String.(concat " ; " (List.map (concat " ") constituents)))
    poems *)

open Halle_keyser

let p str =
  let l = String.split_on_char ' ' str in
  let parser =
    let open Parser.Notation in
    let* info = Parse.parse_phone_info in
    let* () = Parser.end_ in
    Parser.pure info
  in
  List.map (fun s -> Parser.eval parser s |> Result.get_ok) l |> Syllable.of_raw

(* let ex_20_syllables =
  [|
    "Y EH0 T" (* Yet *);
    "D IH1 R" (* dear- *);
    "L IY0" (* -ly *);
    "AY0" (* I *);
    "L AH1 V" (* love *);
    "Y UW0" (* you *);
    "AE0 N D" (* and *);
    "W UH0 D" (* would *);
    "B IY0" (* be *);
    "L AH1" (* lo- *);
    "V AH0 D" (* -ved *);
    "F EY1 N" (* fain *);
  |]
  |> Array.map p *)

(* let ex_20_assignments = stress_assignments ex_20_syllables *)

(* let test () =
  ex_20_assignments
  |> List.iter (fun assn ->
      print_endline assignment_header;
      print_endline (string_of_assignment assn);
      print_violations ~name:"Alt. 1" alt1_ok assn;
      print_violations ~name:"Alt. 2" alt2_ok assn;
      print_violations ~name:"Alt. 3" alt3_ok assn;
      print_newline ()) *)

(* let () = test () *)

let ex_20 =
  {
    first_w = true;
    stresses =
      [|
        Unstressed_syll;
        Stressed_syll;
        Sonorant_sequence;
        Stressed_syll;
        Sonorant_sequence;
        Unstressed_syll;
        Unstressed_syll;
        Stressed_syll;
        Unstressed_syll;
        Stressed_syll;
      |];
  }

let base_dictionary =
  let filename = "data/cmudict.rep" in
  let ic = open_in filename in
  try
    Loader.load
      ~callback:(fun _ line _ ->
        if not (Option.is_some (check_line line)) then exit 1)
      ic
  with e ->
    close_in_noerr ic;
    raise e

let missing = "F AH1" ^ String.concat "" (List.init 15 (Fun.const " - F AH0"))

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
