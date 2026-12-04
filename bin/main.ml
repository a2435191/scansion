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

let ex_20_syllables =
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
  |> Array.map p

let ex_20_assignments = stress_assignments ex_20_syllables

let test () =
  ex_20_assignments
  |> List.iter (fun assn ->
      print_endline assignment_header;
      print_endline (string_of_assignment assn);
      print_violations ~name:"Alt. 1" alt1_ok assn;
      print_violations ~name:"Alt. 2" alt2_ok assn;
      print_violations ~name:"Alt. 3" alt3_ok assn;
      print_newline ())

let () = test ()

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
