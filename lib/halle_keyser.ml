open Types

type syllables = { arr : Syllable.t array; word : word }
(** with context *)

type constituent = syllables array
(** One syntactic constituent *)

type line = constituent array

let n_syllables : line -> int =
  Array.(
    fold_left (fun acc constituent ->
        fold_left ( + ) acc (map (fun s -> length s.arr) constituent)))
    0

(* For now we ignore the possiblity of extra-metrical syllables *)

(* type single_assignment =
  | Single of Syllable.t
  | Elided of (Syllable.t * Syllable.t)

let p str =
  let l = String.split_on_char ' ' str in
  let parser =
    let open Parser.Notation in
    let* info = Parse.parse_phone_info in
    let* () = Parser.end_ in
    Parser.pure info
  in
  List.map (fun s -> Parser.eval parser s |> Result.get_ok) l |> Syllable.of_raw

let ex_20 =
  {
    first_w = true;
    arr =
      [|
        Single (p "Y EH1 T") (* Yet *);
        Single (p "D IH1 R") (* dear- *);
        Elided (p "L IY0", p "AY1") (* -ly I *);
        Single (p "L AH1 V") (* love *);
        Elided (p "Y UW1", p "AE1 N D") (* you and *);
        Single (p "W UH1 D") (* would *);
        Single (p "B IY1") (* be *);
        Single (p "L AH1") (* lo- *);
        Single (p "V AH0 D") (* -ved *);
        Single (p "F EY1 N") (* fain *);
      |];
  } *)

type stress = Stressed_syll | Unstressed_syll | Sonorant_sequence
type assignment = { first_w : bool; stresses : stress array }

let check_end { first_w; stresses } =
  let x_idx = if first_w then 10 else 9 in
  if x_idx < Array.length stresses && stresses.(x_idx) <> Unstressed_syll then
    invalid_arg "Syllables at end need to be unstressed";
  if
    x_idx + 1 < Array.length stresses && stresses.(x_idx + 1) <> Unstressed_syll
  then invalid_arg "Syllables at end need to be unstressed"

let alt1_violations { first_w; stresses } =
  List.init (if first_w then 10 else 9) Fun.id
  |> List.filter (fun i ->
      let stress = stresses.(i) in
      if first_w then
        (* even indices are W, odd indices are S *)
        (i mod 2 = 0 && stress = Stressed_syll)
        || (i mod 2 = 1 && stress <> Stressed_syll)
      else
        (* even indices are S, odd indices are W *)
        (i mod 2 = 1 && stress = Stressed_syll)
        || (i mod 2 = 0 && stress <> Stressed_syll))

let alt2_violations { first_w; stresses } =
  List.init (if first_w then 10 else 9) Fun.id
  |> List.filter (fun i ->
      let stress = stresses.(i) in
      (* stressed syllable not in S position *)
      if first_w then i mod 2 = 0 && stress = Stressed_syll
      else i mod 2 = 1 && stress = Stressed_syll)

let alt3_violations { first_w; stresses } =
  (* TODO add in support for syntactic constituents. For now we just assume the whole line is one *)
  let len = if first_w then 10 else 9 in
  List.init len Fun.id
  |> List.filter (fun i ->
      let is_stress_maximum =
        i > 0
        && i + 1 < len
        && stresses.(i - 1) = Unstressed_syll
        && stresses.(i) = Stressed_syll
        && stresses.(i + 1) = Unstressed_syll
      in
      (* stress maximum not in S position *)
      if first_w then is_stress_maximum && i mod 2 = 0
      else is_stress_maximum && i mod 2 = 1)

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

let go () =
  let violations = alt1_violations ex_20 in
  let items_str = violations |> List.map string_of_int |> String.concat " " in
  Printf.printf "[ %s ]\n%!" items_str

(* let eval_assignment assn =  *)

let metrical (l : line) : bool = assert false
