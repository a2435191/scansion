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

(** [n_metrical_syllables first_w] is the number of metrical syllables (i.e. not
    counting the optional (x) positions at the end) *)
let n_metrical_syllables first_w = if first_w then 10 else 9

(** [is_S first_w i] returns whether index corresponds to an S-position *)
let is_S first_w i = (first_w && i mod 2 = 1) || ((not first_w) && i mod 2 = 0)

(** Stressed iff S position *)
let alt1_ok { first_w; stresses } i =
  if stresses.(i) = Stressed_syll then (* S position *)
    is_S first_w i
  else (* W position *)
    not (is_S first_w i)

(** Stressed only if S position *)
let alt2_ok { first_w; stresses } i =
  if stresses.(i) = Stressed_syll then (* S position *)
    is_S first_w i
  else true

(** "When a stressed syllable is located between two unstressed syllables in the
    same syntactic constituent within a line of verse, this syllable is called a
    stress maximum" *)
let is_stress_maximum { first_w; stresses } i =
  (* TODO add in support for syntactic constituents. For now we just assume the whole line is one *)
  i > 0
  && i + 1 < n_metrical_syllables first_w
  && stresses.(i - 1) = Unstressed_syll
  && stresses.(i) = Stressed_syll
  && stresses.(i + 1) = Unstressed_syll

(** Stress maximum only if S position *)
let alt3_ok assn i =
  if is_stress_maximum assn i then (* S position *)
    is_S assn.first_w i
  else true

let violations rule assn =
  List.init (n_metrical_syllables assn.first_w) Fun.id
  |> List.filter (Fun.negate (rule assn))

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

let print_violations ~name rule assn =
  let violations = violations rule assn in
  Printf.printf "%s: [ %s ]\n%!" name
    (violations |> List.map string_of_int |> String.concat " ")

let test () =
  print_violations ~name:"Alt. 1" alt1_ok ex_20;
  print_violations ~name:"Alt. 2" alt2_ok ex_20;
  print_violations ~name:"Alt. 3" alt3_ok ex_20

(* let eval_assignment assn =  *)

let metrical (l : line) : bool = assert false
