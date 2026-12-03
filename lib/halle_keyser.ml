open Types

let () = Printexc.record_backtrace true

type syllables = { arr : Syllable.t array; word : word }
(** with context *)

type constituent = syllables array
(** One syntactic constituent *)

type line = constituent array

let n_syllables_constituent : constituent -> int =
  Array.(fold_left (fun acc sylls -> acc + length sylls.arr)) 0

let n_syllables : line -> int =
  Array.(fold_left (fun acc c -> acc + n_syllables_constituent c)) 0

(* For now we ignore the possiblity of extra-metrical syllables *)

(* type single_assignment =
  | Single of Syllable.t
  | Elided of (Syllable.t * Syllable.t) *)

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

type stress = Stressed_syll | Unstressed_syll | Sonorant_sequence

let string_of_stress : stress -> string = function
  | Stressed_syll -> "/"
  | Unstressed_syll -> "_"
  | Sonorant_sequence -> "V"

type assignment = { first_w : bool; stresses : stress array }

let assignment_header = "(W) S  W  S  W  S  W  S  W  S (x)(x)"

let string_of_assignment { first_w; stresses } =
  String.make (if first_w then 0 else 3) ' '
  ^ String.concat ""
      Array.(
        to_list
          (map (fun stress -> " " ^ string_of_stress stress ^ " ") stresses))

let one_to_one_stress : Types.stress -> stress = function
  | Zero | Two -> Unstressed_syll
  | One (* primary stress *) -> Stressed_syll

let one_to_one_stresses : Syllable.t array -> stress array =
  Array.map (fun (s : Syllable.t) -> one_to_one_stress s.stress)

(** All possible assignments of stress *)
let stress_assignments arr : assignment list =
  let n = Array.length arr in
  if n = 10 then
    (* "If the number is ten, a one-to-one occupancy of positions by syllables is assumed" *)
    [ { first_w = true; stresses = one_to_one_stresses arr } ]
  else if n = 9 then
    (* "If the number is one less than ten, a check is made to determine if a one-to-one
        syllable-to-position assignment can be made by assuming a headless line" *)
    [ { first_w = false; stresses = one_to_one_stresses arr } ]
  else if n > 10 then
    (* "If the number of syllables is more than ten, a check is made to determine 
        whether the line contains any extra-metrical syllables, or whether two adjacent 
        syllables may be assigned to a single position..." *)
    let rec go i metric non_metric just_did_elision =
      (* i: which syllable. 
         metric: # metric positions left. 
         non_metric: # non_metric positions left (at end)
         just_did_elision: true iff the parent tried to do elision,
          so we don't do two in a row *)
      assert (0 <= i);
      assert (i <= n);
      assert (metric >= 0);
      assert (non_metric >= 0);

      if i = n then if metric = 0 then [ [] ] else []
      else
        let stress = one_to_one_stress arr.(i).stress in
        if metric = 0 then
          (* use extra non-metric syllables if we're out of metric ones *)
          if non_metric > 0 && stress = Unstressed_syll then
            List.(map (cons Unstressed_syll))
              (go (i + 1) metric (non_metric - 1) false)
          else []
        else
          (* Here we can elide or not. We try both *)
          let elide_now =
            if
              (not just_did_elision)
              && i + 1 < n
              && Syllable.can_elide arr.(i) arr.(i + 1)
            then
              List.(map (cons Sonorant_sequence))
                (go (i + 2) (metric - 1) non_metric true)
            else []
          in
          let dont_elide_now =
            List.(map (cons stress)) (go (i + 1) (metric - 1) non_metric false)
          in
          elide_now @ dont_elide_now
    in
    go 0 10 2 false
    |> List.map (fun stresses ->
        { first_w = true; stresses = Array.of_list stresses })
  else if n < 9 then []
  else assert false

let ex_20_assignments = stress_assignments ex_20_syllables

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
  ex_20_assignments
  |> List.iter (fun assn ->
      print_endline assignment_header;
      print_endline (string_of_assignment assn);
      print_violations ~name:"Alt. 1" alt1_ok assn;
      print_violations ~name:"Alt. 2" alt2_ok assn;
      print_violations ~name:"Alt. 3" alt3_ok assn;
      print_newline ())

(* let eval_assignment assn =  *)

let metrical (l : line) : bool = assert false
