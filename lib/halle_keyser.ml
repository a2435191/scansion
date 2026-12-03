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

type single_assignment =
  | Single of Syllable.t
  | Elided of (Syllable.t * Syllable.t)

type assignment = { first_w : bool; arr : single_assignment array }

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
  }

let metrical (l : line) : bool = assert false
