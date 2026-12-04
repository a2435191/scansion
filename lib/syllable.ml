open Types

type stress = Stressed | Unstressed
type t = { vowel : vowel; stress : stress; phones : phone_info array }

let stress_of_parsed_stress = function
  | One (* primary stress *) -> Stressed
  | Zero | Two -> Unstressed

let get_vowel_info =
  let rec go acc l =
    match (acc, l) with
    | None, [] -> invalid_arg "No vowel present"
    | Some info, [] -> info
    | Some _, Vowel _ :: _ -> invalid_arg "More than one vowel"
    | None, Vowel info :: tl -> go (Some info) tl
    | _, Nonvowel _ :: tl -> go acc tl
  in
  go None

let of_raw l =
  let vowel, s = get_vowel_info l in
  { vowel; stress = stress_of_parsed_stress s; phones = Array.of_list l }

let break_into_syllable_chunks l =
  let open List in
  let rec go curr_rev_syll acc = function
    | [] ->
        assert (not (is_empty curr_rev_syll));
        rev curr_rev_syll :: acc
    | [ Syllable_boundary ] -> invalid_arg "Ended on a syllable boundary!"
    | Syllable_boundary :: tl -> go [] (rev curr_rev_syll :: acc) tl
    | Phone p :: tl -> go (p :: curr_rev_syll) acc tl
  in
  if List.is_empty l then [] else rev (go [] [] l)

let of_parse_infos l =
  let chunks = break_into_syllable_chunks l in
  assert (not (List.is_empty chunks));
  List.map of_raw chunks

let phones_can_elide l r =
  match (l, r) with
  | Vowel _, Vowel _ -> true
  | Nonvowel nv, Vowel _ | Vowel _, Nonvowel nv -> sonorant_nonvowel nv
  | Nonvowel _, Nonvowel _ -> false

let can_elide ?(only_unstressed = true) l r =
  if only_unstressed && not (l.stress = Unstressed && r.stress = Unstressed)
  then false
  else phones_can_elide l.phones.(Array.length l.phones - 1) r.phones.(0)
