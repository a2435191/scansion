open Type

type 'v t = (string * 'v list) list
(** [`v t] is the type of stores with values [`v] *)

let add word value (store : 'v t) : 'v t =
  let existing_values = Option.value ~default:[] (List.assoc_opt word store) in
  let new_values = value :: existing_values in
  let store' = List.remove_assoc word store in
  (word, new_values) :: store'
