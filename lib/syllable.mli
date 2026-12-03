open Types

type t = { vowel : vowel; stress : stress; phones : phone_info array }

val of_parse_infos : syllable_parse_info list -> t list

val phones_can_elide : phone_info -> phone_info -> bool
(** [phones_can_elide l r] returns whether the sounds [l] and [r] can be merged.
    In other words whether ([l], [r]) is a {i sonorant sequence} (see bottom of
    p. 223, Halle and Keyser 1972) *)

val can_elide : t -> t -> bool
(** [can_elide l r] is ike [phones_can_elide] but for syllables; the last sound
    of [l] and the first sound of [r] are passed to [phones_can_elide] *)

val of_raw : phone_info list -> t
