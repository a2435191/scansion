open Types

type t = { vowel : vowel; stress : stress; phones : phone_info array }

val of_parse_infos : syllable_parse_info list -> t list
