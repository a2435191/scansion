type index = int
type err = { str : string; loc : index; reason : string option }
type 'a t
type 'a parser = 'a t

val pure : 'a -> 'a t
val map : ('a -> 'b) -> 'a t -> 'b t
val eval : 'a t -> ?start:index -> string -> ('a, err) result
val seq : ('a -> 'b) t -> 'a t -> 'b t
val bind : 'a t -> ('a -> 'b t) -> 'b t
val bind_with_fn : 'a t -> ?name:string -> ('a -> 'b option) -> 'b t
val either : 'a t -> 'a t -> 'a t
val opt : 'a t -> 'a option t

val is_ok : 'a t -> bool t
(** Like [opt] but returns a bool indicating success *)

module Notation : sig
  val ( <$> ) : ('a -> 'b) -> 'a t -> 'b t
  (** [map] *)

  val ( <&> ) : 'a t -> ('a -> 'b) -> 'b t
  (** [map] but with arguments swapped *)

  val ( <*> ) : ('a -> 'b) t -> 'a t -> 'b t
  (** [seq] *)

  val ( >>= ) : 'a t -> ('a -> 'b t) -> 'b t
  (** [bind] *)

  val ( ||| ) : 'a t -> 'a t -> 'a t
  (** [either] *)

  val ( let* ) : 'a t -> ('a -> 'b t) -> 'b t
  (** [bind] *)
end

val expect_char : char -> unit t
val expect : string -> unit t
val space : unit t
val end_ : unit t
val next : index -> string t
val many_rev : 'a t -> 'a list t
val many : 'a t -> 'a list t

val many1 : 'a t -> 'a list t
(** Never returns an empty list *)

val nonempty_word : (char -> bool) -> string t
val num : int t
val print_err : ?ch:out_channel -> err -> unit
