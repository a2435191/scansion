type index = int
type 'a t = string -> index -> (int * 'a) option

let pure (a : 'a) : 'a t = fun _ _ -> Some (0, a)
let err : 'a t = fun _ _ -> None

let map (f : 'a -> 'b) (ma : 'a t) : 'b t =
 fun str start ->
  match ma str start with None -> None | Some (i, a) -> Some (i, f a)

let seq (mf : ('a -> 'b) t) (ma : 'a t) : 'b t =
 fun str start ->
  match mf str start with
  | None -> None
  | Some (delta1, f) -> (
      match ma str (start + delta1) with
      | None -> None
      | Some (delta2, a) -> Some (delta1 + delta2, f a))

let bind (ma : 'a t) (f : 'a -> 'b t) : 'b t =
 fun str start ->
  match ma str start with
  | None -> None
  | Some (delta1, a) -> (
      match f a str (start + delta1) with
      | None -> None
      | Some (delta2, b) -> Some (delta1 + delta2, b))

let either (p : 'a t) (q : 'a t) : 'a t =
 fun str start ->
  let p_result = p str start in
  if Option.is_some p_result then p_result else q str start

module Notation = struct
  let ( <$> ) = map
  let ( <&> ) ma f = map f ma
  let ( <*> ) = seq
  let ( >>= ) = bind
  let ( ||| ) = either
end

open Notation

let expect c : unit t =
 fun str start ->
  let len = String.length str in
  if start + 1 > len || str.[start] != c then None else Some (1, ())

let space = expect ' '

let end_ : unit t =
 fun str start ->
  let len = String.length str in
  assert (start <= len);
  if start = len then Some (0, ()) else None

let next n : string t =
  if n < 0 then invalid_arg "next n"
  else fun str start ->
    if n + start > String.length str then None
    else Some (n, String.sub str start n)
