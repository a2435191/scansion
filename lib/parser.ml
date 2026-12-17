type index = int
type err = { str : string; loc : index; reason : string option }
type 'a t = string -> index -> (int * 'a, err) result
type 'a parser = 'a t

let pure (a : 'a) : 'a t = fun _ _ -> Ok (0, a)

let err (fmt : ('b, unit, string, 'a t) format4) =
  Printf.ksprintf
    (fun reason str loc -> Error { reason = Some reason; str; loc })
    fmt

let print_err ?(ch = stderr) { str; loc; reason } =
  let open Printf in
  fprintf ch "Parse error: %s\n"
    (Option.value reason ~default:"<no message provided>");
  fprintf ch "%s\n" str;
  fprintf ch "%s^%d\n%!" (String.make loc ' ') loc

(* let err e = _ *)
let eval p ?(start = 0) str = Result.map snd (p str start)

let map (f : 'a -> 'b) (ma : 'a t) : 'b t =
 fun str start ->
  match ma str start with Error e -> Error e | Ok (i, a) -> Ok (i, f a)

let seq (mf : ('a -> 'b) t) (ma : 'a t) : 'b t =
 fun str start ->
  match mf str start with
  | Error e -> Error e
  | Ok (delta1, f) -> (
      match ma str (start + delta1) with
      | Error e -> Error e
      | Ok (delta2, a) -> Ok (delta1 + delta2, f a))

let bind (ma : 'a t) (f : 'a -> 'b t) : 'b t =
 fun str start ->
  match ma str start with
  | Error e -> Error e
  | Ok (delta1, a) -> (
      match f a str (start + delta1) with
      | Error e -> Error e
      | Ok (delta2, b) -> Ok (delta1 + delta2, b))

let bind_with_fn (p : 'a t) ?(name = "<unknown function>") (f : 'a -> 'b option)
    : 'b t =
 fun str start ->
  match p str start with
  | Error e -> Error e
  | Ok (delta, a) -> (
      match f a with
      | Some b -> Ok (delta, b)
      | None -> (err "bind_with_fn threw (calling %s)" name) str (start + delta)
      )

let either (p : 'a t) (q : 'a t) : 'a t =
 fun str start ->
  let p_result = p str start in
  if Result.is_ok p_result then p_result else q str start

let opt (p : 'a t) : 'a option t =
 fun str start ->
  match p str start with
  | Ok (delta, res) -> Ok (delta, Some res)
  | Error _ -> Ok (0, None)

let is_ok (p : 'a t) : bool t =
 fun str start ->
  match p str start with
  | Ok (delta, res) -> Ok (delta, true)
  | Error _ -> Ok (0, false)

module Notation = struct
  let ( <$> ) = map
  let ( <&> ) ma f = map f ma
  let ( <*> ) = seq
  let ( >>= ) = bind
  let ( let* ) = bind
  let ( ||| ) = either
end

open Notation

let expect_char c : unit t =
 fun str start ->
  let len = String.length str in
  if start + 1 > len then
    (err "Expected `%c`, but at end of string" c) str (start + 1)
  else if str.[start] != c then
    (err "Expected `%c`, but got `%c` instead" c str.[start]) str (start + 1)
  else Ok (1, ())

let space = expect_char ' '

let expect expected : unit t =
 fun str start ->
  let str_len = String.length str in
  let exp_len = String.length expected in
  if start + exp_len > str_len then
    (err "Expected to read %d chars but too few remaining" exp_len) str start
  else
    let rec go consumed_so_far =
      if consumed_so_far = exp_len then true
      else
        let c_exp = expected.[consumed_so_far] in
        let c_str = str.[start + consumed_so_far] in
        if c_exp = c_str then go (consumed_so_far + 1) else false
    in
    let ok = go 0 in
    if ok then Ok (exp_len, ())
    else (err "Expected to read %s" expected) str start

let end_ : unit t =
 fun str start ->
  let len = String.length str in
  assert (start <= len);
  if start = len then Ok (0, ()) else err "Expected no more chars" str start

let next n : string t =
  if n < 0 then invalid_arg "next n"
  else fun str start ->
    if n + start > String.length str then
      (err "Tried to read %d chars but too few remaining" n) str start
    else Ok (n, String.sub str start n)

(** Parse as many repeated [p] as possible. Returns in reversed order. Can
    return an empty list *)
let many_rev (p : 'a t) : 'a list t =
 fun str start ->
  let rec go consumed_so_far acc =
    match p str (start + consumed_so_far) with
    | Error _ -> (consumed_so_far, acc)
    | Ok (delta, result) -> go (consumed_so_far + delta) (result :: acc)
  in
  Ok (go 0 [])

let many p = List.rev <$> many_rev p

let many1 p =
  many p >>= fun l ->
  if List.is_empty l then err "many1: empty list" else pure l

let nonempty_word is_allowed : string t =
 fun str start ->
  let len = String.length str in
  if start >= len || not (is_allowed str.[start]) then
    err "nonempty_word: zero allowed chars to read" str start
  else
    let rec go i chars =
      assert (i <= len);
      if i = len then chars
      else
        let c = str.[i] in
        if is_allowed c then go (i + 1) (c :: chars) else chars
    in
    let chars = go start [] in
    assert (not List.(is_empty chars));
    let len = List.length chars in
    Ok (len, String.of_seq List.(to_seq (rev chars)))

let is_num_char : char -> bool = function '0' .. '9' -> true | _ -> false

let num : int t =
  bind_with_fn
    (nonempty_word is_num_char)
    int_of_string_opt ~name:"int_of_string_opt"
