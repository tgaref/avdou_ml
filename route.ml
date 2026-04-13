open Core

type t = string -> string

let id path = path

let set_extension ext path =
  Fpath.(v path |> set_ext ext |> to_string)

let nice path =
  let p = Fpath.v path in
  let dir = Fpath.parent p in
  let base_name = Fpath.rem_ext (Fpath.base p) in
  Fpath.(dir // base_name / "index.html" |> to_string)
