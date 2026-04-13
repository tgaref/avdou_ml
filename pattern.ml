open Core

type t =
  | Simple of string
  | And of t * t
  | Or of t * t
  | Diff of t * t

let simple s = Simple s
let ( &&. ) p1 p2 = And (p1, p2)
let ( ||. ) p1 p2 = Or (p1, p2)
let ( --. ) p1 p2 = Diff (p1, p2)

let is_backup filename =
  String.is_suffix filename ~suffix:"~" ||
  (String.is_prefix (Filename.basename filename) ~prefix:"#")

let rec expand site_dir pat =
  match pat with
  | Simple p ->
      let full_pattern = if String.is_suffix site_dir ~suffix:"/" then site_dir ^ p else site_dir ^ "/" ^ p in
      (try 
         Array.to_list (Globlon.glob full_pattern)
         |> List.filter ~f:(fun f -> not (is_backup f))
       with _ -> [])
  | And (p1, p2) ->
      let l1 = expand site_dir p1 in
      let l2 = expand site_dir p2 in
      List.filter l1 ~f:(fun x -> List.mem l2 x ~equal:String.equal)
  | Or (p1, p2) ->
      let l1 = expand site_dir p1 in
      let l2 = expand site_dir p2 in
      List.dedup_and_sort (l1 @ l2) ~compare:String.compare
  | Diff (p1, p2) ->
      let l1 = expand site_dir p1 in
      let l2 = expand site_dir p2 in
      List.filter l1 ~f:(fun x -> not (List.mem l2 x ~equal:String.equal))
