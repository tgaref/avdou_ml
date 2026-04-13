open Core

type t = {
  site_dir : string;
  public_dir : string;
  templates : (string, Mustache.t) Hashtbl.t;
  rules : Build_rule.t list;
  copies : Build_rule.copy list;
}

let make site_dir public_dir = {
  site_dir;
  public_dir;
  templates = Hashtbl.create (module String);
  rules = [];
  copies = [];
}

let add_rule rule site =
  { site with rules = rule :: site.rules }

let add_copy copy site =
  { site with copies = copy :: site.copies }

let set_templates tpls site =
  let tbl = Hashtbl.create (module String) in
  List.iter tpls ~f:(fun (k, v) -> Hashtbl.set tbl ~key:k ~data:v);
  { site with templates = tbl }

let load_templates path =
  let open Bos in
  match OS.Dir.contents (Fpath.v path) with
  | Ok files ->
      List.map files ~f:(fun f ->
        let name = Fpath.to_string (Fpath.base f) in
        match OS.File.read f with
        | Ok content -> (name, Mustache.of_string content)
        | Error (`Msg m) -> failwith m
      )
  | Error (`Msg m) -> failwith m
