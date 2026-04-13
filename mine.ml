open Core

type miner = Document.t -> Context.t

type t = {
  pattern : Pattern.t;
  workers : miner list;
  split_meta : bool;
}

let make pattern = {
  pattern;
  workers = [];
  split_meta = true;
}

let apply_miner m mine = { mine with workers = mine.workers @ [m] }

let execute site_dir (mine : t) =
  let files = Pattern.expand site_dir mine.pattern in
  let results = List.map files ~f:(fun file ->
    let exists = match Sys_unix.file_exists file with `Yes -> true | _ -> false in
    let is_dir = match Sys_unix.is_directory file with `Yes -> true | _ -> false in
    if exists && not is_dir then
      let doc = Document.load ~split_meta:mine.split_meta file in
      let ctx = List.fold mine.workers ~init:Context.empty ~f:(fun acc f -> Context.merge (f doc) acc) in
      Some (file, ctx)
    else
      None
  ) |> List.filter_opt in
  Context.from_assoc results
