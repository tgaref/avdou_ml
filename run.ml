open Core
open Lwt.Infix

let apply_filters filters doc =
  Lwt_list.fold_left_s (fun acc f -> f acc) doc filters

let rec yojson_to_mustache (v : Yojson.Safe.t) : Mustache.Json.value =
  match v with
  | `Null -> `Null
  | `Bool b -> `Bool b
  | `Int i -> `Float (Float.of_int i)
  | `Intlit s -> `Float (Float.of_string s)
  | `Float f -> `Float f
  | `String s -> `String s
  | `List l -> `A (List.map l ~f:yojson_to_mustache)
  | `Assoc l -> `O (List.map l ~f:(fun (k, v) -> (k, yojson_to_mustache v)))

let apply_templates site templates doc =
  let meta = doc.Document.meta in
  let content = List.fold templates ~init:doc.Document.content ~f:(fun current_content (tmpl_name, ctx) ->
    let template =
      match Hashtbl.find site.Site.templates tmpl_name with
      | Some t -> t
      | None -> failwith ("Template " ^ tmpl_name ^ " not found")
    in
    let merged_ctx = Context.merge meta ctx in
    let final_ctx = Context.insert "content" (`String current_content) merged_ctx in
    match yojson_to_mustache final_ctx with
    | (`O _ | `A _) as data -> Mustache.render ~strict:false template data
    | _ -> failwith "Final context must be an object or list"
  ) in
  { doc with content }

let fix_alpine_attributes html =
  let open Re in
  let re = Pcre.regexp "data-x-" in
  replace ~all:true re ~f:(fun _ -> "x-") html

let write_to_file site_dir public_dir route doc =
  let rel_path =
    match Fpath.relativize ~root:(Fpath.v site_dir) (Fpath.v doc.Document.path) with
    | Some p -> Fpath.to_string p
    | None -> doc.Document.path
  in
  let dst_path = route rel_path in
  let dst_full = Fpath.(v public_dir // v dst_path) in
  let content = fix_alpine_attributes doc.Document.content in
  let open Bos in
  match OS.Dir.create (Fpath.parent dst_full) with
  | Ok _ ->
      (match OS.File.write dst_full content with
       | Ok _ -> Lwt.return_unit
       | Error (`Msg m) -> Lwt.fail_with m)
  | Error (`Msg m) -> Lwt.fail_with m

let execute_rule site (rule : Build_rule.t) =
  let files = Pattern.expand site.Site.site_dir rule.pattern in
  Lwt_list.iter_p (fun file ->
    let exists = match Sys_unix.file_exists file with `Yes -> true | _ -> false in
    let is_dir = match Sys_unix.is_directory file with `Yes -> true | _ -> false in
    if exists && not is_dir then
      let doc = Document.load ~split_meta:rule.split_meta file in
      apply_filters rule.filters doc >>= fun doc ->
      let doc = apply_templates site rule.templates doc in
      write_to_file site.Site.site_dir site.Site.public_dir rule.route doc
    else
      Lwt.return_unit
  ) files

let execute_copy site (copy : Build_rule.copy) =
  let files = Pattern.expand site.Site.site_dir copy.copy_pattern in
  Lwt_list.iter_p (fun src ->
    let exists = match Sys_unix.file_exists src with `Yes -> true | _ -> false in
    let is_dir = match Sys_unix.is_directory src with `Yes -> true | _ -> false in
    if exists && not is_dir then
      let rel_path =
        match Fpath.relativize ~root:(Fpath.v site.Site.site_dir) (Fpath.v src) with
        | Some p -> Fpath.to_string p
        | None -> src
      in
      let dst_path = copy.copy_route rel_path in
      let dst_full = Fpath.(v site.Site.public_dir // v dst_path) in
      let open Bos in
      match OS.Dir.create (Fpath.parent dst_full) with
      | Ok _ ->
          (match OS.File.read (Fpath.v src) with
           | Ok content ->
               (match OS.File.write dst_full content with
                | Ok _ -> Lwt.return_unit
                | Error (`Msg m) -> Lwt.fail_with m)
           | Error (`Msg m) -> Lwt.fail_with m)
      | Error (`Msg m) -> Lwt.fail_with m
    else
      Lwt.return_unit
  ) files

let build site =
  let copies = Lwt_list.iter_p (execute_copy site) site.Site.copies in
  let rules = Lwt_list.iter_p (execute_rule site) site.Site.rules in
  Lwt.join [copies; rules]

let clean site =
  let open Bos in
  match OS.Dir.delete ~recurse:true (Fpath.v site.Site.public_dir) with
  | Ok _ -> Lwt.return_unit
  | Error (`Msg m) -> Lwt.fail_with m

let serve site port =
  let open Async in
  let open Cohttp_async in
  let public_dir = if String.is_suffix site.Site.public_dir ~suffix:"/" then String.drop_suffix site.Site.public_dir 1 else site.Site.public_dir in
  let callback ~body:_ _addr req =
    let path = Uri.path (Cohttp.Request.uri req) in
    let file_path = public_dir ^ path in
    let file_path = if String.is_suffix file_path ~suffix:"/" then file_path ^ "index.html" else file_path in
    printf "Request: %s -> %s\n%!" path file_path;
    let exists = match Sys_unix.file_exists file_path with `Yes -> true | _ -> false in
    let is_dir = match Sys_unix.is_directory file_path with `Yes -> true | _ -> false in
    if exists && not is_dir then
      Server.respond_with_file file_path
    else if is_dir then
      let index_path = file_path ^ "/index.html" in
      if match Sys_unix.file_exists index_path with `Yes -> true | _ -> false then
        Server.respond_with_file index_path
      else
        Server.respond_string ~status:`Not_found "Not Found"
    else
      Server.respond_string ~status:`Not_found "Not Found"
  in
  printf "Serving %s at http://localhost:%d\n%!" public_dir port;
  Server.create ~on_handler_error:`Ignore (Tcp.Where_to_listen.of_port port) callback
  >>= fun _ -> Deferred.never ()
