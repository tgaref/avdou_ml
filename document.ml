open Core

type t = {
  path : string;
  content : string;
  meta : Context.t;
}

let with_content content doc = { doc with content }

let split_front_matter txt =
  let sep = "---" in
  match String.substr_index txt ~pattern:sep with
  | Some 0 ->
      let rest = String.drop_prefix txt (String.length sep) in
      (match String.substr_index rest ~pattern:sep with
       | Some i ->
           let header = String.prefix rest i in
           let content = String.drop_prefix rest (i + String.length sep) in
           (Some (String.strip header), content)
       | None -> (None, txt))
  | _ -> (None, txt)

let rec yaml_to_yojson (v : Yaml.value) : Yojson.Safe.t =
  match v with
  | `Null -> `Null
  | `Bool b -> `Bool b
  | `Float f -> `Float f
  | `String s -> `String s
  | `A l -> `List (List.map l ~f:yaml_to_yojson)
  | `O l -> `Assoc (List.map l ~f:(fun (k, v) -> (k, yaml_to_yojson v)))

let parse_context s =
  match Yaml.of_string s with
  | Ok v -> yaml_to_yojson v
  | Error (`Msg m) -> failwith m

let load ~split_meta path =
  let open Bos in
  match OS.File.read (Fpath.v path) with
  | Ok content ->
      if split_meta then
        let header, rest = split_front_matter content in
        match header with
        | None -> { path; content = rest; meta = Context.empty }
        | Some h -> { path; content = rest; meta = parse_context h }
      else
        { path; content; meta = Context.empty }
  | Error (`Msg m) -> failwith m

let markdown_compiler doc =
  let open Bos in
  let extensions = [
    "smart";
    "latex_macros";
    "fenced_code_blocks";
    "pipe_tables";
    "grid_tables";
    "header_attributes";
    "auto_identifiers";
    "tex_math_dollars";
    "raw_html";
    "fenced_divs";
    "abbreviations";
    "native_divs"
  ] in
  let input_format = "markdown+" ^ String.concat extensions ~sep:"+" in
  let output_format = "html5+raw_html" in
  let cmd = Cmd.(v "pandoc" % "-f" % input_format % "-t" % output_format % "--mathjax") in
  match OS.Cmd.(run_io cmd (in_string doc.content) |> out_string) with
  | Ok (html, _) -> Lwt.return (with_content html doc)
  | Error (`Msg m) -> failwith ("Pandoc error: " ^ m)
