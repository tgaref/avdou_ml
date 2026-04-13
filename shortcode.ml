open Core
open Angstrom

type config = (string, string list -> string) Hashtbl.t

let is_alphanum = function
  | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' -> true
  | _ -> false

let whitespace =
  skip_while (fun c -> Char.is_whitespace c)

let braced =
  fix (fun braced ->
    char '{' *>
    many (
      (take_while1 (fun c -> not (Char.equal c '{' || Char.equal c '}')))
      <|>
      (braced >>| fun s -> "{" ^ s ^ "}")
    )
    <* char '}' >>| String.concat ~sep:""
  )

let shortcode table =
  char '\\' *>
  take_while1 is_alphanum >>= fun name ->
  many (whitespace *> braced) >>= fun args ->
  match args with
  | [] -> return ("\\" ^ name)
  | _ ->
      (match Hashtbl.find table name with
       | Some f -> return (f args)
       | None ->
           let args_str = List.map args ~f:(fun a -> "{" ^ a ^ "}") |> String.concat ~sep:"" in
           return ("\\" ^ name ^ args_str))

let text_chunk =
  take_while1 (fun c -> not (Char.equal c '\\'))

let backslash_literal =
  char '\\' *> any_char >>= fun c ->
  return (Printf.sprintf "\\%c" c)

let process table =
  many (choice [ shortcode table; text_chunk; backslash_literal ]) >>| String.concat ~sep:""

let expand table input =
  match parse_string ~consume:All (process table) input with
  | Ok s -> s
  | Error _ -> input

let compiler table doc =
  let new_content = expand table doc.Document.content in
  Lwt.return (Document.with_content new_content doc)
