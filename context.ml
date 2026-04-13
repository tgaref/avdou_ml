open Core

type t = Yojson.Safe.t

let empty = `Assoc []

let from_assoc l = `Assoc l

let merge (c1 : t) (c2 : t) : t =
  match (c1, c2) with
  | (`Assoc l1, `Assoc l2) ->
      (* Right-biased merge as in Haskell (KM.union b a) *)
      let m = Hashtbl.create (module String) in
      List.iter l1 ~f:(fun (k, v) -> Hashtbl.set m ~key:k ~data:v);
      List.iter l2 ~f:(fun (k, v) -> Hashtbl.set m ~key:k ~data:v);
      `Assoc (Hashtbl.to_alist m)
  | (_, `Assoc _) -> c2
  | (`Assoc _, _) -> c1
  | _ -> c2

let insert k v ctx =
  match ctx with
  | `Assoc l ->
      let filtered = List.filter l ~f:(fun (k', _) -> not (String.equal k k')) in
      `Assoc ((k, v) :: filtered)
  | _ -> `Assoc [(k, v)]

let lookup k = function
  | `Assoc l -> List.Assoc.find l ~equal:String.equal k
  | _ -> None
