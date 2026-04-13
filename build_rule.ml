open Core

type t = {
  pattern : Pattern.t;
  filters : (Document.t -> Document.t Lwt.t) list;
  templates : (string * Context.t) list;
  route : Route.t;
  split_meta : bool;
}

type copy = {
  copy_pattern : Pattern.t;
  copy_route : Route.t;
}

let make pattern = {
  pattern;
  filters = [];
  templates = [];
  route = Route.id;
  split_meta = true;
}

let apply_compiler f rule = { rule with filters = rule.filters @ [f] }
let apply_template t c rule = { rule with templates = rule.templates @ [(t, c)] }
let route_to r rule = { rule with route = r }
let set_split_meta b rule = { rule with split_meta = b }
