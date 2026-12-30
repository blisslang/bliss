[@deriving bliss_pretty]
type expr =
  | List(list(expr), Location.location)
  | Value_list(list(expr), Location.location)
  | String(string, Location.location)
  | Number(float, Location.location)
  | Symbol(string, Location.location);

let get_loc =
  fun
  | List(_, loc)
  | Value_list(_, loc)
  | String(_, loc)
  | Number(_, loc)
  | Symbol(_, loc) => loc;
