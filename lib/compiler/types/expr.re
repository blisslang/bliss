[@deriving bliss_pretty]
type expr =
  | List(list(expr), Location.location)
  | Value_list(list(expr), Location.location)
  | String(string, Location.location)
  | Number(float, Location.location)
  | Symbol(string, Location.location);
