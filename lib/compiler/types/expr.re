[@deriving bliss_pretty]
type expr =
  | List(list(expr))
  | Value_list(list(expr))
  | String(string)
  | Number(float)
  | Symbol(string);
