[@deriving bliss_pretty]
type token =
  | L_paren
  | R_paren
  | L_bracket
  | R_bracket
  | String(string)
  | Number(float)
  | Symbol(string);
