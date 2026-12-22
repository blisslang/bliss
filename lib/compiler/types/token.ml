type token =
  | L_paren
  | R_paren
  | L_bracket
  | R_bracket
  | String of string
  | Number of float
  | Symbol of string
[@@deriving bliss_pretty]
