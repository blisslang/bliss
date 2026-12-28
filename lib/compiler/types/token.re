[@deriving bliss_pretty]
type token =
  | L_paren
  | R_paren
  | L_bracket
  | R_bracket
  | String(string)
  | Number(float)
  | Symbol(string);

let token_to_code =
  fun
  | L_paren => "("
  | R_paren => ")"
  | L_bracket => "["
  | R_bracket => "]"
  | String(string) => Printf.sprintf("\"%s\"", string)
  | Number(number) => Float.to_string(number)
  | Symbol(symbol) => symbol;
