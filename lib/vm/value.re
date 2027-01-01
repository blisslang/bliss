// This would be identical to `value` from the compiler in the future when we support all its value types
[@deriving bliss_pretty]
type value =
  | Number(float)
  | String(string)
  | Boolean(bool)
  | Unit;

let to_string =
  fun
  | Number(number) => Printf.sprintf("%.15g", number +. 0.)
  | String(text) => text
  | Boolean(true) => "true"
  | Boolean(false) => "false"
  | Unit => "nil";
