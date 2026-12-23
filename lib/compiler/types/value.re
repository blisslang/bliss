type value =
  // Functions
  | Builtin_func(list(value) => value)
  | Lambda({
      params: list(string),
      body: list(Ast.node),
      env,
    })
  // Lists
  | List(list(value))
  // Primitive values
  | Boolean(bool)
  | String(string)
  | Number(float)
  | Unit

and env = {
  vars: Hashtbl.t(string, value),
  parent: option(env),
};

let rec show_value =
  fun
  | Builtin_func(_)
  | Lambda(_) => "<function>"
  | List(items) =>
    "[" ++ String.concat(" ", List.map(show_value, items)) ++ "]"
  | Boolean(bool) => string_of_bool(bool)
  | String(string) => string
  | Number(number) => Printf.sprintf("%.15g", number)
  | Unit => "nil";
