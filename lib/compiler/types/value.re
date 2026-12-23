type value =
  // Functions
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
  name: string,
  vars: Hashtbl.t(string, value),
  parent: option(env),
};

let rec show_value =
  fun
  | Lambda(_) => "<function>"
  | List(items) =>
    Printf.sprintf("[%s]", String.concat(" ", List.map(show_value, items)))
  | Boolean(bool) => string_of_bool(bool)
  | String(string) => string
  | Number(number) => Printf.sprintf("%.15g", number)
  | Unit => "nil";

let rec show_env = env =>
  switch (env.parent) {
  | None => env.name

  | Some(parent) =>
    let vars =
      Hashtbl.fold(
        (name, value, vars) =>
          [Printf.sprintf("%s = %s", name, show_value(value)), ...vars],
        env.vars,
        [],
      );

    Printf.sprintf(
      "%s > %s { %s }",
      show_env(parent),
      env.name,
      String.concat(", ", vars),
    );
  };
