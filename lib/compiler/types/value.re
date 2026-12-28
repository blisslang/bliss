type value =
  // Functions
  | Lambda({
      params: list(Ast.pattern),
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
  | Number(number) => Printf.sprintf("%.15g", number +. 0.)
  | Unit => "nil";

let describe_value =
  fun
  | Lambda(_) => "function"
  | List(_) => "list"
  | Boolean(_) => "boolean"
  | String(_) => "string"
  | Number(_) => "number"
  | Unit => "nil";

let rec equal_value = (lhs, rhs) =>
  switch (lhs, rhs) {
  | (List(lhs), List(rhs)) => List.equal(equal_value, lhs, rhs)
  | (Boolean(lhs), Boolean(rhs)) => Bool.equal(lhs, rhs)
  | (String(lhs), String(rhs)) => String.equal(lhs, rhs)
  | (Number(lhs), Number(rhs)) => Float.equal(lhs, rhs)
  | (Unit, Unit) => true

  // Functions are never equal, not even to themselves
  | _ => false
  };

let compare_value = (loc, lhs, rhs) =>
  switch (lhs, rhs) {
  | (Number(lhs), Number(rhs)) => Float.compare(lhs, rhs)
  | (String(lhs), String(rhs)) => String.compare(lhs, rhs)

  | _ =>
    Error.fail(
      loc,
      Error.Not_comparable(describe_value(lhs), describe_value(rhs)),
    )
  };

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
