open Containers;
open Types;

let numerical_op = (name, op_func) => (
  name,
  Value.Builtin_func(
    fun
    | [Value.Number(lhs), Value.Number(rhs)] => op_func(lhs, rhs)

    | _ => failwith(name ++ " expects two numbers"),
  ),
);

let print = args => {
  let texts = List.map(Value.show_value, args);

  print_endline(String.concat(" ", texts));

  Value.Unit;
};

let builtins =
  [
    // Mathematical operations
    numerical_op("+", (lhs, rhs) => Value.Number(Float.(lhs + rhs))),
    numerical_op("-", (lhs, rhs) => Value.Number(Float.(lhs - rhs))),
    numerical_op("*", (lhs, rhs) => Value.Number(Float.(lhs * rhs))),
    numerical_op("/", (lhs, rhs) => Value.Number(Float.(lhs / rhs))),
    // Comparisons
    numerical_op("<", (lhs, rhs) => Value.Boolean(Float.(lhs < rhs))),
    numerical_op(">", (lhs, rhs) => Value.Boolean(Float.(lhs > rhs))),
    numerical_op("=", (lhs, rhs) => Value.Boolean(Float.equal(lhs, rhs))),
    // I/O
    ("print", Value.Builtin_func(print)),
  ]
  |> Hashtbl.of_list;
