open Containers;
open Types;

let numerical_op = (name, op_func) => (
  name,
  Value.Builtin_func(
    lhs =>
      Value.Builtin_func(
        rhs =>
          switch (lhs, rhs) {
          | (Value.Number(lhs), Value.Number(rhs)) => op_func(lhs, rhs)

          | _ => failwith(name ++ " expects two numbers")
          },
      ),
  ),
);

let print = value => {
  print_endline(Value.show_value(value));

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
