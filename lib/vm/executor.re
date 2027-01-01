open Containers;

let vars = Hashtbl.create(8);

let execute_push = (value, stack) => [value, ...stack];

let execute_load = (name, stack) => {
  let value =
    switch (Hashtbl.find_opt(vars, name)) {
    | Some(value) => value
    | None => failwith(Printf.sprintf("Variable `%s` is not defined", name))
    };

  execute_push(value, stack);
};

let execute_store = (name, value, rest) => {
  Hashtbl.replace(vars, name, value);

  rest;
};

let execute_print = (value, rest) => {
  Printf.printf("%g\n", value);

  rest;
};

let execute = ops => {
  let step = (stack, op) =>
    switch (op, stack) {
    | (Op.Push({ value }), _) => execute_push(value, stack)
    | (Op.Load({ name }), _) => execute_load(name, stack)
    | (Op.Store({ name }), [value, ...rest]) =>
      execute_store(name, value, rest)

    | (op, _) =>
      failwith(
        Printf.sprintf(
          "TODO: Operation not implemented yet: %s",
          Op.show_op_kind(op),
        ),
      )
    };

  List.fold_left(step, [], ops);
};
