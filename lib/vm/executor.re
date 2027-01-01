open Containers;

let run_intrinsic =
  Value.(
    fun
    // Math
    | ("@+", [Number(lhs), Number(rhs)]) => Number(Float.(lhs + rhs))
    | ("@-", [Number(lhs), Number(rhs)]) => Number(Float.(lhs - rhs))
    | ("@*", [Number(lhs), Number(rhs)]) => Number(Float.(lhs * rhs))

    // Formatting
    | ("@show", [value]) => String(Value.to_string(value))
    | ("@println", [String(text)]) => {
        print_string(text ++ "\n");
        Unit;
      }

    | _ => failwith("Unknown intrinsic or wrong arguments")
  );

let vars = Hashtbl.create(8);

let show_vars = vars =>
  Hashtbl.to_list(vars)
  |> List.map(((name, value)) =>
       Printf.sprintf("  %s = %s", name, Value.show_value(value))
     )
  |> String.concat(",\n")
  |> Printf.sprintf("{\n%s\n}");

let execute_push = (value, stack) => [value, ...stack];

let execute_load = (name, stack) =>
  switch (Hashtbl.find_opt(vars, name)) {
  | Some(value) => [value, ...stack]

  | None => failwith(Printf.sprintf("Variable `%s` is not defined", name))
  };

let execute_store = (name, value, stack) => {
  Hashtbl.replace(vars, name, value);

  // A variable binding gives back its value, so we push the value back onto the top of the stack
  [value, ...stack];
};

let execute_pop = stack => stack;

let execute_intrinsic = (name, args, stack) => {
  let (arg_values, rest) = List.take_drop(args, stack);
  let got_args = List.length(arg_values);

  if (got_args < args) {
    failwith(
      Printf.sprintf(
        "Not enough arguments passed to intrinsic `%s`, got %d, expected %d",
        name,
        got_args,
        args,
      ),
    );
  };

  // List.take_drop gives the arg values in the reverse order they are supposed to be used
  // So we have to reverse them before sending them to the intrinsic
  let result = run_intrinsic((name, List.rev(arg_values)));

  [result, ...rest];
};

let execute = ops => {
  let step = (stack, current_op) => {
    let Op.{ op_kind, op_loc } = current_op;

    Printf.eprintf("\nOP: %s\n", Op.show_op_kind(op_kind));
    prerr_endline(">>>");
    Printf.eprintf("BEFORE VARS:\n%s\n", show_vars(vars));
    Printf.eprintf(
      "BEFORE STACK: [ %s ]\n",
      List.map(Value.show_value, stack) |> String.concat(", "),
    );

    let new_stack =
      switch (op_kind, stack) {
      | (Op.Push({ value }), _) => execute_push(value, stack)

      | (Op.Load({ name }), _) => execute_load(name, stack)

      | (Op.Store({ name }), [value, ...rest]) =>
        execute_store(name, value, rest)

      | (Op.Pop, [value, ...rest]) => execute_pop(rest)

      | (Op.Intrinsic({ name, args }), _) =>
        execute_intrinsic(name, args, stack)

      | (Op.Store(_) | Op.Pop, []) => failwith("The stack is empty")
      };

    prerr_endline("---");
    Printf.eprintf("AFTER VARS:\n%s\n", show_vars(vars));
    Printf.eprintf(
      "AFTER STACK: [ %s ]\n",
      List.map(Value.show_value, new_stack) |> String.concat(", "),
    );

    new_stack;
  };

  List.fold_left(step, [], ops);
};
