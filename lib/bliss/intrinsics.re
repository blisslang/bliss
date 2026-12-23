open Containers;
open Types;

let call = (name, args) =>
  Value.(
    switch (name, args) {
    // Math
    | ("@+", [Number(lhs), Number(rhs)]) => Number(Float.(lhs + rhs))
    | ("@-", [Number(lhs), Number(rhs)]) => Number(Float.(lhs - rhs))
    | ("@*", [Number(lhs), Number(rhs)]) => Number(Float.(lhs * rhs))
    | ("@/", [Number(lhs), Number(rhs)]) => Number(Float.(lhs / rhs))

    // Comparisons
    | ("@<", [Number(lhs), Number(rhs)]) => Boolean(Float.(lhs < rhs))
    | ("@=", [Number(lhs), Number(rhs)]) => Boolean(Float.equal(lhs, rhs))

    // Strings
    | ("@concat", [String(lhs), String(rhs)]) => String(lhs ++ rhs)
    | ("@show", [value]) => String(show_value(value))

    // I/O
    | ("@print", [String(text)]) =>
      print_endline(text);
      Unit;

    | _ =>
      failwith(
        Printf.sprintf("Unknown intrinsic or wrong arguments: %s", name),
      )
    }
  );
