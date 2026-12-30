open Containers;

// let parse_value =
//   fun
//   | str when Option.is_some(Float.of_string_opt(str)) => Value.Number()
//   | "true" => Value.Boolean(true)
//   | "false" => Value.Boolean(false);

let parse_line = line =>
  switch (String.split(~by=" ", line)) {
  // | ["push", value] => Op.Push(Float.of_string_exn(value))
  | ["store", name] => Op.Store({ name: name })
  | ["load", name] => Op.Load({ name: name })

  | _ => failwith(Printf.sprintf("Unrecognized instruction: `%s`", line))
  };

let parse = code =>
  String.lines(code)
  |> List.map(String.trim)
  |> List.filter(l => !String.is_empty(l))
  |> List.map(parse_line);
