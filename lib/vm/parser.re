open Containers;

// These parse_{string,value} are very similar to whats in the current lexer
// But we want them separate and standalone to be able to in the future self-host the compiler etc.

let parse_string = input => {
  let rec aux = value =>
    fun
    // End of string
    | ['"'] => List.rev(value) |> String.of_list

    // Escape sequences
    | ['\\', escaped, ...rest] => {
        let escape_char =
          switch (escaped) {
          | 'n' => '\n'
          | 't' => '\t'
          | 'r' => '\r'
          | '"' => '"'
          | '\\' => '\\'

          | other =>
            failwith(Printf.sprintf("Unknown escape sequence `\\%c`", other))
          };

        aux([escape_char, ...value], rest);
      }

    | []
    | ['"', ..._] => failwith("String must end with the line")

    // Regular character
    | [c, ...rest] => aux([c, ...value], rest);

  aux([], input);
};

let parse_value =
  fun
  // Primitive values
  | "nil" => Value.Unit
  | "true" => Value.Boolean(true)
  | "false" => Value.Boolean(false)

  // Other values, need to be parsed
  | text =>
    switch (String.to_list(text), Float.of_string_opt(text)) {
    | (['"', ...rest], _) => Value.String(parse_string(rest))
    | (_, Some(number)) => Value.Number(number)

    | _ => failwith(Printf.sprintf("Unknown value `%s`", text))
    };

let parse_line = line =>
  switch (String.split(~by=" ", line)) {
  | ["push", ...value_strings] =>
    // A string can have spaces in it, so everything after push is put together again
    let value = parse_value(String.concat(" ", value_strings));

    Op.Push({ value: value });

  | ["load", name] => Op.Load({ name: name })

  | ["store", name] => Op.Store({ name: name })

  | ["pop"] => Op.Pop

  | ["intrinsic", name, args_string] =>
    let args =
      switch (Int.of_string(args_string)) {
      | Some(value) => value

      | None => failwith("Malformed instruction `intrinsic name args`")
      };

    Op.Intrinsic({
      name,
      args,
    });

  | _ => failwith(Printf.sprintf("Unrecognized instruction: `%s`", line))
  };

// Every op gets the place from the closest `file` and `loc` above it
let rec parse_lines = (file, loc, ops) =>
  fun
  | [] => List.rev(ops)

  | [line, ...rest] =>
    switch (String.split(~by=" ", line), loc) {
    // The path can have spaces in it, so its put together again
    | (["file", ...path], _) =>
      parse_lines(String.concat(" ", path), None, ops, rest)

    | (["loc", start, stop], _) =>
      let loc =
        Location.{
          file,
          start: Int.of_string_exn(start),
          stop: Int.of_string_exn(stop),
        };

      parse_lines(file, Some(loc), ops, rest);

    // An op, and we know its place -> save them together
    | (_, Some(op_loc)) =>
      let op_kind = parse_line(line);
      let op =
        Op.{
          op_kind,
          op_loc,
        };

      parse_lines(file, loc, [op, ...ops], rest);

    // An op, but there hasnt been any loc yet -> the file is wrong
    | (_, None) =>
      failwith(Printf.sprintf("Expected `loc` before `%s`", line))
    };

let parse = code => {
  let lines =
    String.lines(code)
    |> List.map(String.trim)
    |> List.filter(line => !String.is_empty(line));

  switch (lines) {
  | [header, ..._] when String.starts_with(~prefix="file ", header) =>
    parse_lines("", None, [], lines)

  | _ => failwith("Expected instruction `file name` at the top")
  };
};
