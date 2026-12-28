open Containers;
open Types;

Stdlib.Random.self_init();

let or_nil = Option.get_or(~default=Value.Unit);

// Whole characters and not bytes, so å is one character
let chars = text => Utf8_string.(of_string_exn(text) |> to_list);
let char_to_string = char => Utf8_string.(of_list([char]) |> to_string);

let idx_value = idx => Value.Number(Float.of_int(idx));

// Splits a format at every %, e.g. "Hi %!" -> ["Hi ", "!"], but %% becomes a normal %
// Goes through it backwards, so %%% is a value and then a normal %, e.g. 50%
let split_format = format => {
  let rec aux = (part, parts) =>
    fun
    | [] => [String.of_list(part), ...parts]

    | ['%', '%', ...rest] => aux(['%', ...part], parts, rest)
    | ['%', ...rest] => aux([], [String.of_list(part), ...parts], rest)

    | [c, ...rest] => aux([c, ...part], parts, rest);

  aux([], [], String.to_list(format) |> List.rev);
};

// Puts a value between every part, e.g. ["Hi ", "!"] and ["Ada"] -> "Hi Ada!"
let rec fill_format = (parts, values) =>
  switch (parts, values) {
  | ([part, ...parts], [value, ...values]) =>
    part ++ Value.show_value(value) ++ fill_format(parts, values)

  | (parts, _) => String.concat("", parts)
  };

// The apply function calls a bliss function, e.g. the one passed to list/map
let call = (~apply, loc, name, args) => {
  // The name without the @, since thats what its called outside of the prelude
  let public_name = String.drop(1, name);

  let is_true = (func, item) =>
    switch (func |> apply([item])) {
    | Value.Boolean(bool) => bool

    | value =>
      Error.fail(
        loc,
        Error.Invalid_intrinsic_result(
          public_name,
          Value.describe_value(value),
        ),
      )
    };

  Value.(
    switch (name, args) {
    // Math
    | ("@+", [Number(lhs), Number(rhs)]) => Number(Float.(lhs + rhs))
    | ("@-", [Number(lhs), Number(rhs)]) => Number(Float.(lhs - rhs))
    | ("@*", [Number(lhs), Number(rhs)]) => Number(Float.(lhs * rhs))
    | ("@/", [Number(lhs), Number(rhs)]) => Number(Float.(lhs / rhs))
    | ("@%", [Number(lhs), Number(rhs)]) => Number(Float.rem(lhs, rhs))
    | ("@math/floor", [Number(n)]) => Number(Float.floor(n))
    | ("@math/ceil", [Number(n)]) => Number(Float.ceil(n))
    | ("@math/round", [Number(n)]) => Number(Float.round(n))
    | ("@math/abs", [Number(n)]) => Number(Float.abs(n))
    | ("@math/sqrt", [Number(n)]) => Number(Float.sqrt(n))
    | ("@math/pow", [Number(base), Number(exponent)]) =>
      Number(Float.pow(base, exponent))
    | ("@math/min", [Number(lhs), Number(rhs)]) =>
      Number(Float.min(lhs, rhs))
    | ("@math/max", [Number(lhs), Number(rhs)]) =>
      Number(Float.max(lhs, rhs))
    | ("@math/random", [Number(low), Number(high)]) =>
      Number(
        Float.(floor(low + Stdlib.Random.float(1.) * (high - low + 1.))),
      )

    // Comparisons
    | ("@=", [lhs, rhs]) => Boolean(equal_value(lhs, rhs))
    | ("@<", [lhs, rhs]) => Boolean(compare_value(loc, lhs, rhs) < 0)

    // Lists
    | ("@list/length", [List(items)]) =>
      Number(Float.of_int(List.length(items)))
    | ("@list/contains?", [item, List(items)]) =>
      Boolean(List.mem(~eq=equal_value, item, items))
    | ("@list/first", [List(items)]) => List.head_opt(items) |> or_nil
    | ("@list/last", [List(items)]) => List.last_opt(items) |> or_nil
    | ("@list/get", [Number(index), List(items)]) =>
      List.get_at_idx(Float.to_int(index), items) |> or_nil
    | ("@list/take", [Number(count), List(items)]) =>
      List(List.take(Float.to_int(count), items))
    | ("@list/drop", [Number(count), List(items)]) =>
      List(List.drop(Int.max(0, Float.to_int(count)), items))
    | ("@list/map", [func, List(items)]) =>
      List(List.map(item => func |> apply([item]), items))
    | ("@list/filter", [func, List(items)]) =>
      List(List.filter(is_true(func), items))
    | ("@list/fold", [func, start, List(items)]) =>
      List.fold_left(
        (acc, item) => func |> apply([acc, item]),
        start,
        items,
      )
    | ("@list/each", [func, List(items)]) =>
      List.iter(item => func |> apply([item]) |> ignore, items);
      Unit;
    | ("@list/map-indexed", [func, List(items)]) =>
      List(
        List.mapi(
          (idx, item) => func |> apply([idx_value(idx), item]),
          items,
        ),
      )
    | ("@list/filter-indexed", [func, List(items)]) =>
      List(
        List.filteri(
          (idx, item) => is_true(func |> apply([idx_value(idx)]), item),
          items,
        ),
      )
    | ("@list/fold-indexed", [func, start, List(items)]) =>
      List.foldi(
        (acc, idx, item) => func |> apply([idx_value(idx), acc, item]),
        start,
        items,
      )
    | ("@list/each-indexed", [func, List(items)]) =>
      List.iteri(
        (idx, item) => func |> apply([idx_value(idx), item]) |> ignore,
        items,
      );
      Unit;
    | ("@list/find", [func, List(items)]) =>
      List.find_opt(is_true(func), items) |> or_nil
    | ("@list/any?", [func, List(items)]) =>
      Boolean(List.exists(is_true(func), items))
    | ("@list/all?", [func, List(items)]) =>
      Boolean(List.for_all(is_true(func), items))
    | ("@list/concat", [List(lhs), List(rhs)]) => List(lhs @ rhs)
    | ("@list/reverse", [List(items)]) => List(List.rev(items))
    | ("@list/sort", [List(items)]) =>
      List(List.stable_sort(compare_value(loc), items))
    | ("@list/sort-by", [func, List(items)]) =>
      List(
        List.map(item => (func |> apply([item]), item), items)
        |> List.stable_sort(((lhs, _), (rhs, _)) =>
             compare_value(loc, lhs, rhs)
           )
        |> List.map(snd),
      )
    | ("@list/from-range", [Number(start), Number(end_)]) =>
      List(
        List.init(Int.max(0, Float.(to_int(ceil(end_ - start)))), index =>
          Number(Float.(start + of_int(index)))
        ),
      )

    // Strings
    | ("@string/length", [String(text)]) =>
      Number(Float.of_int(List.length(chars(text))))
    | ("@string/contains?", [String(part), String(text)]) =>
      Boolean(String.mem(~sub=part, text))
    | ("@string/starts-with?", [String(part), String(text)]) =>
      Boolean(String.starts_with(~prefix=part, text))
    | ("@string/ends-with?", [String(part), String(text)]) =>
      Boolean(String.ends_with(~suffix=part, text))
    | ("@string/to-upper", [String(text)]) =>
      String(String.uppercase_ascii(text))
    | ("@string/to-lower", [String(text)]) =>
      String(String.lowercase_ascii(text))
    | ("@string/trim", [String(text)]) => String(String.trim(text))
    | ("@string/replace", [String(""), String(_), String(text)]) =>
      String(text)
    | ("@string/replace", [String(old), String(new_), String(text)]) =>
      String(String.replace(~sub=old, ~by=new_, text))
    | ("@string/concat", [String(lhs), String(rhs)]) => String(lhs ++ rhs)
    // An empty separator splits into characters
    | ("@string/split", [String(""), String(text)]) =>
      List(chars(text) |> List.map(char => String(char_to_string(char))))
    | ("@string/split", [String(separator), String(text)]) =>
      List(
        String.split(~by=separator, text) |> List.map(part => String(part)),
      )
    | ("@string/join", [String(separator), List(items)]) =>
      String(List.map(show_value, items) |> String.concat(separator))
    | ("@string/to-number", [String(text)]) =>
      Float.of_string_opt(text)
      |> Option.map(number => Number(number))
      |> or_nil

    // Formatting
    | ("@fmt/show", [value]) => String(show_value(value))
    | ("@fmt/print", [String(text)]) =>
      print_string(text);
      Unit;
    | ("@fmt/sprintf", [String(format), List(values)]) =>
      let parts = split_format(format);

      let expected = List.length(parts) - 1;
      let got = List.length(values);

      if (got != expected) {
        Error.fail(
          loc,
          got < expected
            ? Error.Too_few_format_values(expected, got)
            : Error.Too_many_format_values(expected, got),
        );
      };

      String(fill_format(parts, values));

    // I/O
    | ("@io/read-line", []) =>
      switch (read_line()) {
      | line => String(line)
      | exception End_of_file => Unit
      }
    | ("@file/read", [String(path)]) =>
      String(In_channel.with_open_bin(path, In_channel.input_all))
    | ("@file/write", [String(path), String(text)]) =>
      Out_channel.with_open_bin(path, file =>
        Out_channel.output_string(file, text)
      );
      Unit;
    | ("@file/exists?", [String(path)]) => Boolean(Sys.file_exists(path))

    // Control flow
    | ("@panic", [String(message)]) =>
      Error.fail(loc, Error.Panic(message))

    | _ =>
      Error.fail(
        loc,
        Error.Invalid_intrinsic_args(
          public_name,
          List.map(Value.describe_value, args),
        ),
      )
    }
  );
};
