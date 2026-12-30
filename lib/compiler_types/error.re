open Printf;

type error =
  // Lexer
  | Unterminated_string
  | Unknown_escape_sequence(char)
  // Parser
  | Unclosed_list(string)
  | Mismatched_closing(string, string)
  | Unexpected_closing(string)
  // Ast lowering
  | Arg_count_mismatch(string)
  | Malformed_import
  | Invalid_import_member
  | Invalid_module_name
  | Invalid_function_params
  | Invalid_function_name
  | Else_branch_not_last
  | Malformed_cond_branch
  | Invalid_pattern
  | Malformed_match_branch
  | Empty_function_call
  | Code_outside_main
  // Evaluator
  | Undefined_variable(string, list(string))
  | Module_not_found(string, string, list(string))
  | Circular_import(string)
  | Pattern_mismatch(string, string)
  | Excess_args
  | Not_callable(string)
  | Non_boolean_condition(string)
  | Unknown_member(string, string, list(string))
  // Value
  | Not_comparable(string, string)
  // Intrinsics
  | Non_boolean_predicate(string, string)
  | Arg_type_mismatch(string, list(string))
  | Format_value_count_mismatch(int, int)
  | Panic(string);

let plural = (count, word) => sprintf("%s%s", word, count == 1 ? "" : "s");

// e.g. `a` or one of (`a`, `b`, `c`)
let show_options =
  fun
  | [option] => sprintf("`%s`", option)
  | options => sprintf("one of (`%s`)", String.concat("`, `", options));

let get_error_message =
  fun
  // Lexer

  | Unterminated_string => "String is never closed"
  | Unknown_escape_sequence(c) =>
    Printf.sprintf("Unknown escape sequence `\\%c`", c)

  // Parser
  | Unclosed_list(closer) => sprintf("Missing closing `%s`", closer)
  | Mismatched_closing(expected, got) =>
    sprintf("Expected `%s` but got `%s`", expected, got)
  | Unexpected_closing(got) => sprintf("Nothing to close with `%s`", got)

  // Ast lowering
  | Arg_count_mismatch(name) =>
    sprintf("Wrong number of arguments passed to `%s`", name)
  | Malformed_import => "Malformed import"
  | Invalid_import_member => "Only names can be imported"
  | Invalid_module_name => "Invalid module name"
  | Invalid_function_params => "Function parameters must be in `[]`"
  | Invalid_function_name => "Invalid function name"
  | Else_branch_not_last => "`else` must be the last branch in `cond`"
  | Malformed_cond_branch => "Malformed branch in `cond`"
  | Invalid_pattern => "Invalid pattern"
  | Malformed_match_branch => "Malformed branch in `match`"
  | Empty_function_call => "There is nothing to call in `()`"
  | Code_outside_main => "Only definitions are allowed outside `main`"

  // Evaluator
  | Undefined_variable(name, _) =>
    sprintf("Variable `%s` is not defined", name)
  | Module_not_found(name, _, _) =>
    sprintf("Could not find module `%s`", name)
  | Circular_import(name) => sprintf("Circular import of module `%s`", name)
  | Pattern_mismatch(pattern, value) =>
    sprintf("Value `%s` does not match the pattern `%s`", value, pattern)
  | Excess_args => "Too many arguments passed to function"
  | Not_callable(value) =>
    sprintf("Only functions can be called, not `%s`", value)
  | Non_boolean_condition(value) =>
    sprintf("Condition must be `boolean`, not `%s`", value)
  | Unknown_member(module_name, member, _) =>
    sprintf("Module `%s` has no member `%s`", module_name, member)

  // Value
  | Not_comparable(lhs, rhs) =>
    sprintf("Cannot compare `%s` with `%s`", lhs, rhs)
  | Non_boolean_predicate(name, value) =>
    sprintf(
      "Function passed to `%s` must return `boolean`, not `%s`",
      name,
      value,
    )
  | Arg_type_mismatch(name, args) =>
    sprintf(
      "Function `%s` cannot be used with `%s`",
      name,
      String.concat("` and `", args),
    )
  | Format_value_count_mismatch(_, _) => "Wrong number of values passed to format string"
  | Panic(message) => sprintf("Panic: %s", message);

let get_help_text =
  fun
  | Unknown_escape_sequence(_) =>
    Some(
      sprintf("Use %s", show_options(["\\n", "\\t", "\\r", "\\\"", "\\\\"])),
    )

  | Arg_count_mismatch("import") =>
    Some("Write it like `(import lib/shapes [circle square])`")

  | Arg_count_mismatch("mod") =>
    Some("Write it like `(mod shapes (def square [side] (* side side)))`")

  | Arg_count_mismatch("fn") => Some("Write it like `(fn [a b] (+ a b))`")

  | Arg_count_mismatch("def") =>
    Some("Write it like `(def add [a b] (+ a b))`")

  | Arg_count_mismatch("|>") =>
    Some("Write it like `(|> \"hello\" string/to-upper println)`")

  | Arg_count_mismatch("let") => Some("Write it like `(let age 36)`")

  | Arg_count_mismatch("if") =>
    Some("Write it like `(if (> age 17) \"adult\" \"child\")`")

  | Arg_count_mismatch("cond") =>
    Some("Write it like `(cond [(> age 17) \"adult\"] [else \"child\"])`")

  | Arg_count_mismatch("match") =>
    Some("Write it like `(match n [0 \"zero\"] [_ \"something else\"])`")

  | Arg_count_mismatch("&") => Some("Write it like `[first & rest]`")

  | Arg_count_mismatch("and") =>
    Some("Write it like `(and (> age 12) (< age 20))`")

  | Arg_count_mismatch("or") =>
    Some("Write it like `(or (< age 13) (> age 19))`")

  | Malformed_import =>
    Some("Write it like `(import lib/shapes [circle square])`")

  | Invalid_import_member =>
    Some("Use `(let circle round)` to give a member another name")

  | Invalid_module_name =>
    Some("Write it like `(mod shapes (def square [side] (* side side)))`")

  | Invalid_function_params => Some("Write it like `(fn [a b] (+ a b))`")

  | Invalid_function_name => Some("Write it like `(def add [a b] (+ a b))`")

  | Else_branch_not_last =>
    Some("Move it to the end, the branches after it would never run")

  | Malformed_cond_branch =>
    Some("Write it like `[(> age 17) \"adult\"]` or `[else \"child\"]`")

  | Invalid_pattern =>
    Some(
      "Only `(let name pattern)` and `(where pattern condition)` can be used in patterns",
    )

  | Malformed_match_branch =>
    Some("Write it like `[0 \"zero\"]` or `[_ \"something else\"]`")

  | Code_outside_main =>
    Some(
      "Either move it into `main`, or remove `main` and write everything top-level",
    )

  | Non_boolean_condition(_) =>
    Some("Compare it with something, like `(> count 0)`")

  | Module_not_found(_, path, []) =>
    Some(sprintf("Looked for it at `%s`", path))

  | Undefined_variable(_, [_, ..._] as names)
  | Module_not_found(_, _, names)
  | Unknown_member(_, _, [_, ..._] as names) =>
    Some(sprintf("Did you mean %s?", show_options(names)))

  | Circular_import(_) =>
    Some(
      "Files cannot import each other, move shared logic into its own module",
    )

  | Format_value_count_mismatch(expected, got) =>
    Some(
      sprintf(
        "Format contains %d %s `%%`, but was passed %d %s (use `%%%%` for a literal `%%`)",
        expected,
        plural(expected, "placeholder"),
        got,
        plural(got, "value"),
      ),
    )

  | _ => None;

exception Bliss_error(Location.location, error);

let fail = (loc, error) => raise(Bliss_error(loc, error));
