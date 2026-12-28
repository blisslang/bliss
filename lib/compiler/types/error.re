open Printf;

type error =
  // Lexer
  | Unterminated_string
  | Unknown_escape_sequence(char)
  // Parser
  | Unclosed_list(string)
  | Wrong_closing(string, string)
  | Unexpected_closing(string)
  // Ast lowering
  | Too_few_args(string)
  | Too_many_args(string)
  | Invalid_import
  | Invalid_import_member
  | Invalid_module_name
  | Invalid_function_params
  | Invalid_function_name
  | Else_branch_not_last
  | Invalid_cond_branch
  | Invalid_pattern
  | Invalid_match_branch
  | Empty_function_call
  | Code_outside_main
  // Evaluator
  | Variable_not_defined(string, list(string))
  | Module_not_found(string, string, list(string))
  | Circular_import(string)
  | Pattern_no_match(string, string)
  | Function_takes_no_args
  | Function_too_many_args
  | Not_callable(string)
  | Invalid_condition(string)
  | No_member(string, string, list(string))
  // Value
  | Not_comparable(string, string)
  // Intrinsics
  | Invalid_intrinsic_result(string, string)
  | Invalid_intrinsic_args(string, list(string))
  | Too_few_format_values(int, int)
  | Too_many_format_values(int, int)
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

  | Wrong_closing(expected, got) =>
    sprintf("Expected `%s` but got `%s`", expected, got)

  | Unexpected_closing(got) => sprintf("Nothing to close with `%s`", got)

  // Ast lowering

  | Too_few_args(name) => sprintf("Too few arguments passed to `%s`", name)

  | Too_many_args(name) => sprintf("Too many arguments passed to `%s`", name)

  | Invalid_import => "Invalid import"

  | Invalid_import_member => "Only names can be imported"

  | Invalid_module_name => "Invalid module name"

  | Invalid_function_params => "Function parameters must be in `[]`"

  | Invalid_function_name => "Invalid function name"

  | Else_branch_not_last => "`else` must be the last branch in `cond`"

  | Invalid_cond_branch => "Invalid branch in `cond`"

  | Invalid_pattern => "Invalid pattern"

  | Invalid_match_branch => "Invalid branch in `match`"

  | Empty_function_call => "There is nothing to call in `()`"

  | Code_outside_main => "Only definitions are allowed outside `main`"

  // Evaluator

  | Variable_not_defined(name, _) =>
    sprintf("Variable `%s` is not defined", name)

  | Module_not_found(name, _, _) =>
    sprintf("Could not find module `%s`", name)

  | Circular_import(name) => sprintf("Circular import of module `%s`", name)

  | Pattern_no_match(pattern, value) =>
    sprintf("Value `%s` does not match the pattern `%s`", value, pattern)

  | Function_takes_no_args => "Function takes no arguments"

  | Function_too_many_args => "Too many arguments passed to function"

  | Not_callable(value) =>
    sprintf("Only functions can be called, not `%s`", value)

  | Invalid_condition(value) =>
    sprintf("Condition must be `boolean`, not `%s`", value)

  | No_member(module_name, member, _) =>
    sprintf("Module `%s` has no member `%s`", module_name, member)

  // Value

  | Not_comparable(lhs, rhs) =>
    sprintf("Cannot compare `%s` with `%s`", lhs, rhs)

  | Invalid_intrinsic_result(name, value) =>
    sprintf(
      "Function passed to `%s` must return `boolean`, not `%s`",
      name,
      value,
    )

  | Invalid_intrinsic_args(name, args) =>
    sprintf(
      "Function `%s` cannot be used with `%s`",
      name,
      String.concat("` and `", args),
    )

  | Too_few_format_values(_, _) => "Too few values passed to format string"

  | Too_many_format_values(_, _) => "Too many values passed to format string"

  | Panic(message) => sprintf("Panic: %s", message);

let get_help_text =
  fun
  | Unknown_escape_sequence(_) =>
    Some(
      sprintf("Use %s", show_options(["\\n", "\\t", "\\r", "\\\"", "\\\\"])),
    )

  | Too_few_args("import")
  | Too_many_args("import") =>
    Some("Write it like `(import lib/shapes [circle square])`")

  | Too_few_args("mod")
  | Too_many_args("mod") =>
    Some("Write it like `(mod shapes (def square [side] (* side side)))`")

  | Too_few_args("fn")
  | Too_many_args("fn") => Some("Write it like `(fn [a b] (+ a b))`")

  | Too_few_args("def")
  | Too_many_args("def") => Some("Write it like `(def add [a b] (+ a b))`")

  | Too_few_args("|>")
  | Too_many_args("|>") =>
    Some("Write it like `(|> \"hello\" string/to-upper println)`")

  | Too_few_args("let")
  | Too_many_args("let") => Some("Write it like `(let age 36)`")

  | Too_few_args("if")
  | Too_many_args("if") =>
    Some("Write it like `(if (> age 17) \"adult\" \"child\")`")

  | Too_few_args("cond")
  | Too_many_args("cond") =>
    Some("Write it like `(cond [(> age 17) \"adult\"] [else \"child\"])`")

  | Too_few_args("match")
  | Too_many_args("match") =>
    Some("Write it like `(match n [0 \"zero\"] [_ \"something else\"])`")

  | Too_few_args("&")
  | Too_many_args("&") => Some("Write it like `[first & rest]`")

  | Too_few_args("and")
  | Too_many_args("and") =>
    Some("Write it like `(and (> age 12) (< age 20))`")

  | Too_few_args("or")
  | Too_many_args("or") => Some("Write it like `(or (< age 13) (> age 19))`")

  | Invalid_import =>
    Some("Write it like `(import lib/shapes [circle square])`")

  | Invalid_import_member =>
    Some("Use `(let circle round)` to give a member another name")

  | Invalid_module_name =>
    Some("Write it like `(mod shapes (def square [side] (* side side)))`")

  | Invalid_function_params => Some("Write it like `(fn [a b] (+ a b))`")

  | Invalid_function_name => Some("Write it like `(def add [a b] (+ a b))`")

  | Else_branch_not_last =>
    Some("Move it to the end, the branches after it would never run")

  | Invalid_cond_branch =>
    Some("Write it like `[(> age 17) \"adult\"]` or `[else \"child\"]`")

  | Invalid_pattern =>
    Some(
      "Only `(let name pattern)` and `(where pattern condition)` can be used in patterns",
    )

  | Invalid_match_branch =>
    Some("Write it like `[0 \"zero\"]` or `[_ \"something else\"]`")

  | Code_outside_main =>
    Some(
      "Either move it into `main`, or remove `main` and write everything top-level",
    )

  | Invalid_condition(_) =>
    Some("Compare it with something, like `(> count 0)`")

  | Module_not_found(_, path, []) =>
    Some(sprintf("Looked for it at `%s`", path))

  | Variable_not_defined(_, [_, ..._] as names)
  | Module_not_found(_, _, names)
  | No_member(_, _, [_, ..._] as names) =>
    Some(sprintf("Did you mean %s?", show_options(names)))

  | Circular_import(_) =>
    Some(
      "Files cannot import each other, move shared logic into its own module",
    )

  | Too_few_format_values(expected, got)
  | Too_many_format_values(expected, got) =>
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
