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
  | Variable_not_defined(string)
  | Module_not_found(string, string)
  | Circular_import(string)
  | Pattern_no_match(string, string)
  | Function_takes_no_args
  | Function_too_many_args
  | Not_callable(string)
  | Invalid_condition(string)
  | No_member(string, string)
  // Value
  | Not_comparable(string, string)
  // Intrinsics
  | Invalid_intrinsic_result(string, string)
  | Invalid_intrinsic_args(string, list(string))
  | Panic(string);

let to_message =
  fun
  // Lexer
  | Unterminated_string => "String is never closed"
  | Unknown_escape_sequence(c) =>
    Printf.sprintf("Unknown escape sequence `\\%c`", c)
  // Parser
  | Unclosed_list(closer) => sprintf("Missing `%s` to close this", closer)
  | Wrong_closing(expected, got) =>
    sprintf("Expected `%s` but got `%s`", expected, got)
  | Unexpected_closing(got) => sprintf("Nothing to close with this `%s`", got)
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
  | Variable_not_defined(name) =>
    sprintf("Variable `%s` is not defined", name)
  | Module_not_found(name, _) => sprintf("Could not find module `%s`", name)
  | Circular_import(name) => sprintf("Circular import of module `%s`", name)
  | Pattern_no_match(pattern, value) =>
    sprintf("Value `%s` does not match the pattern `%s`", value, pattern)
  | Function_takes_no_args => "Function takes no arguments"
  | Function_too_many_args => "Too many arguments passed to function"
  | Not_callable(value) =>
    sprintf("Only functions can be called, not `%s`", value)
  | Invalid_condition(value) =>
    sprintf("Condition must be `boolean`, not `%s`", value)
  | No_member(module_name, member) =>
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
  | Panic(message) => sprintf("Panic: %s", message);

let to_help =
  fun
  | _ => None;

exception Bliss_error(Location.location, error);

let fail = (loc, error) => raise(Bliss_error(loc, error));
