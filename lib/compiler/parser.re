open Containers;
open Compiler_types;

let rec parse_until = (opening_loc, closer, items) =>
  fun
  | [] =>
    Error.fail(
      opening_loc,
      Error.Unclosed_list(Token.token_to_code(closer)),
    )

  | [(token, closing_loc), ...rest] when Stdlib.(==)(token, closer) => (
      List.rev(items),
      closing_loc,
      rest,
    )

  // A different closing than the one that is needed, e.g. [1 2)
  | [((Token.R_paren | Token.R_bracket) as token, loc), ..._] =>
    Error.fail(
      loc,
      Error.Mismatched_closing(
        Token.token_to_code(closer),
        Token.token_to_code(token),
      ),
    )

  | tokens => {
      let (expr, rest) = parse_expr(tokens);
      parse_until(opening_loc, closer, [expr, ...items], rest);
    }

and parse_list = (opening_loc, closer, wrap, tokens) => {
  let (items, closing_loc, rest) =
    parse_until(opening_loc, closer, [], tokens);

  let loc = Location.span([opening_loc, closing_loc]);

  (wrap(items, loc), rest);
}

and parse_expr =
  fun
  | [] => failwith("Unexpected end of input")

  // Closing
  | [((Token.R_paren | Token.R_bracket) as token, loc), ..._] => {
      Error.fail(loc, Error.Unexpected_closing(Token.token_to_code(token)));
    }

  // Opening
  | [(Token.L_paren, opening_loc), ...rest] =>
    parse_list(
      opening_loc,
      Token.R_paren,
      (items, loc) => Expr.List(items, loc),
      rest,
    )

  | [(Token.L_bracket, opening_loc), ...rest] =>
    parse_list(
      opening_loc,
      Token.R_bracket,
      (items, loc) => Expr.Value_list(items, loc),
      rest,
    )

  // Atoms
  | [(Token.String(string), loc), ...rest] => (
      Expr.String(string, loc),
      rest,
    )
  | [(Token.Number(number), loc), ...rest] => (
      Expr.Number(number, loc),
      rest,
    )
  | [(Token.Symbol(symbol), loc), ...rest] => (
      Expr.Symbol(symbol, loc),
      rest,
    );

let rec parse_all = (loc, exprs) =>
  fun
  | [] => Expr.List(List.rev(exprs), loc)

  | tokens => {
      let (expr, rest) = parse_expr(tokens);
      parse_all(loc, [expr, ...exprs], rest);
    };

let parse = (file, tokens) => {
  let stop =
    switch (List.last_opt(tokens)) {
    | Some((_, last_loc)) => Location.(last_loc.stop)
    | None => 0
    };

  // The whole file
  let loc =
    Location.{
      file,
      start: 0,
      stop,
    };

  parse_all(loc, [], tokens);
};
