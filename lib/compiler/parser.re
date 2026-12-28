open Containers;
open Types;

let rec parse_until = (opening_loc, closer, items) =>
  fun
  | [] => Error.fail(opening_loc, "Unclosed list")

  | [(token, closing_loc), ...rest] when Stdlib.(==)(token, closer) => (
      List.rev(items),
      closing_loc,
      rest,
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
  | [(Token.R_paren | Token.R_bracket, loc), ..._] => {
      Error.fail(loc, "Unexpected closing");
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
