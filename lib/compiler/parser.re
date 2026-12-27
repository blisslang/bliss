open Containers;
open Types;

let rec parse_until = (closer, items) =>
  fun
  | [] => failwith("Unclosed list")

  | [(token, closing_loc), ...rest] when Stdlib.(==)(token, closer) => (
      List.rev(items),
      closing_loc,
      rest,
    )

  | tokens => {
      let (expr, rest) = parse_expr(tokens);
      parse_until(closer, [expr, ...items], rest);
    }

and parse_list = (opening_loc, closer, wrap, tokens) => {
  let (items, closing_loc, rest) =
    Location.keep(() => {
      Location.set(opening_loc);
      parse_until(closer, [], tokens);
    });

  let loc =
    Location.{
      ...opening_loc,
      stop: closing_loc.stop,
    };

  (wrap(items, loc), rest);
}

and parse_expr =
  fun
  | [] => failwith("Unexpected end of input")

  // Closing
  | [(Token.R_paren | Token.R_bracket, loc), ..._] => {
      Location.set(loc);
      failwith("Unexpected closing");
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
