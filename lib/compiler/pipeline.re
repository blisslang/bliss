open Containers;
open Types;

let log = (debug, title, text) =>
  if (debug) {
    Printf.printf("%s:\n%s\n\n", title, text());
  };

let compile = (~debug=false, file, source) => {
  log(debug, "SOURCE", () => source);

  let tokens = Lexer.tokenize(file, source);
  log(debug, "TOKENS", () =>
    List.map(
      ((token, location)) =>
        Printf.sprintf(
          "%s %s",
          Location.show_location(location),
          Token.show_token(token),
        ),
      tokens,
    )
    |> String.concat("\n")
  );

  let syntax = Parser.parse(List.map(fst, tokens));
  log(debug, "SYNTAX", () => Expr.show_expr(syntax));

  let ast = Ast_lowering.lower(syntax);
  log(debug, "AST", () => Ast.show_node(ast));

  ast;
};
