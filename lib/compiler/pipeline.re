open Containers;
open Types;

let log = (debug, title, text) =>
  if (debug) {
    Printf.printf("%s:\n%s\n\n", title, text());
  };

let compile = (~debug=false, source) => {
  log(debug, "SOURCE", () => source);

  let tokens = Lexer.tokenize(source);
  log(debug, "TOKENS", () =>
    List.map(token => Token.show_token(token), tokens)
    |> String.concat("\n")
  );

  let syntax = Parser.parse(tokens);
  log(debug, "SYNTAX", () => Expr.show_expr(syntax));

  let ast = Ast_lowering.lower(syntax);
  log(debug, "AST", () => Ast.show_node(ast));

  ast;
};
