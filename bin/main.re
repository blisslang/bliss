open Compiler;
open Types;

let code =
  {|
(def adder [lhs rhs] (+ lhs rhs))

(let add5 (adder 5))

(def main
 (print (add5 10)))
  |}
  |> String.trim;

let () = {
  Printf.printf("SOURCE:\n%s\n", code);

  print_endline("\n* Tokenizing source...");

  let tokens = Lexer.tokenize(code);
  Printf.printf(
    "TOKENS:\n%s\n",
    List.map(token => Token.show_token(token), tokens)
    |> String.concat("\n"),
  );

  print_endline("\n* Parsing tokens...");

  let syntax = Parser.parse(tokens);
  Printf.printf("SYNTAX:\n%s\n", Expr.show_expr(syntax));

  print_endline("\n* Lowering syntax...");

  let ast = Ast_lowering.lower(syntax);
  Printf.printf("AST:\n%s\n", Ast.show_node(ast));

  print_endline("\n* Running program...");

  Evaluator.run(ast);
};
