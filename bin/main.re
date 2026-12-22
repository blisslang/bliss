open Compiler;
open Types;

let code =
  {|
(let fib (fn [n]
  (if (< n 2)
    n
    (+ (fib (- n 1)) (fib (- n 2))))))

(def describe [n]
  (cond
    [(< n 10) "small"]
    [(< n 100) "medium"]
    [else "large"]))

(def main
  (let res (fib 8))
  (if true
    (do
      (print "Fib result:")
      (print res)
      (print (describe res)))))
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
};
