open Compiler;
open Types;

let code =
  {|
(let delims ["(" ")" "[" "]" ";"])

(let add5 (+ 5))

(def main
 (print "Regular add (10 + 5):")
 (print (show (+ 10 5)))

 (print "Curried add5:")
 (print (show add5))
 (print (show (add5 10))))
  |}
  |> String.trim;

let () = {
  let ast = Pipeline.compile(~debug=true, code);

  print_endline("RUNNNING:");

  Evaluator.run(ast);
};
