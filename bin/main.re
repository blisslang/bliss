open Compiler;
open Types;

let () = {
  let file =
    switch (Array.to_list(Sys.argv)) {
    | [_, file] => file

    | _ => failwith("Usage: bliss <file>")
    };
  ();

  let code = In_channel.(with_open_text(file, input_all));

  let ast = Pipeline.compile(~debug=true, code);

  print_endline("RUNNNING:");

  Evaluator.run(~debug=true, ast);
};
