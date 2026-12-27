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

  // Compile and run the program
  switch (
    Pipeline.compile(~debug=true, file, code)
    |> Evaluator.run(~debug=false, file)
  ) {
  | () => ()

  | exception (Failure(message)) =>
    // Everything the program has printed should come before the error
    flush(stdout);

    prerr_endline(Printf.sprintf("ERROR: %s", message));
    exit(1);
  };
};
