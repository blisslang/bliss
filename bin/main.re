open Compiler;
open Types;
open Diagnostics;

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

  // Unmarked errors, e.g. "Empty program"
  | exception (Failure(message)) =>
    flush(stdout);

    Printf.eprintf("ERROR: %s\n", message);
    exit(1);

  // Errors marked with location, send to Grace for pretty printing
  | exception (Error.Bliss_error(loc, message)) =>
    // Everything the program has printed should come before the error
    flush(stdout);

    Report.show_error(loc, message);
    exit(1);
  };
};
