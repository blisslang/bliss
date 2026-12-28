open Grace;
open Types;

// Shows the error at the place in the code where it happened, if we know where that is
let show_error = message =>
  switch (Location.current^) {
  | None => prerr_endline(Printf.sprintf("ERROR: %s", message))

  | Some({ file, start, stop }) =>
    let content = In_channel.(with_open_bin(file, input_all));

    let source =
      `String(
        Source.{
          name: Some(file),
          content,
        },
      );

    let range =
      Range.create(
        ~source,
        Byte_index.of_int(start),
        Byte_index.of_int(stop),
      );

    Diagnostic.createf(
      ~labels=[Diagnostic.Label.primaryf(~range, "")],
      Error,
      "%s",
      message,
    )
    |> Grace_ansi_renderer.epr_diagnostic;

    // Grace doesnt end with a newline
    Format.eprintf("@.");
  };
