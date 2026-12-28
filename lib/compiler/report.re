open Grace;
open Types;

// Shows the error at the place in the code where it happened, if we know where that is
let show_error = (Location.{ file, start, stop }, error) => {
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

  let notes =
    Error.to_help(error)
    |> Option.to_list
    |> List.map(Diagnostic.Message.createf("help: %s"));

  Diagnostic.createf(
    ~notes,
    ~labels=[Diagnostic.Label.primaryf(~range, "")],
    Error,
    "%s",
    Error.to_message(error),
  )
  |> Grace_ansi_renderer.epr_diagnostic;

  // Grace doesnt end with a newline
  Format.eprintf("@.");
};
