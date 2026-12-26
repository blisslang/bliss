// Runtime for [@@deriving bliss_pretty]: the generated code builds a [doc],
// and this file decides where the line breaks go.

type doc =
  | Atom(string)
  | Wrap(string, doc) // Name(doc)
  | Args(string, list(doc)) // Name(a, b), or (a, b) if the name is ""
  | List(list(doc))
  | Record(string, list((string, doc)));

let width = 80;
let indent_step = 2;

// The one-line form. Anything containing a record is always broken up.
let rec flat =
  fun
  | Atom(text) => Some(text)
  | Wrap(name, doc) =>
    Option.map(text => name ++ "(" ++ text ++ ")", flat(doc))
  | Args(name, docs) => flat_items(name ++ "(", ", ", ")", docs)
  | List(docs) => flat_items("[", "; ", "]", docs)
  | Record(_) => None

and flat_items = (opening, separator, closing, docs) => {
  let items = List.filter_map(flat, docs);
  if (List.length(items) == List.length(docs)) {
    Some(opening ++ String.concat(separator, items) ++ closing);
  } else {
    None;
  };
};

let show = doc => {
  let buffer = Buffer.create(1024);
  let line_start = ref(0);
  let add = Buffer.add_string(buffer);
  let newline = indent => {
    add("\n");
    line_start := Buffer.length(buffer);
    add(String.make(indent, ' '));
  };

  // [indent] is the indentation of the current line, so a closing bracket
  // always lines up with the line that opened it.
  let rec render = (indent, doc) => {
    let column = Buffer.length(buffer) - line_start^;
    switch (flat(doc)) {
    | Some(text) when column + String.length(text) <= width => add(text)
    | _ =>
      switch (doc) {
      | Atom(text) => add(text)
      | Wrap(name, inner) =>
        add(name ++ "(");
        render(indent, inner);
        add(")");
      | Args(name, docs) =>
        block(indent, name ++ "(", ",", ")", render, docs)
      | List(docs) => block(indent, "[", ";", "]", render, docs)
      | Record(name, fields) =>
        let opening =
          if (name == "") {
            "{";
          } else {
            name ++ " {";
          };
        let field = (indent, (label, value)) => {
          add(label ++ " = ");
          render(indent, value);
          add(";");
        };

        block(indent, opening, "", "}", field, fields);
      }
    };
  }
  and block
      : 'a. (int, string, string, string, (int, 'a) => unit, list('a)) => unit =
      (indent, opening, separator, closing, render_item, items) => {
    add(opening);
    List.iteri(
      (index, item) => {
        if (index > 0) {
          add(separator);
        };
        newline(indent + indent_step);
        render_item(indent + indent_step, item);
      },
      items,
    );
    newline(indent);
    add(closing);
  };

  render(0, doc);
  Buffer.contents(buffer);
};

let pp = (fmt, doc) =>
  Format.fprintf(
    fmt,
    "@[<v>%a@]",
    Format.pp_print_list(Format.pp_print_string),
    String.split_on_char('\n', show(doc)),
  );
