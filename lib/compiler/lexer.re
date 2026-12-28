open Containers;
open Types;

let rec skip_comment =
  fun
  | [] => []

  | ['\n', ...rest] => rest

  | [_, ...rest] => skip_comment(rest);

let read_string = (file, start, input) => {
  let rec aux = (pos, value) =>
    fun
    | [] =>
      Error.fail(
        Location.{
          file,
          start,
          stop: start + 1,
        },
        "Unterminated string",
      )

    // End of string
    | ['"', ...rest] => (List.rev(value) |> String.of_list, rest)

    // Escape sequences
    | ['\\', ...rest] => {
        let loc =
          Location.{
            file,
            start: pos,
            stop: pos + 2,
          };

        switch (rest) {
        | [] => Error.fail(loc, "Unterminated escape sequence")

        | [escaped, ...remaining] =>
          let escape_char =
            switch (escaped) {
            | 'n' => '\n'
            | 't' => '\t'
            | 'r' => '\r'
            | '"' => '"'
            | '\\' => '\\'

            | other =>
              Error.fail(
                loc,
                Printf.sprintf("Unknown escape sequence `\\%c`", other),
              )
            };

          aux(pos + 2, [escape_char, ...value], remaining);
        };
      }

    // Regular character
    | [c, ...rest] => aux(pos + 1, [c, ...value], rest);

  aux(start + 1, [], input);
};

let is_boundary = c =>
  Char.Ascii.is_white(c) || String.contains("()[];\"", c);

let rec read_word = input =>
  switch (input) {
  | [] => ([], [])

  | [c, ..._] when is_boundary(c) => ([], input)

  | [c, ...rest] =>
    let (word, remaining) = read_word(rest);

    ([c, ...word], remaining);
  };

let read_token = (file, start) =>
  fun
  | [] => failwith("Unexpected end of input")

  // Delimiters
  | ['(', ...rest] => (Token.L_paren, rest)
  | [')', ...rest] => (Token.R_paren, rest)
  | ['[', ...rest] => (Token.L_bracket, rest)
  | [']', ...rest] => (Token.R_bracket, rest)

  // Strings
  | ['"', ...rest] => {
      let (value, remaining) = read_string(file, start, rest);

      (String(value), remaining);
    }

  // Symbols and numbers
  | input => {
      let (word, remaining) = read_word(input);

      if (List.is_empty(word)) {
        failwith("Unexpected character");
      };

      let value = String.of_list(word);

      let token =
        switch (Float.of_string_opt(value)) {
        | Some(number) => Token.Number(number)
        | None => Token.Symbol(value)
        };

      (token, remaining);
    };

// How many characters there are between two places in the input
let rec distance_to = (from, until) =>
  switch (from) {
  | [_, ...rest] when !Stdlib.(===)(from, until) =>
    1 + distance_to(rest, until)
  | _ => 0
  };

let rec tokenize_into = (file, start, tokens) =>
  fun
  | [] => List.rev(tokens)

  // Whitespace
  | [c, ...rest] when Char.Ascii.is_white(c) =>
    tokenize_into(file, start + 1, tokens, rest)

  // Comments
  | [';', ..._] as input => {
      let rest = skip_comment(input);
      let stop = start + distance_to(input, rest);

      tokenize_into(file, stop, tokens, rest);
    }

  // Anything else
  | input => {
      let (token, rest) = read_token(file, start, input);
      let stop = start + distance_to(input, rest);

      let loc =
        Location.{
          file,
          start,
          stop,
        };

      tokenize_into(file, stop, [(token, loc), ...tokens], rest);
    };

let tokenize = (file, source) =>
  source |> String.to_list |> tokenize_into(file, 0, []);
