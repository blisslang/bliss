open Containers;
open Types;

let rec skip_comment =
  fun
  | [] => failwith("Unterminated comment")

  | [';', ...rest] => rest

  | [_, ...rest] => skip_comment(rest);

let read_string = input => {
  let rec aux = value =>
    fun
    | [] => failwith("Unterminated string")

    /* End of string */
    | ['"', ...rest] => (List.rev(value) |> String.of_list, rest)

    /* Escape sequences */
    | ['\\', ...rest] =>
      switch (rest) {
      | [] => failwith("Unterminated escape sequence")

      | [escaped, ...remaining] =>
        let escape_char =
          switch (escaped) {
          | 'n' => '\n'
          | 't' => '\t'
          | 'r' => '\r'
          | '"' => '"'
          | '\\' => '\\'

          | other =>
            failwith(Printf.sprintf("Unknown escape sequence \\%c", other))
          };

        aux([escape_char, ...value], remaining);
      }

    /* Regular character */
    | [c, ...rest] => aux([c, ...value], rest);

  aux([], input);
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

let read_token =
  fun
  | [] => failwith("Unexpected end of input")

  /* Delimiters */
  | ['(', ...rest] => (Token.L_paren, rest)
  | [')', ...rest] => (Token.R_paren, rest)
  | ['[', ...rest] => (Token.L_bracket, rest)
  | [']', ...rest] => (Token.R_bracket, rest)

  /* Strings */
  | ['"', ...rest] => {
      let (value, remaining) = read_string(rest);

      (String(value), remaining);
    }

  /* Symbols and numbers */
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

let rec tokenize_into = tokens =>
  fun
  | [] => List.rev(tokens)

  /* Whitespace */
  | [c, ...rest] when Char.Ascii.is_white(c) => tokenize_into(tokens, rest)

  /* Comments */
  | [';', ...rest] => tokenize_into(tokens, skip_comment(rest))

  /* Anything else */
  | input => {
      let (token, rest) = read_token(input);
      tokenize_into([token, ...tokens], rest);
    };

let tokenize = source => source |> String.to_list |> tokenize_into([]);
