open Containers
open Types

let rec skip_comment = function
  | [] -> failwith "Unterminated comment"
  | ';' :: rest -> rest
  | _ :: rest -> skip_comment rest

let read_string input =
  let rec aux value = function
    | [] -> failwith "Unterminated string"
    (* End of string *)
    | '"' :: rest -> (List.rev value |> String.of_list, rest)
    (* Escape sequences *)
    | '\\' :: rest -> (
        match rest with
        | [] -> failwith "Unterminated escape sequence"
        | escaped :: remaining ->
            let escape_char =
              match escaped with
              | 'n' -> '\n'
              | 't' -> '\t'
              | 'r' -> '\r'
              | '"' -> '"'
              | '\\' -> '\\'
              | other ->
                  failwith (Printf.sprintf "Unknown escape sequence \\%c" other)
            in
            aux (escape_char :: value) remaining)
    (* Regular character *)
    | c :: rest -> aux (c :: value) rest
  in
  aux [] input

let is_boundary c = Char.Ascii.is_white c || String.contains "()[];\"" c

let rec read_word input =
  match input with
  | [] -> ([], [])
  | c :: _ when is_boundary c -> ([], input)
  | c :: rest ->
      let word, remaining = read_word rest in
      (c :: word, remaining)

let read_token = function
  | [] -> failwith "Unexpected end of input"
  (* Delimiters *)
  | '(' :: rest -> (Token.L_paren, rest)
  | ')' :: rest -> (Token.R_paren, rest)
  | '[' :: rest -> (Token.L_bracket, rest)
  | ']' :: rest -> (Token.R_bracket, rest)
  (* Strings *)
  | '"' :: rest ->
      let value, remaining = read_string rest in
      (String value, remaining)
  (* Symbols and numbers *)
  | input ->
      let word, remaining = read_word input in

      if List.is_empty word then failwith "Unexpected character";

      let value = String.of_list word in

      let token =
        match Float.of_string_opt value with
        | Some number -> Token.Number number
        | None -> Token.Symbol value
      in
      (token, remaining)

let rec tokenize_into tokens = function
  | [] -> List.rev tokens
  (* Whitespace *)
  | c :: rest when Char.Ascii.is_white c -> tokenize_into tokens rest
  (* Comments *)
  | ';' :: rest -> tokenize_into tokens (skip_comment rest)
  (* Anything else *)
  | input ->
      let token, rest = read_token input in
      tokenize_into (token :: tokens) rest

let tokenize source = source |> String.to_list |> tokenize_into []
