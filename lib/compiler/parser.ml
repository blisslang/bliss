open Containers
open Types

let rec parse_until closer items = function
  | [] -> failwith "Unclosed list"
  | token :: rest when Stdlib.( = ) token closer -> (List.rev items, rest)
  | tokens ->
      let expr, rest = parse_expr tokens in
      parse_until closer (expr :: items) rest

and parse_list closer wrap tokens =
  let items, rest = parse_until closer [] tokens in
  (wrap items, rest)

and parse_expr = function
  | [] -> failwith "Unexpected end of input"
  (* Closing *)
  | (Token.R_paren | Token.R_bracket) :: _ -> failwith "Unexpected closing"
  (* Opening *)
  | Token.L_paren :: rest ->
      parse_list Token.R_paren (fun items -> Expr.List items) rest
  | Token.L_bracket :: rest ->
      parse_list Token.R_bracket (fun items -> Expr.Value_list items) rest
  (* Atoms *)
  | Token.String string :: rest -> (Expr.String string, rest)
  | Token.Number number :: rest -> (Expr.Number number, rest)
  | Token.Symbol symbol :: rest -> (Expr.Symbol symbol, rest)

let rec parse_all exprs = function
  | [] -> Expr.List (List.rev exprs)
  | tokens ->
      let expr, rest = parse_expr tokens in
      parse_all (expr :: exprs) rest

let parse tokens = parse_all [] tokens
