open Containers
open Types

(* Special forms *)

let rec lower_do_block body_items =
  (* (do ...) *)
  let body = lower_body body_items in

  Ast.Do_block { body }

and lower_params params =
  (* [...] *)
  let rec aux acc = function
    | [] -> List.rev acc
    | Expr.Symbol name :: rest -> aux (name :: acc) rest
    | _ -> failwith "Lambda parameters must be symbols"
  in
  aux [] params

and lower_lambda = function
  | [] -> failwith "Malformed lambda function"
  (* (fn [...] (...)) *)
  | Expr.Value_list param_items :: body_items ->
      let params = lower_params param_items in
      let body = lower_body body_items in

      Ast.Lambda { params; body }
  | _ -> failwith "Wrong number of args for lambda function"

and lower_let_binding = function
  | [] -> failwith "Malformed let binding"
  (* (let x 5) *)
  | [ Expr.Symbol name; value_item ] ->
      let value = lower_expr value_item in

      Ast.Let_binding { name; value }
  | _ -> failwith "Wrong number of args for let binding"

and lower_if_cond = function
  | [] -> failwith "Malformed if conditional"
  (* (if (...) then) *)
  | [ pred_item; then_item ] ->
      let pred = lower_expr pred_item in
      let then_ = lower_expr then_item in

      Ast.If_cond { pred; then_; else_ = None }
  (* (if (...) then else) *)
  | [ pred_item; then_item; else_item ] ->
      let pred = lower_expr pred_item in
      let then_ = lower_expr then_item in
      let else_ = lower_expr else_item in

      Ast.If_cond { pred; then_; else_ = Some else_ }
  | _ -> failwith "Wrong number of args for if conditional"

and lower_func_call callee_item arg_items =
  let callee = lower_expr callee_item in
  let args = lower_body arg_items in

  Ast.Func_call { callee; args }

(* List expr *)
and lower_list items =
  match items with
  | [] -> failwith "Empty expression"
  | head :: args -> (
      match head with
      | Expr.Symbol "do" -> lower_do_block args
      | Expr.Symbol "fn" -> lower_lambda args
      | Expr.Symbol "let" -> lower_let_binding args
      | Expr.Symbol "if" -> lower_if_cond args
      | _ -> lower_func_call head args)

(* Primitive expr *)
and lower_expr = function
  (* Expr lists *)
  | Expr.List items -> lower_list items
  (* Value lists *)
  | Expr.Value_list items -> Ast.List_literal { value = lower_body items }
  (* Primitive values *)
  | Expr.String value -> Ast.String { value }
  | Expr.Number value -> Ast.Number { value }
  (* Builtin values *)
  | Expr.Symbol "true" -> Ast.Boolean { value = true }
  | Expr.Symbol "false" -> Ast.Boolean { value = false }
  | Expr.Symbol "nil" -> Ast.Unit
  (* Variables *)
  | Expr.Symbol name -> Ast.Variable { name }

(* List of exprs *)
and lower_body items = List.map lower_expr items

let lower_program = function
  | Expr.List [] -> failwith "Empty program"
  | Expr.List body_items ->
      let body = lower_body body_items in

      Ast.Program { body }
  | _ -> failwith "Malformed program"

let lower syntax = lower_program syntax
