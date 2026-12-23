open Containers;
open Types;
open Bliss_lib;

let new_scope = parent =>
  Value.{
    vars: Hashtbl.create(8),
    parent,
  };

let define = (env, name, value) =>
  Hashtbl.replace(Value.(env.vars), name, value);

let rec lookup = (env, name) =>
  switch (Value.(Hashtbl.find_opt(env.vars, name), env.parent)) {
  | (Some(value), _) => value
  | (None, Some(parent)) => lookup(parent, name)
  | _ => failwith("Unbound variable: " ++ name)
  };

let rec call = args =>
  fun
  | Value.Builtin_func(func) => func(args)

  | Value.Lambda({ params, body: body_nodes, env })
      when List.compare_lengths(params, args) == 0 => {
      let scope = new_scope(Some(env));

      List.iter2(define(scope), params, args);

      eval_body(scope, body_nodes);
    }

  | Value.Lambda(_) =>
    failwith("Wrong number of arguments passed to function")

  | _ => failwith("Only functions can be called")

and eval_body = (env, body) =>
  List.fold_left((_, node) => eval(env, node), Value.Unit, body)

and eval = env =>
  fun
  // Program structure
  | Ast.Program({ body: body_nodes }) => eval_body(env, body_nodes)

  | Ast.Do_block({ body: body_nodes }) => {
      let scope = new_scope(Some(env));

      eval_body(scope, body_nodes);
    }

  // Functions
  | Ast.Lambda({ params, body: body_nodes }) =>
    Value.Lambda({
      params,
      body: body_nodes,
      env,
    })

  | Ast.Func_call({ callee: callee_node, args: arg_nodes }) => {
      let callee = eval(env, callee_node);
      let args = List.map(eval(env), arg_nodes);

      call(args, callee);
    }

  // Bindings
  | Ast.Let_binding({ name, value: value_node }) => {
      let value = eval(env, value_node);

      define(env, name, value);

      Value.Unit;
    }

  // Control flow
  | Ast.If_cond({ pred: pred_node, then_: then_node, else_: else_node }) => {
      let pred = eval(env, pred_node);

      switch (pred, else_node) {
      | (Value.Boolean(true), _) => eval(env, then_node)
      | (Value.Boolean(false), Some(else_node)) => eval(env, else_node)
      | (Value.Boolean(false), None) => Value.Unit

      | _ => failwith("Predicate in if conditional must be a boolean")
      };
    }

  // Variables
  | Ast.Variable({ name }) => lookup(env, name)

  // Values
  | Ast.List_literal({ value: item_nodes }) => {
      let items = List.map(eval(env), item_nodes);

      Value.List(items);
    }

  | Ast.String({ value }) => Value.String(value)
  | Ast.Number({ value }) => Value.Number(value)
  | Ast.Boolean({ value }) => Value.Boolean(value)

  | Ast.Unit => Value.Unit;

let run = program => {
  let global_scope = new_scope(None);

  Hashtbl.iter(define(global_scope), Builtins.builtins);

  eval(global_scope, program) |> ignore;

  let entrypoint = lookup(global_scope, "main");

  call([], entrypoint) |> ignore;
};
