open Containers;
open Types;
open Bliss_lib;

let debug = ref(false);

// Files/modules that are already imported, or None while they are still running
let imported_modules = Hashtbl.create(8);

let rec new_scope = (name, parent) =>
  Value.{
    name,
    vars: Hashtbl.create(8),
    parent,
  }

and define = (env, name, value) =>
  // _ is never defined so it can be used multiple times in a scope and never used as a value
  if (!String.equal(name, Constants.wildcard)) {
    Hashtbl.replace(Value.(env.vars), name, value);

    if (debug^) {
      print_endline(Value.show_env(env));
    };
  }

// Defines the vars inside the module scope in the parent scope namespaced by the module name
// e.g. (mod math (def round ...)) get exposed as math/round in the parent scope
and define_module = (env, name, scope) =>
  Hashtbl.iter(
    (key, value) =>
      define(
        env,
        Printf.sprintf("%s%s%s", name, Constants.module_separator, key),
        value,
      ),
    Value.(scope.vars),
  )

and lookup = (env, name) =>
  switch (Value.(Hashtbl.find_opt(env.vars, name), env.parent)) {
  | (Some(value), _) => value
  | (None, Some(parent)) => lookup(parent, name)
  | _ => failwith(Printf.sprintf("Unbound variable `%s`", name))
  }

// The scope of the file the code is in, which is always the one right below the prelude
and file_scope = env =>
  switch (Value.(env.parent)) {
  | Some({ parent: Some(_), _ } as parent) => file_scope(parent)
  | _ => env
  }

and import_module = (env, path) => {
  let importer = file_scope(env);

  // The path starts from the folder of the file with the import
  let folder = Filename.dirname(Value.(importer.name));

  let full_path =
    Filename.concat(
      folder,
      Printf.sprintf("%s%s", path, Constants.source_file_ext),
    );

  let file =
    switch (Unix.realpath(full_path)) {
    | file => file
    | exception (Unix.Unix_error(Unix.ENOENT, _, _)) =>
      failwith(Printf.sprintf("Module not found `%s`", path))
    };

  switch (Hashtbl.find_opt(imported_modules, file)) {
  // Already imported -> reuse the scope
  | Some(Some(scope)) => scope

  // Started but not finished -> its importing itself
  | Some(None) => failwith(Printf.sprintf("Circular import of `%s`", path))

  // First time -> do the whole import ordeal
  | None =>
    let code = In_channel.(with_open_text(file, input_all));
    let scope = new_scope(file, Value.(importer.parent));

    Hashtbl.replace(imported_modules, file, None);

    let module_ = Pipeline.compile(file, code);
    eval(scope, module_) |> ignore;

    // We only set the scope in the imports table after the eval of the module is fully done
    // This is so its None while evaling the module, to catch potential circular imports, etc.
    Hashtbl.replace(imported_modules, file, Some(scope));

    scope;
  };
}

// Like a match with only one branch, so the value has to fit the pattern
and destructure_value = (env, pattern, value) =>
  if (!check_pattern_and_define(env, (pattern, value))) {
    failwith(
      Printf.sprintf(
        "No match for pattern `%s` with value `%s`",
        Ast.pattern_to_code(pattern),
        Value.show_value(value),
      ),
    );
  }

and apply = arg =>
  fun
  | Value.Lambda({ params: [param, ...rest], body: body_nodes, env }) => {
      let scope = new_scope("fn", Some(env));

      destructure_value(scope, param, arg);

      switch (rest) {
      // No more args -> evaluate the function body
      | [] => eval_body(scope, body_nodes)

      // One or more args left -> apply arg and return the rest of the function
      | rest_params =>
        Value.Lambda({
          params: rest_params,
          body: body_nodes,
          env: scope,
        })
      };
    }

  | Value.Lambda(_) => failwith("Function takes no arguments")

  | _ => failwith("Too many arguments passed to function")

// Nothing is left to do after the last arg, so a function can end with calling itself without growing the stack
and apply_args = callee =>
  fun
  | [] => callee
  | [arg] => apply(arg, callee)
  | [arg, ...rest] => {
      let callee = Location.keep(() => apply(arg, callee));

      apply_args(callee, rest);
    }

and call = args =>
  fun
  // Functions with no params, e.g. main -> executes directly
  | Value.Lambda({ params: [], body: body_nodes, env })
      when List.is_empty(args) => {
      let scope = new_scope("fn", Some(env));

      eval_body(scope, body_nodes);
    }

  // Functions with params -> applies each arg to the function like an arrow, e.g. int -> int -> bool
  | Value.Lambda(_) as callee => apply_args(callee, args)

  | _ => failwith("Only functions can be called")

// Checks if a value fits a pattern and defines the names in it along the way
and check_pattern_and_define = env =>
  fun
  | (Ast.P_wildcard, _) => true

  | (Ast.P_named_value({ name }), value) => {
      define(env, name, value);

      true;
    }

  | (Ast.P_literal({ value: literal_node }), value) => {
      let literal = eval(env, literal_node);

      Value.equal_value(literal, value);
    }

  | (Ast.P_head_tail({ head, tail }), Value.List([item, ...items])) =>
    check_pattern_and_define(env, (head, item))
    && check_pattern_and_define(env, (tail, Value.List(items)))

  | (Ast.P_head_tail(_), _) => false

  | (Ast.P_let_binding({ name, pattern }), value) => {
      define(env, name, value);

      check_pattern_and_define(env, (pattern, value));
    }

  | (Ast.P_where({ pattern, pred: pred_node }), value) =>
    if (check_pattern_and_define(env, (pattern, value))) {
      let pred = eval(env, pred_node);

      switch (pred) {
      | Value.Boolean(bool) => bool
      | _ => failwith("Condition in `where` must be a boolean")
      };
    } else {
      false;
    }

and eval_match = (env, value) =>
  fun
  | [] => Value.Unit

  | [(pattern, body_node), ...rest] => {
      let scope = new_scope("match", Some(env));

      if (check_pattern_and_define(scope, (pattern, value))) {
        eval_last(scope, body_node);
      } else {
        eval_match(env, value, rest);
      };
    }

and eval_body = env =>
  fun
  | [] => Value.Unit

  | [node] => eval_last(env, node)

  | [node, ...rest] => {
      eval(env, node) |> ignore;

      eval_body(env, rest);
    }

// Evaluates a node and then goes back to where we were
and eval = (env, node) => Location.keep(() => eval_last(env, node))

// When nothing is left to do after the node, so a function can end with calling itself without growing the stack
and eval_last = (env, { kind, loc }) => {
  Location.set(loc);

  switch (kind) {
  // Program structure
  | Ast.Program({ body: body_nodes }) => eval_body(env, body_nodes)

  | Ast.Import({ path, members }) =>
    let scope = Location.keep(() => import_module(env, path));

    switch (members) {
    | Ast.I_module({ name }) => define_module(env, name, scope)

    | Ast.I_selected({ members }) =>
      List.iter(
        ((member, name)) =>
          switch (Hashtbl.find_opt(Value.(scope.vars), member)) {
          | Some(value) => define(env, name, value)

          | None =>
            failwith(Printf.sprintf("`%s` has no member `%s`", path, member))
          },
        members,
      )

    | Ast.I_all =>
      // Define all members in module into the current scope, skipping the [main] entrypoint
      Hashtbl.iter(
        (key, value) =>
          if (!String.equal(key, Constants.entrypoint)) {
            define(env, key, value);
          },
        Value.(scope.vars),
      )
    };

    Value.Unit;

  | Ast.Module_def({ name, body: body_nodes }) =>
    let scope = new_scope(Printf.sprintf("mod %s", name), Some(env));

    eval_body(scope, body_nodes) |> ignore;

    define_module(env, name, scope);

    Value.Unit;

  | Ast.Do_block({ body: body_nodes }) =>
    let scope = new_scope("do", Some(env));

    eval_body(scope, body_nodes);

  // Functions
  | Ast.Lambda({ params, body: body_nodes }) =>
    Value.Lambda({
      params,
      body: body_nodes,
      env,
    })

  | Ast.Func_call({ callee: callee_node, args: arg_nodes }) =>
    let callee = eval(env, callee_node);
    let args = List.map(eval(env), arg_nodes);

    call(args, callee);

  | Ast.Intrinsic_func({ name, args: arg_nodes }) =>
    let args = List.map(eval(env), arg_nodes);

    // Skips all bliss calling logic (currying, etc.) by calling directly into the Reason functions
    Intrinsics.call(~apply=call, name, args);

  // Bindings
  | Ast.Let_binding({ pattern, value: value_node }) =>
    let value = eval(env, value_node);

    destructure_value(env, pattern, value);

    value;

  // Control flow
  | Ast.If_cond({ pred: pred_node, then_: then_node, else_: else_node }) =>
    let pred = eval(env, pred_node);

    switch (pred, else_node) {
    | (Value.Boolean(true), _) => eval_last(env, then_node)
    | (Value.Boolean(false), Some(else_node)) => eval_last(env, else_node)
    | (Value.Boolean(false), None) => Value.Unit

    | _ => failwith("Predicate in if conditional must be a boolean")
    };

  | Ast.Match_cond({ value: value_node, branches }) =>
    let value = eval(env, value_node);

    eval_match(env, value, branches);

  // Variables
  | Ast.Variable({ name }) => lookup(env, name)

  // Values
  | Ast.List_literal({ value: item_nodes }) =>
    let items = List.map(eval(env), item_nodes);

    Value.List(items);

  | Ast.String({ value }) => Value.String(value)
  | Ast.Number({ value }) => Value.Number(value)
  | Ast.Boolean({ value }) => Value.Boolean(value)

  | Ast.Unit => Value.Unit
  };
};

let run_prelude = () => {
  let scope = new_scope("prelude", None);

  let prelude = Pipeline.compile("", Prelude.code);

  // Prelude -> defines the builtins, e.g. + and print
  eval(scope, prelude) |> ignore;

  scope;
};

let run_program = (file, program, prelude_scope) => {
  // The scope is named after its file path, just like imported files, for resolving import paths
  let global_scope = new_scope(file, Some(prelude_scope));

  Hashtbl.replace(imported_modules, file, None);

  // User program
  eval(global_scope, program) |> ignore;

  // Run (def main) entrypoint if its defined
  switch (Hashtbl.find_opt(Value.(global_scope.vars), Constants.entrypoint)) {
  | Some(entrypoint) => call([], entrypoint) |> ignore
  | None => ()
  };
};

let run = (~debug as is_debug=false, file, program) => {
  let prelude_scope = run_prelude();

  debug := is_debug;

  run_program(Unix.realpath(file), program, prelude_scope);
};
