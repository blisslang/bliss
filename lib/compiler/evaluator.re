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

and lookup = (usage_loc, env, name) =>
  switch (find_value(env, name)) {
  | Some(value) => value

  | None =>
    let names =
      List.map(fst, Ast_lowering.special_forms) @ names_in_scope(env);

    Error.fail(
      usage_loc,
      Error.Variable_not_defined(
        name,
        Suggestions.find_similar(name, names),
      ),
    );
  }

and find_value = (env, name) =>
  switch (Value.(Hashtbl.find_opt(env.vars, name), env.parent)) {
  | (None, Some(parent)) => find_value(parent, name)
  | (value, _) => value
  }

// All names that can be used from a scope, including the ones in its parents
and names_in_scope = env => {
  let names = Hashtbl.keys_list(Value.(env.vars));

  switch (Value.(env.parent)) {
  | Some(parent) => names @ names_in_scope(parent)
  | None => names
  };
}

// The scope of the file the code is in, which is always the one right below the prelude
and file_scope = env =>
  switch (Value.(env.parent)) {
  | Some({ parent: Some(_), _ } as parent) => file_scope(parent)
  | _ => env
  }

// The files next to the one that wasn't found, written like in an import, e.g. lib/string-utils
and similar_modules = (path, file) =>
  switch (Sys.readdir(Filename.dirname(file))) {
  | exception (Sys_error(_)) => []

  | files =>
    let name_length = String.length(Filename.basename(path));
    let folder = String.take(String.length(path) - name_length, path);

    Array.to_list(files)
    |> List.filter_map(String.chop_suffix(~suf=Constants.source_file_ext))
    |> List.map(name => Printf.sprintf("%s%s", folder, name))
    |> Suggestions.find_similar(path);
  }

and import_module = (path_loc, env, path) => {
  let importer = file_scope(env);

  // The path starts from the folder of the file with the import
  let folder = Filename.dirname(Value.(importer.name));

  let file =
    Filename.concat(
      folder,
      Printf.sprintf("%s%s", path, Constants.source_file_ext),
    );

  // The same file can be written in different ways, so the real path is used to find it in the table
  let real_path =
    switch (Unix.realpath(file)) {
    | real_path => real_path

    | exception (Unix.Unix_error(Unix.ENOENT, _, _)) =>
      Error.fail(
        path_loc,
        Error.Module_not_found(path, file, similar_modules(path, file)),
      )
    };

  switch (Hashtbl.find_opt(imported_modules, real_path)) {
  // Already imported -> reuse the scope
  | Some(Some(scope)) => scope

  // Started but not finished -> its importing itself
  | Some(None) => Error.fail(path_loc, Error.Circular_import(path))

  // First time -> do the whole import ordeal
  | None =>
    let code = In_channel.(with_open_text(file, input_all));
    let scope = new_scope(file, Value.(importer.parent));

    Hashtbl.replace(imported_modules, real_path, None);

    let module_ = Pipeline.compile(file, code);
    eval(scope, module_) |> ignore;

    // We only set the scope in the imports table after the eval of the module is fully done
    // This is so its None while evaling the module, to catch potential circular imports, etc.
    Hashtbl.replace(imported_modules, real_path, Some(scope));

    scope;
  };
}

// Like a match with only one branch, so the value has to fit the pattern
and destructure_value = (env, pattern, value) =>
  if (!check_pattern_and_define(env, pattern, value)) {
    Error.fail(
      Ast.(pattern.p_loc),
      Error.Pattern_no_match(
        Ast.pattern_to_code(pattern),
        Value.show_value(value),
      ),
    );
  }

// From the first arg to the last one
and args_loc = args => Location.span(List.map(snd, args))

// Applies one arg at a time like an arrow, e.g. int -> int -> bool
// Every arg comes with the place it has in the code, so errors can point at the arg that is wrong
and apply_args =
  fun
  // No more args -> done
  | (callee, []) => callee

  | (
      Value.Lambda({
        params: [param, ...rest_params],
        body: body_nodes,
        env,
      }),
      [(arg, arg_loc), ...rest_args],
    ) => {
      let scope = new_scope("fn", Some(env));

      destructure_value(scope, param, arg);

      switch (rest_params, rest_args) {
      // Nothing is left to do after the last arg
      // So a function can end with calling itself without growing the stack, tail-call optimized
      | ([], []) => eval_body(scope, body_nodes)
      | ([], _) => apply_args((eval_body(scope, body_nodes), rest_args))

      // More params left -> continue with the rest of the function
      | _ =>
        let rest_func =
          Value.Lambda({
            params: rest_params,
            body: body_nodes,
            env: scope,
          });

        apply_args((rest_func, rest_args));
      };
    }

  | (Value.Lambda(_), args) =>
    Error.fail(args_loc(args), Error.Function_takes_no_args)

  | (_, args) => Error.fail(args_loc(args), Error.Function_too_many_args)

and call_prelude = (loc, args, callee) =>
  switch (call(loc, args, callee)) {
  | value => value
  | exception (Error.Bliss_error({ file: "", _ }, message)) =>
    Error.fail(loc, message)
  }

and call = (loc, args) =>
  fun
  // Functions with no params, e.g. main -> executes directly
  | Value.Lambda({ params: [], body: body_nodes, env })
      when List.is_empty(args) => {
      let scope = new_scope("fn", Some(env));

      eval_body(scope, body_nodes);
    }

  // Functions with params -> applies each arg to the function like an arrow, e.g. int -> int -> bool
  | Value.Lambda(_) as callee => apply_args((callee, args))

  | value =>
    Error.fail(loc, Error.Not_callable(Value.describe_value(value)))

// Checks if a value fits a pattern and defines the names in it along the way
and check_pattern_and_define = (env, pattern, value) =>
  switch (pattern.p_kind, value) {
  | (Ast.P_wildcard, _) => true

  | (Ast.P_named_value({ name }), value) =>
    define(env, name, value);

    true;

  | (Ast.P_literal({ value: literal_node }), value) =>
    let literal = eval(env, literal_node);

    Value.equal_value(literal, value);

  | (Ast.P_head_tail({ head, tail }), Value.List([item, ...items])) =>
    check_pattern_and_define(env, head, item)
    && check_pattern_and_define(env, tail, Value.List(items))

  | (Ast.P_head_tail(_), _) => false

  | (Ast.P_let_binding({ name: { s_name: name, _ }, pattern }), value) =>
    define(env, name, value);

    check_pattern_and_define(env, pattern, value);

  | (Ast.P_where({ pattern, pred: pred_node }), value) =>
    if (check_pattern_and_define(env, pattern, value)) {
      let pred = eval(env, pred_node);

      switch (pred) {
      | Value.Boolean(bool) => bool

      | value =>
        Error.fail(
          pred_node.loc,
          Error.Invalid_condition(Value.describe_value(value)),
        )
      };
    } else {
      false;
    }
  }

and eval_match = (env, value) =>
  fun
  | [] => Value.Unit

  | [(pattern, body_node), ...rest] => {
      let scope = new_scope("match", Some(env));

      if (check_pattern_and_define(scope, pattern, value)) {
        eval(scope, body_node);
      } else {
        eval_match(env, value, rest);
      };
    }

and eval_body = env =>
  fun
  | [] => Value.Unit

  | [node] => eval(env, node)

  | [node, ...rest] => {
      eval(env, node) |> ignore;

      eval_body(env, rest);
    }

// Evaluates a node and then goes back to where we were
and eval = (env, { kind, loc }) => {
  switch (kind) {
  // Program structure
  | Ast.Program({ body: body_nodes }) => eval_body(env, body_nodes)

  | Ast.Import({ path: { s_name: path, s_loc: path_loc }, members }) =>
    let scope = import_module(path_loc, env, path);

    switch (members) {
    | Ast.I_module({ name: { s_name: name, _ } }) =>
      define_module(env, name, scope)

    | Ast.I_selected({ members }) =>
      List.iter(
        (
          (
            Ast.{ s_name: member, s_loc: member_loc },
            Ast.{ s_name: name, _ },
          ),
        ) =>
          switch (Hashtbl.find_opt(Value.(scope.vars), member)) {
          | Some(value) => define(env, name, value)

          | None =>
            let names = Hashtbl.keys_list(Value.(scope.vars));

            Error.fail(
              member_loc,
              Error.No_member(
                path,
                member,
                Suggestions.find_similar(member, names),
              ),
            );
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

  | Ast.Module_def({ name: { s_name: name, _ }, body: body_nodes }) =>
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
    let args =
      List.map(
        arg_node => (eval(env, arg_node), Ast.(arg_node.loc)),
        arg_nodes,
      );

    switch (callee) {
    // An empty file is how we handle the prelude
    | Value.Lambda({ body: [{ loc: { file: "", _ }, _ }, ..._], _ }) =>
      call_prelude(loc, args, callee)

    // Otherwise its just a regular user-defined function
    | _ => call(callee_node.loc, args, callee)
    };

  | Ast.Intrinsic_func({ name: { s_name: name, _ }, args: arg_nodes }) =>
    let apply = (args, func) =>
      call(loc, List.map(arg => (arg, loc), args), func);

    let args = List.map(eval(env), arg_nodes);

    // Skips all bliss calling logic (currying, etc.) by calling directly into the Reason functions
    Intrinsics.call(~apply, loc, name, args);

  // Bindings
  | Ast.Let_binding({ pattern, value: value_node }) =>
    let value = eval(env, value_node);

    destructure_value(env, pattern, value);

    value;

  // Control flow
  | Ast.If_cond({ pred: pred_node, then_: then_node, else_: else_node }) =>
    let pred = eval(env, pred_node);

    switch (pred, else_node) {
    | (Value.Boolean(true), _) => eval(env, then_node) // true -> then
    | (Value.Boolean(false), Some(else_node)) => eval(env, else_node) // false with else -> else

    | (Value.Boolean(false), None) => Value.Unit // false without else -> noop

    | (value, _) =>
      Error.fail(
        pred_node.loc,
        Error.Invalid_condition(Value.describe_value(value)),
      )
    };

  | Ast.Match_cond({ value: value_node, branches }) =>
    let value = eval(env, value_node);

    eval_match(env, value, branches);

  // Variables
  | Ast.Variable({ name }) => lookup(loc, env, name)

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

  Hashtbl.replace(imported_modules, Unix.realpath(file), None);

  // User program
  eval(global_scope, program) |> ignore;

  // Run (def main) entrypoint if its defined
  switch (Hashtbl.find_opt(Value.(global_scope.vars), Constants.entrypoint)) {
  | Some(entrypoint) => call(program.loc, [], entrypoint) |> ignore
  | None => ()
  };
};

let run = (~debug as is_debug=false, file, program) => {
  let prelude_scope = run_prelude();

  debug := is_debug;

  run_program(file, program, prelude_scope);
};
