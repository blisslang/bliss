open Containers;
open Types;

// Special forms

let rec lower_import_member =
  fun
  // member
  | Expr.Symbol(member, _) => (member, member)

  // (let name member)
  | Expr.List(
      [
        Expr.Symbol("let", _),
        Expr.Symbol(name, _),
        Expr.Symbol(member, _),
      ],
      _,
    ) => (
      member,
      name,
    )

  | _ => failwith("Imported members must be symbols")

and lower_import =
  fun
  | [] => failwith("Malformed import")

  // (import path/module)
  | [Expr.Symbol(path, _)] => {
      let name = Filename.basename(path);

      Ast.Import({
        path,
        members: Ast.I_module({ name: name }),
      });
    }

  // (import path/module *)
  | [Expr.Symbol(path, _), Expr.Symbol(s, _)]
      when String.equal(s, Constants.import_all_wildcard) =>
    Ast.Import({
      path,
      members: Ast.I_all,
    })

  // (import path/module name)
  | [Expr.Symbol(path, _), Expr.Symbol(name, _)] =>
    Ast.Import({
      path,
      members: Ast.I_module({ name: name }),
    })

  // (import path/module [member1 member2 ...])
  | [Expr.Symbol(path, _), Expr.Value_list(member_items, _)] => {
      let members = List.map(lower_import_member, member_items);

      Ast.Import({
        path,
        members: Ast.I_selected({ members: members }),
      });
    }

  | _ => failwith("Wrong number of args for import")

and lower_module_def =
  fun
  // (mod name ...)
  | [Expr.Symbol(name, _), ...body_items] => {
      let body = lower_body(body_items);

      Ast.Module_def({
        name,
        body,
      });
    }

  | _ => failwith("Malformed module definition")

and lower_do_block = body_items => {
  // (do ...)
  let body = lower_body(body_items);

  Ast.Do_block({ body: body });
}

and lower_lambda =
  fun
  | [] => failwith("Malformed lambda function")

  // (fn [...] (...))
  | [Expr.Value_list(param_items, _), ...body_items] => {
      let params = List.map(lower_pattern, param_items);
      let body = lower_body(body_items);

      Ast.Lambda({
        params,
        body,
      });
    }

  | _ => failwith("Wrong number of args for lambda function")

and lower_def =
  fun
  | []
  | [Expr.Symbol(_, _)] => failwith("Malformed function definition")

  // (def name [...] (...))
  | [Expr.Symbol(name, _), Expr.Value_list(_) as param_item, ...body_items]
      when !List.is_empty(body_items) => {
      let value = lower_lambda([param_item, ...body_items]);

      Ast.Let_binding({
        pattern: Ast.P_named_value({ name: name }),
        value,
      });
    }

  // (def name (...))
  | [Expr.Symbol(name, loc), ...body_items] => {
      let value = lower_lambda([Expr.Value_list([], loc), ...body_items]);

      Ast.Let_binding({
        pattern: Ast.P_named_value({ name: name }),
        value,
      });
    }

  | _ => failwith("Function name must be a symbol")

and lower_pipe =
  fun
  | [] => failwith("Malformed pipe")

  // (|> value f g)
  | [value_item, ...func_items] => {
      let value = lower_expr(value_item);

      List.fold_left(
        (arg, func_item) =>
          Ast.Func_call({
            callee: lower_expr(func_item),
            args: [arg],
          }),
        value,
        func_items,
      );
    }

and lower_let_binding =
  fun
  | [] => failwith("Malformed let binding")

  // (let pattern value)
  | [pattern_item, value_item] => {
      let pattern = lower_pattern(pattern_item);
      let value = lower_expr(value_item);

      Ast.Let_binding({
        pattern,
        value,
      });
    }

  | _ => failwith("Wrong number of args for let binding")

and lower_if_cond =
  fun
  | [] => failwith("Malformed if conditional")

  // (if (...) then)
  | [pred_item, then_item] => {
      let pred = lower_expr(pred_item);
      let then_ = lower_expr(then_item);

      Ast.If_cond({
        pred,
        then_,
        else_: None,
      });
    }

  // (if (...) then else)
  | [pred_item, then_item, else_item] => {
      let pred = lower_expr(pred_item);
      let then_ = lower_expr(then_item);
      let else_ = lower_expr(else_item);

      Ast.If_cond({
        pred,
        then_,
        else_: Some(else_),
      });
    }

  | _ => failwith("Wrong number of args for if conditional")

and lower_cond =
  fun
  | [] => failwith("Malformed conditional")

  // [else ...]
  | [Expr.Value_list([Expr.Symbol("else", _), ...body_items], _)]
      when !List.is_empty(body_items) =>
    lower_do_block(body_items)

  | [Expr.Value_list([Expr.Symbol("else", _), ..._], _), _, ..._] =>
    failwith("Else must be the last branch in conditional")

  // [(...) then]
  | [Expr.Value_list([pred_item, ...body_items], _), ...rest]
      when !List.is_empty(body_items) => {
      let pred = lower_expr(pred_item);
      let then_ = lower_do_block(body_items);
      let else_ = List.is_empty(rest) ? None : Some(lower_cond(rest));

      Ast.If_cond({
        pred,
        then_,
        else_,
      });
    }

  | _ => failwith("Malformed branch in conditional")

and lower_list_pattern =
  fun
  // []
  | [] => Ast.P_literal({ value: Ast.List_literal({ value: [] }) })

  // [... & rest]
  | [Expr.Symbol("&", _), rest_item] => lower_pattern(rest_item)

  | [Expr.Symbol("&", _), ..._] =>
    failwith("Expected exactly one pattern after `&` in pattern")

  // [head ...]
  | [head_item, ...tail_items] => {
      let head = lower_pattern(head_item);
      let tail = lower_list_pattern(tail_items);

      Ast.P_head_tail({
        head,
        tail,
      });
    }

and lower_pattern =
  fun
  // _
  | Expr.Symbol(symbol, _) when String.equal(symbol, Constants.wildcard) => Ast.P_wildcard

  // (let name pattern)
  | Expr.List(
      [Expr.Symbol("let", _), Expr.Symbol(name, _), pattern_item],
      _,
    ) => {
      let pattern = lower_pattern(pattern_item);

      Ast.P_let_binding({
        name,
        pattern,
      });
    }

  // (where pattern (...))
  | Expr.List([Expr.Symbol("where", _), pattern_item, pred_item], _) => {
      let pattern = lower_pattern(pattern_item);
      let pred = lower_expr(pred_item);

      Ast.P_where({
        pattern,
        pred,
      });
    }

  | Expr.List(_) =>
    failwith(
      "Only `(let name pattern)` and `(where pattern predicate)` are allowed in pattern",
    )

  // [...]
  | Expr.Value_list(items, _) => lower_list_pattern(items)

  | (
      Expr.String(_, _) | Expr.Number(_, _) |
      Expr.Symbol("true" | "false" | "nil", _)
    ) as value_item => {
      let value = lower_expr(value_item);

      Ast.P_literal({ value: value });
    }

  // name
  | Expr.Symbol(name, _) => Ast.P_named_value({ name: name })

and lower_match_cond_branch =
  fun
  // [pattern ...]
  | Expr.Value_list([pattern_item, ...body_items], _)
      when !List.is_empty(body_items) => {
      let pattern = lower_pattern(pattern_item);
      let body = lower_do_block(body_items);

      (pattern, body);
    }

  | _ => failwith("Malformed branch in match")

and lower_match_cond =
  fun
  | [] => failwith("Malformed match conditional")

  // (match value [pattern ...] ...)
  | [value_item, ...branch_items] => {
      let value = lower_expr(value_item);
      let branches = List.map(lower_match_cond_branch, branch_items);

      Ast.Match_cond({
        value,
        branches,
      });
    }

and lower_and =
  fun
  | [] => failwith("Malformed and")

  | [item] => lower_expr(item)

  // (and lhs rhs)
  | [pred_item, ...rest] => {
      let pred = lower_expr(pred_item);
      let then_ = lower_and(rest);
      let else_ = Some(Ast.Boolean({ value: false }));

      Ast.If_cond({
        pred,
        then_,
        else_,
      });
    }

and lower_or =
  fun
  | [] => failwith("Malformed or")

  | [item] => lower_expr(item)

  // (or lhs rhs)
  | [pred_item, ...rest] => {
      let pred = lower_expr(pred_item);
      let then_ = Ast.Boolean({ value: true });
      let else_ = Some(lower_or(rest));

      Ast.If_cond({
        pred,
        then_,
        else_,
      });
    }

and lower_func_call = (callee_item, arg_items) => {
  let callee = lower_expr(callee_item);
  let args = lower_body(arg_items);

  Ast.Func_call({
    callee,
    args,
  });
}

and lower_intrinsic = (name, arg_items) => {
  // (@name ...)
  let args = lower_body(arg_items);

  Ast.Intrinsic_func({
    name,
    args,
  });
}

// List expr
and lower_list = items =>
  switch (items) {
  | [] => failwith("Empty expression")

  | [head, ...args] =>
    switch (head) {
    // Program structure
    | Expr.Symbol("import", _) => lower_import(args)
    | Expr.Symbol("mod", _) => lower_module_def(args)
    | Expr.Symbol("do", _) => lower_do_block(args)

    // Functions
    | Expr.Symbol("fn", _) => lower_lambda(args)
    | Expr.Symbol("def", _) => lower_def(args)
    | Expr.Symbol("|>", _) => lower_pipe(args)

    // Variables
    | Expr.Symbol("let", _) => lower_let_binding(args)

    // Control flow
    | Expr.Symbol("if", _) => lower_if_cond(args)
    | Expr.Symbol("cond", _) => lower_cond(args)
    | Expr.Symbol("match", _) => lower_match_cond(args)
    | Expr.Symbol("and", _) => lower_and(args)
    | Expr.Symbol("or", _) => lower_or(args)

    // Intrinsics
    | Expr.Symbol(name, _)
        when String.starts_with(~prefix=Constants.intrinsic_prefix, name) =>
      lower_intrinsic(name, args)

    | _ => lower_func_call(head, args)
    }
  }

// Primitive expr
and lower_expr =
  fun
  // Expr lists
  | Expr.List(items, _) => lower_list(items)

  // Value lists
  | Expr.Value_list(items, _) =>
    Ast.List_literal({ value: lower_body(items) })

  // Primitive values
  | Expr.String(value, _) => Ast.String({ value: value })
  | Expr.Number(value, _) => Ast.Number({ value: value })

  // Builtin values
  | Expr.Symbol("true", _) => Ast.Boolean({ value: true })
  | Expr.Symbol("false", _) => Ast.Boolean({ value: false })
  | Expr.Symbol("nil", _) => Ast.Unit

  // Variables
  | Expr.Symbol(name, _) => Ast.Variable({ name: name })

// List of exprs
and lower_body = items => List.map(lower_expr, items);

// Validates that the program is formatted correctly
// - If main is defined -> no code is allowed outside of the main entrypoint (only definitions)
// - If main is not defined -> runs the top-level code top to bottom without an entrypoint
let check_top_level = body => {
  let is_main =
    fun
    | Ast.Let_binding({ pattern: Ast.P_named_value({ name }), _ })
        when String.equal(name, Constants.entrypoint) =>
      true
    | _ => false;

  let is_definition =
    fun
    | Ast.Import(_)
    | Ast.Module_def(_)
    | Ast.Let_binding(_) => true
    | _ => false;

  if (List.exists(is_main, body) && !List.for_all(is_definition, body)) {
    failwith("Only definitions are allowed outside of `(def main)`");
  };
};

let lower_program =
  fun
  | Expr.List([], _) => Ast.Unit

  | Expr.List(body_items, _) => {
      let body = lower_body(body_items);

      check_top_level(body);

      Ast.Program({ body: body });
    }

  | _ => failwith("Malformed program");

let lower = syntax => lower_program(syntax);
