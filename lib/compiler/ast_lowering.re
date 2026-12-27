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

and lower_import = loc =>
  fun
  | [] => failwith("Malformed import")

  // (import path/module)
  | [Expr.Symbol(path, _)] => {
      let name = Filename.basename(path);

      Ast.{
        kind:
          Ast.Import({
            path,
            members: Ast.I_module({ name: name }),
          }),
        loc,
      };
    }

  // (import path/module *)
  | [Expr.Symbol(path, _), Expr.Symbol(s, _)]
      when String.equal(s, Constants.import_all_wildcard) =>
    Ast.{
      kind:
        Ast.Import({
          path,
          members: Ast.I_all,
        }),
      loc,
    }

  // (import path/module name)
  | [Expr.Symbol(path, _), Expr.Symbol(name, _)] =>
    Ast.{
      kind:
        Ast.Import({
          path,
          members: Ast.I_module({ name: name }),
        }),
      loc,
    }

  // (import path/module [member1 member2 ...])
  | [Expr.Symbol(path, _), Expr.Value_list(member_items, _)] => {
      let members = List.map(lower_import_member, member_items);

      Ast.{
        kind:
          Ast.Import({
            path,
            members: Ast.I_selected({ members: members }),
          }),
        loc,
      };
    }

  | _ => failwith("Wrong number of args for import")

and lower_module_def = loc =>
  fun
  // (mod name ...)
  | [Expr.Symbol(name, _), ...body_items] => {
      let body = lower_body(body_items);

      Ast.{
        kind:
          Ast.Module_def({
            name,
            body,
          }),
        loc,
      };
    }

  | _ => failwith("Malformed module definition")

and lower_do_block = (loc, body_items) => {
  // (do ...)
  let body = lower_body(body_items);

  Ast.{
    kind: Ast.Do_block({ body: body }),
    loc,
  };
}

and lower_lambda = loc =>
  fun
  | [] => failwith("Malformed lambda function")

  // (fn [...] (...))
  | [Expr.Value_list(param_items, _), ...body_items] => {
      let params = List.map(lower_pattern, param_items);
      let body = lower_body(body_items);

      Ast.{
        kind:
          Ast.Lambda({
            params,
            body,
          }),
        loc,
      };
    }

  | _ => failwith("Wrong number of args for lambda function")

and lower_def = loc =>
  fun
  | []
  | [Expr.Symbol(_, _)] => failwith("Malformed function definition")

  // (def name [...] (...))
  | [Expr.Symbol(name, _), Expr.Value_list(_) as param_item, ...body_items]
      when !List.is_empty(body_items) => {
      let value = lower_lambda(loc, [param_item, ...body_items]);

      Ast.{
        kind:
          Ast.Let_binding({
            pattern: Ast.P_named_value({ name: name }),
            value,
          }),
        loc,
      };
    }

  // (def name (...))
  | [Expr.Symbol(name, _), ...body_items] => {
      let value =
        lower_lambda(loc, [Expr.Value_list([], loc), ...body_items]);

      Ast.{
        kind:
          Ast.Let_binding({
            pattern: Ast.P_named_value({ name: name }),
            value,
          }),
        loc,
      };
    }

  | _ => failwith("Function name must be a symbol")

and lower_pipe =
  fun
  | [] => failwith("Malformed pipe")

  // (|> value f g)
  | [value_item, ...func_items] => {
      let value = lower_expr(value_item);

      List.fold_left(
        (arg, func_item) => {
          let callee = lower_expr(func_item);

          Ast.{
            kind:
              Ast.Func_call({
                callee,
                args: [arg],
              }),
            loc: callee.loc,
          };
        },
        value,
        func_items,
      );
    }

and lower_let_binding = loc =>
  fun
  | [] => failwith("Malformed let binding")

  // (let pattern value)
  | [pattern_item, value_item] => {
      let pattern = lower_pattern(pattern_item);
      let value = lower_expr(value_item);

      Ast.{
        kind:
          Ast.Let_binding({
            pattern,
            value,
          }),
        loc,
      };
    }

  | _ => failwith("Wrong number of args for let binding")

and lower_if_cond = loc =>
  fun
  | [] => failwith("Malformed if conditional")

  // (if (...) then)
  | [pred_item, then_item] => {
      let pred = lower_expr(pred_item);
      let then_ = lower_expr(then_item);

      Ast.{
        kind:
          Ast.If_cond({
            pred,
            then_,
            else_: None,
          }),
        loc,
      };
    }

  // (if (...) then else)
  | [pred_item, then_item, else_item] => {
      let pred = lower_expr(pred_item);
      let then_ = lower_expr(then_item);
      let else_ = lower_expr(else_item);

      Ast.{
        kind:
          Ast.If_cond({
            pred,
            then_,
            else_: Some(else_),
          }),
        loc,
      };
    }

  | _ => failwith("Wrong number of args for if conditional")

and lower_cond =
  fun
  | [] => failwith("Malformed conditional")

  // [else ...]
  | [Expr.Value_list([Expr.Symbol("else", _), ...body_items], branch_loc)]
      when !List.is_empty(body_items) =>
    lower_do_block(branch_loc, body_items)

  | [Expr.Value_list([Expr.Symbol("else", _), ..._], _), _, ..._] =>
    failwith("Else must be the last branch in conditional")

  // [(...) then]
  | [Expr.Value_list([pred_item, ...body_items], branch_loc), ...rest]
      when !List.is_empty(body_items) => {
      let pred = lower_expr(pred_item);
      let then_ = lower_do_block(branch_loc, body_items);
      let else_ = List.is_empty(rest) ? None : Some(lower_cond(rest));

      Ast.{
        kind:
          Ast.If_cond({
            pred,
            then_,
            else_,
          }),
        loc: branch_loc,
      };
    }

  | _ => failwith("Malformed branch in conditional")

and lower_list_pattern = loc =>
  fun
  // []
  | [] =>
    Ast.P_literal({
      value:
        Ast.{
          kind: Ast.List_literal({ value: [] }),
          loc,
        },
    })

  // [... & rest]
  | [Expr.Symbol("&", _), rest_item] => lower_pattern(rest_item)

  | [Expr.Symbol("&", _), ..._] =>
    failwith("Expected exactly one pattern after `&` in pattern")

  // [head ...]
  | [head_item, ...tail_items] => {
      let head = lower_pattern(head_item);
      let tail = lower_list_pattern(loc, tail_items);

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
  | Expr.Value_list(items, list_loc) => lower_list_pattern(list_loc, items)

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
  | Expr.Value_list([pattern_item, ...body_items], branch_loc)
      when !List.is_empty(body_items) => {
      let pattern = lower_pattern(pattern_item);
      let body = lower_do_block(branch_loc, body_items);

      (pattern, body);
    }

  | _ => failwith("Malformed branch in match")

and lower_match_cond = loc =>
  fun
  | [] => failwith("Malformed match conditional")

  // (match value [pattern ...] ...)
  | [value_item, ...branch_items] => {
      let value = lower_expr(value_item);
      let branches = List.map(lower_match_cond_branch, branch_items);

      Ast.{
        kind:
          Ast.Match_cond({
            value,
            branches,
          }),
        loc,
      };
    }

and lower_and = loc =>
  fun
  | [] => failwith("Malformed and")

  | [item] => lower_expr(item)

  // (and lhs rhs)
  | [pred_item, ...rest] => {
      let pred = lower_expr(pred_item);
      let then_ = lower_and(loc, rest);
      let else_ =
        Some(
          Ast.{
            kind: Ast.Boolean({ value: false }),
            loc,
          },
        );

      Ast.{
        kind:
          Ast.If_cond({
            pred,
            then_,
            else_,
          }),
        loc,
      };
    }

and lower_or = loc =>
  fun
  | [] => failwith("Malformed or")

  | [item] => lower_expr(item)

  // (or lhs rhs)
  | [pred_item, ...rest] => {
      let pred = lower_expr(pred_item);
      let then_ =
        Ast.{
          kind: Ast.Boolean({ value: true }),
          loc,
        };
      let else_ = Some(lower_or(loc, rest));

      Ast.{
        kind:
          Ast.If_cond({
            pred,
            then_,
            else_,
          }),
        loc,
      };
    }

and lower_func_call = (loc, callee_item, arg_items) => {
  let callee = lower_expr(callee_item);
  let args = lower_body(arg_items);

  Ast.{
    kind:
      Ast.Func_call({
        callee,
        args,
      }),
    loc,
  };
}

and lower_intrinsic = (loc, name, arg_items) => {
  // (@name ...)
  let args = lower_body(arg_items);

  Ast.{
    kind:
      Ast.Intrinsic_func({
        name,
        args,
      }),
    loc,
  };
}

// List expr
and lower_list = loc =>
  fun
  | [] => failwith("Empty expression")

  | [head, ...args] =>
    switch (head) {
    // Program structure
    | Expr.Symbol("import", _) => lower_import(loc, args)
    | Expr.Symbol("mod", _) => lower_module_def(loc, args)
    | Expr.Symbol("do", _) => lower_do_block(loc, args)

    // Functions
    | Expr.Symbol("fn", _) => lower_lambda(loc, args)
    | Expr.Symbol("def", _) => lower_def(loc, args)
    | Expr.Symbol("|>", _) => lower_pipe(args)

    // Variables
    | Expr.Symbol("let", _) => lower_let_binding(loc, args)

    // Control flow
    | Expr.Symbol("if", _) => lower_if_cond(loc, args)
    | Expr.Symbol("cond", _) => lower_cond(args)
    | Expr.Symbol("match", _) => lower_match_cond(loc, args)
    | Expr.Symbol("and", _) => lower_and(loc, args)
    | Expr.Symbol("or", _) => lower_or(loc, args)

    // Intrinsics
    | Expr.Symbol(name, _)
        when String.starts_with(~prefix=Constants.intrinsic_prefix, name) =>
      lower_intrinsic(loc, name, args)

    | _ => lower_func_call(loc, head, args)
    }

// Primitive expr
and lower_expr =
  fun
  // Expr lists
  | Expr.List(items, loc) =>
    Location.keep(() => {
      Location.set(loc);

      lower_list(loc, items);
    })

  // Value lists
  | Expr.Value_list(items, loc) =>
    Ast.{
      kind: Ast.List_literal({ value: lower_body(items) }),
      loc,
    }

  // Primitive values
  | Expr.String(value, loc) =>
    Ast.{
      kind: Ast.String({ value: value }),
      loc,
    }
  | Expr.Number(value, loc) =>
    Ast.{
      kind: Ast.Number({ value: value }),
      loc,
    }

  // Builtin values
  | Expr.Symbol("true", loc) =>
    Ast.{
      kind: Ast.Boolean({ value: true }),
      loc,
    }
  | Expr.Symbol("false", loc) =>
    Ast.{
      kind: Ast.Boolean({ value: false }),
      loc,
    }
  | Expr.Symbol("nil", loc) =>
    Ast.{
      kind: Ast.Unit,
      loc,
    }

  // Variables
  | Expr.Symbol(name, loc) =>
    Ast.{
      kind: Ast.Variable({ name: name }),
      loc,
    }

// List of exprs
and lower_body = items => List.map(lower_expr, items);

// Validates that the program is formatted correctly
// - If main is defined -> no code is allowed outside of the main entrypoint (only definitions)
// - If main is not defined -> runs the top-level code top to bottom without an entrypoint
let check_top_level = body => {
  let is_main =
    fun
    | Ast.{
        kind: Ast.Let_binding({ pattern: Ast.P_named_value({ name }), _ }),
        _,
      }
        when String.equal(name, Constants.entrypoint) =>
      true
    | _ => false;

  let is_definition =
    fun
    | Ast.{ kind: Ast.Import(_), _ }
    | Ast.{ kind: Ast.Module_def(_), _ }
    | Ast.{ kind: Ast.Let_binding(_), _ } => true
    | _ => false;

  if (List.exists(is_main, body)) {
    switch (List.find_opt(node => !is_definition(node), body)) {
    | Some({ loc, _ }) =>
      Location.set(loc);
      failwith("Only definitions are allowed outside of `(def main)`");

    | None => ()
    };
  };
};

let lower_program =
  fun
  | Expr.List([], loc) =>
    Ast.{
      kind: Ast.Unit,
      loc,
    }

  | Expr.List(body_items, loc) => {
      let body = lower_body(body_items);

      check_top_level(body);

      Ast.{
        kind: Ast.Program({ body: body }),
        loc,
      };
    }

  | _ => failwith("Malformed program");

let lower = syntax => lower_program(syntax);
