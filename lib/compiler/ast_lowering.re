open Containers;
open Types;

// Points at the args that are too many, or at everything if there are too few
let fail_args = (loc, max, items, message) =>
  switch (List.drop(max, items)) {
  | [] => Error.fail(loc, message)
  | extra_args =>
    Error.fail(Location.span(List.map(Expr.get_loc, extra_args)), message)
  };

// Special forms

let rec lower_import_member =
  fun
  // member
  | Expr.Symbol(member_string, member_loc) => {
      let member = lower_symbol(member_loc, member_string);

      (member, member);
    }

  // (let name member)
  | Expr.List(
      [
        Expr.Symbol("let", _),
        Expr.Symbol(name_string, name_loc),
        Expr.Symbol(member_string, member_loc),
      ],
      _,
    ) => {
      let name = lower_symbol(name_loc, name_string);
      let member = lower_symbol(member_loc, member_string);

      (member, name);
    }

  | member_item =>
    Error.fail(Expr.get_loc(member_item), "Imported members must be symbols")

and lower_import = loc =>
  fun
  | [] => Error.fail(loc, "Malformed import")

  // (import path/module)
  | [Expr.Symbol(path_string, path_loc)] => {
      let path = lower_symbol(path_loc, path_string);
      let name = lower_symbol(path_loc, Filename.basename(path_string));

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
  | [Expr.Symbol(path_string, path_loc), Expr.Symbol(s, _)]
      when String.equal(s, Constants.import_all_wildcard) => {
      let path = lower_symbol(path_loc, path_string);

      Ast.{
        kind:
          Ast.Import({
            path,
            members: Ast.I_all,
          }),
        loc,
      };
    }

  // (import path/module name)
  | [Expr.Symbol(path_string, path_loc), Expr.Symbol(name_string, name_loc)] => {
      let path = lower_symbol(path_loc, path_string);
      let name = lower_symbol(name_loc, name_string);

      Ast.{
        kind:
          Ast.Import({
            path,
            members: Ast.I_module({ name: name }),
          }),
        loc,
      };
    }

  // (import path/module [member1 member2 ...])
  | [Expr.Symbol(path_string, path_loc), Expr.Value_list(member_items, _)] => {
      let path = lower_symbol(path_loc, path_string);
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

  | items => fail_args(loc, 2, items, "Wrong number of args for import")

and lower_module_def = loc =>
  fun
  // (mod name ...)
  | [Expr.Symbol(name_string, name_loc), ...body_items] => {
      let name = lower_symbol(name_loc, name_string);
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

  | _ => Error.fail(loc, "Malformed module definition")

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
  | [] => Error.fail(loc, "Malformed lambda function")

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

  | [params_item, ..._] =>
    Error.fail(
      Expr.get_loc(params_item),
      "Function parameters must be encased in `[]`",
    )

and lower_def = loc =>
  fun
  | []
  | [Expr.Symbol(_, _)] => Error.fail(loc, "Malformed function definition")

  // (def name [...] (...))
  | [
      Expr.Symbol(name, name_loc),
      Expr.Value_list(_) as param_item,
      ...body_items,
    ]
      when !List.is_empty(body_items) => {
      let value = lower_lambda(loc, [param_item, ...body_items]);

      Ast.{
        kind:
          Ast.Let_binding({
            pattern:
              Ast.{
                p_kind: Ast.P_named_value({ name: name }),
                p_loc: name_loc,
              },
            value,
          }),
        loc,
      };
    }

  // (def name (...))
  | [Expr.Symbol(name, name_loc), ...body_items] => {
      let value =
        lower_lambda(loc, [Expr.Value_list([], loc), ...body_items]);

      Ast.{
        kind:
          Ast.Let_binding({
            pattern:
              Ast.{
                p_kind: Ast.P_named_value({ name: name }),
                p_loc: name_loc,
              },
            value,
          }),
        loc,
      };
    }

  | [name_item, ..._] =>
    Error.fail(Expr.get_loc(name_item), "Function name must be a symbol")

and lower_pipe = loc =>
  fun
  | [] => Error.fail(loc, "Malformed pipe")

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
  | [] => Error.fail(loc, "Malformed let binding")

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

  | items => fail_args(loc, 2, items, "Wrong number of args for let binding")

and lower_if_cond = loc =>
  fun
  | [] => Error.fail(loc, "Malformed if conditional")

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

  | items =>
    fail_args(loc, 3, items, "Wrong number of args for if conditional")

and lower_cond = loc =>
  fun
  | [] => Error.fail(loc, "Malformed conditional")

  // [else ...]
  | [Expr.Value_list([Expr.Symbol("else", _), ...body_items], branch_loc)]
      when !List.is_empty(body_items) =>
    lower_do_block(branch_loc, body_items)

  | [Expr.Value_list([Expr.Symbol("else", _), ..._], branch_loc), _, ..._] =>
    Error.fail(
      branch_loc,
      "Else branch must be the last branch in conditional",
    )

  // [(...) then]
  | [Expr.Value_list([pred_item, ...body_items], branch_loc), ...rest]
      when !List.is_empty(body_items) => {
      let pred = lower_expr(pred_item);
      let then_ = lower_do_block(branch_loc, body_items);
      let else_ = List.is_empty(rest) ? None : Some(lower_cond(loc, rest));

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

  | [branch_item, ..._] =>
    Error.fail(Expr.get_loc(branch_item), "Malformed branch in conditional")

and lower_list_pattern = loc =>
  fun
  // []
  | [] =>
    Ast.{
      p_kind:
        Ast.P_literal({
          value:
            Ast.{
              kind: Ast.List_literal({ value: [] }),
              loc,
            },
        }),
      p_loc: loc,
    }

  // [... & rest]
  | [Expr.Symbol("&", _), rest_item] => lower_pattern(rest_item)

  | [Expr.Symbol("&", _), ...items] =>
    fail_args(
      loc,
      1,
      items,
      "Expected exactly one pattern after `&` in pattern",
    )

  // [head ...]
  | [head_item, ...tail_items] => {
      let head = lower_pattern(head_item);
      let tail = lower_list_pattern(loc, tail_items);

      Ast.{
        p_kind:
          Ast.P_head_tail({
            head,
            tail,
          }),
        p_loc: loc,
      };
    }

and lower_pattern =
  fun
  // _
  | Expr.Symbol(symbol, loc) when String.equal(symbol, Constants.wildcard) =>
    Ast.{
      p_kind: Ast.P_wildcard,
      p_loc: loc,
    }

  // (let name pattern)
  | Expr.List(
      [
        Expr.Symbol("let", _),
        Expr.Symbol(name_string, name_loc),
        pattern_item,
      ],
      loc,
    ) => {
      let name = lower_symbol(name_loc, name_string);
      let pattern = lower_pattern(pattern_item);

      Ast.{
        p_kind:
          Ast.P_let_binding({
            name,
            pattern,
          }),
        p_loc: loc,
      };
    }

  // (where pattern (...))
  | Expr.List([Expr.Symbol("where", _), pattern_item, pred_item], loc) => {
      let pattern = lower_pattern(pattern_item);
      let pred = lower_expr(pred_item);

      Ast.{
        p_kind:
          Ast.P_where({
            pattern,
            pred,
          }),
        p_loc: loc,
      };
    }

  | Expr.List(_) as expr_item =>
    Error.fail(
      Expr.get_loc(expr_item),
      "Only `(let name pattern)` and `(where pattern predicate)` are allowed in patterns",
    )

  // [...]
  | Expr.Value_list(items, list_loc) => lower_list_pattern(list_loc, items)

  | (
      Expr.String(_, _) | Expr.Number(_, _) |
      Expr.Symbol("true" | "false" | "nil", _)
    ) as value_item => {
      let value = lower_expr(value_item);

      Ast.{
        p_kind: Ast.P_literal({ value: value }),
        p_loc: Expr.get_loc(value_item),
      };
    }

  // name
  | Expr.Symbol(name, loc) =>
    Ast.{
      p_kind: Ast.P_named_value({ name: name }),
      p_loc: loc,
    }

and lower_match_cond_branch =
  fun
  // [pattern ...]
  | Expr.Value_list([pattern_item, ...body_items], branch_loc)
      when !List.is_empty(body_items) => {
      let pattern = lower_pattern(pattern_item);
      let body = lower_do_block(branch_loc, body_items);

      (pattern, body);
    }

  | branch_item =>
    Error.fail(Expr.get_loc(branch_item), "Malformed branch in match")

and lower_match_cond = loc =>
  fun
  | [] => Error.fail(loc, "Malformed match conditional")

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
  | [] => Error.fail(loc, "Malformed and")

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
  | [] => Error.fail(loc, "Malformed or")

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
  | [] => Error.fail(loc, "Empty expression")

  | [head, ...args] =>
    switch (head) {
    // Program structure
    | Expr.Symbol("import", _) => lower_import(loc, args)
    | Expr.Symbol("mod", _) => lower_module_def(loc, args)
    | Expr.Symbol("do", _) => lower_do_block(loc, args)

    // Functions
    | Expr.Symbol("fn", _) => lower_lambda(loc, args)
    | Expr.Symbol("def", _) => lower_def(loc, args)
    | Expr.Symbol("|>", _) => lower_pipe(loc, args)

    // Variables
    | Expr.Symbol("let", _) => lower_let_binding(loc, args)

    // Control flow
    | Expr.Symbol("if", _) => lower_if_cond(loc, args)
    | Expr.Symbol("cond", _) => lower_cond(loc, args)
    | Expr.Symbol("match", _) => lower_match_cond(loc, args)
    | Expr.Symbol("and", _) => lower_and(loc, args)
    | Expr.Symbol("or", _) => lower_or(loc, args)

    // Intrinsics
    | Expr.Symbol(name_string, _)
        when
          String.starts_with(~prefix=Constants.intrinsic_prefix, name_string) =>
      let name = lower_symbol(loc, name_string);

      lower_intrinsic(loc, name, args);

    | _ => lower_func_call(loc, head, args)
    }

// Primitive expr
and lower_expr =
  fun
  // Expr lists
  | Expr.List(items, loc) => lower_list(loc, items)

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

// String with location
and lower_symbol = (loc, name) =>
  Ast.{
    s_name: name,
    s_loc: loc,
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
        kind:
          Ast.Let_binding({
            pattern: Ast.{ p_kind: Ast.P_named_value({ name }), _ },
            _,
          }),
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
    | Some({ loc: definition_loc, _ }) =>
      Error.fail(
        definition_loc,
        "Only definitions are allowed outside of `(def main)`",
      )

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

  // Only possible if the parser itself fails, cant ever be reached in a real user program
  | _ => failwith("Malformed program");

let lower = syntax => lower_program(syntax);
