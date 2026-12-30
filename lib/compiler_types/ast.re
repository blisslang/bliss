[@deriving bliss_pretty]
type node = {
  kind: node_kind,
  loc: Location.location,
}

and node_kind =
  // Program structure
  | Program({body: list(node)})
  | Import({
      path: symbol,
      members: import_members,
    })
  | Module_def({
      name: symbol,
      body: list(node),
    })
  | Do_block({body: list(node)})
  // Functions
  | Lambda({
      params: list(pattern),
      body: list(node),
    })
  | Func_call({
      callee: node,
      args: list(node),
    })
  | Intrinsic_func({
      name: symbol,
      args: list(node),
    })
  // Bindings
  | Let_binding({
      pattern,
      value: node,
    })
  // Control flow
  | If_cond({
      pred: node,
      then_: node,
      else_: option(node),
    })
  | Match_cond({
      value: node,
      branches: list((pattern, node)),
    })
  // Variables
  | Variable({name: string})
  // Data structures
  | List_literal({value: list(node)})
  // Primitive values
  | String({value: string})
  | Number({value: float})
  | Boolean({value: bool})
  | Unit

and pattern = {
  p_kind: pattern_kind,
  p_loc: Location.location,
}

and pattern_kind =
  // _
  | P_wildcard
  // name
  | P_named_value({name: string})
  // "add", 5, true, nil and []
  | P_literal({value: node})
  // [head & tail]
  | P_head_tail({
      head: pattern,
      tail: pattern,
    })
  // (let name pattern)
  | P_let_binding({
      name: symbol,
      pattern,
    })
  // (where pattern pred)
  | P_where({
      pattern,
      pred: node,
    })

and import_members =
  // utils/name
  | I_module({name: symbol})
  // [name name]
  | I_selected({members: list((symbol, symbol))})
  // *
  | I_all

// A name in the code and where it is, e.g. the path in an import
and symbol = {
  s_name: string,
  s_loc: Location.location,
};

// Shows a pattern like it looks in the code, e.g. [a b & rest]
let rec pattern_to_code = pattern =>
  switch (pattern.p_kind) {
  | P_wildcard => "_"
  | P_named_value({ name }) => name

  | P_literal({ value: { kind: String({ value }) } }) =>
    Printf.sprintf("\"%s\"", value)
  | P_literal({ value: { kind: Number({ value }) } }) =>
    Printf.sprintf("%.15g", value)
  | P_literal({ value: { kind: Boolean({ value }) } }) =>
    string_of_bool(value)
  | P_literal({ value: { kind: Unit } }) => "nil"

  | P_let_binding({ name: { s_name: name, _ }, pattern: let_pattern }) =>
    Printf.sprintf("(let %s %s)", name, pattern_to_code(let_pattern))

  | P_where({ pattern: where_pattern, _ }) =>
    Printf.sprintf("(where %s ...)", pattern_to_code(where_pattern))

  // [] and [head & tail]
  | P_literal(_)
  | P_head_tail(_) =>
    Printf.sprintf(
      "[%s]",
      String.concat(" ", list_pattern_to_code(pattern)),
    )
  }

and list_pattern_to_code = pattern =>
  switch (pattern.p_kind) {
  | P_literal({ value: { kind: List_literal(_) } }) => []

  | P_head_tail({ head, tail }) => [
      pattern_to_code(head),
      ...list_pattern_to_code(tail),
    ]

  | _ => ["&", pattern_to_code(pattern)]
  };
