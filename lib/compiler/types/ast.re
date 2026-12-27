[@deriving bliss_pretty]
type node = {
  kind: node_kind,
  loc: Location.location,
}

and node_kind =
  // Program structure
  | Program({body: list(node)})
  | Import({
      path: string,
      members: import_members,
    })
  | Module_def({
      name: string,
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
      name: string,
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

and pattern =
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
      name: string,
      pattern,
    })
  // (where pattern pred)
  | P_where({
      pattern,
      pred: node,
    })

and import_members =
  // utils/name
  | I_module({name: string})
  // [name name]
  | I_selected({members: list((string, string))})
  // *
  | I_all;

// Shows a pattern like it looks in the code, e.g. [a b & rest]
let rec pattern_to_code =
  fun
  | P_wildcard => "_"
  | P_named_value({ name }) => name

  | P_literal({ value: { kind: String({ value }) } }) =>
    Printf.sprintf("\"%s\"", value)
  | P_literal({ value: { kind: Number({ value }) } }) =>
    Printf.sprintf("%.15g", value)
  | P_literal({ value: { kind: Boolean({ value }) } }) =>
    string_of_bool(value)
  | P_literal({ value: { kind: Unit } }) => "nil"

  | P_let_binding({ name, pattern }) =>
    Printf.sprintf("(let %s %s)", name, pattern_to_code(pattern))

  | P_where({ pattern, _ }) =>
    Printf.sprintf("(where %s ...)", pattern_to_code(pattern))

  // [] and [head & tail]
  | (P_literal(_) | P_head_tail(_)) as list =>
    Printf.sprintf("[%s]", String.concat(" ", list_pattern_to_code(list)))

and list_pattern_to_code =
  fun
  | P_literal({ value: { kind: List_literal(_) } }) => []
  | P_head_tail({ head, tail }) => [
      pattern_to_code(head),
      ...list_pattern_to_code(tail),
    ]
  | rest => ["&", pattern_to_code(rest)];
