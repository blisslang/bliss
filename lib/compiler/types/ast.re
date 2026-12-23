[@deriving bliss_pretty]
type node =
  // Program structure
  | Program({body: list(node)})
  | Module_def({
      name: string,
      body: list(node),
    })
  | Do_block({body: list(node)})
  // Functions
  | Lambda({
      params: list(string),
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
      name: string,
      value: node,
    })
  // Control flow
  | If_cond({
      pred: node,
      then_: node,
      else_: option(node),
    })
  // Variables
  | Variable({name: string})
  // Data structures
  | List_literal({value: list(node)})
  // Primitive values
  | String({value: string})
  | Number({value: float})
  | Boolean({value: bool})
  | Unit;
