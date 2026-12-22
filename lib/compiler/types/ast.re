/* Program structure */
/* Functions */
/* Bindings */
/* Control flow */
/* Variables */
/* Data structures */
/* Primitive values */
[@deriving bliss_pretty]
type node =
  | Program({body: list(node)})
  | Do_block({body: list(node)})
  | Lambda({
      params: list(string),
      body: list(node),
    })
  | Func_call({
      callee: node,
      args: list(node),
    })
  | Let_binding({
      name: string,
      value: node,
    })
  | If_cond({
      pred: node,
      then_: node,
      else_: option(node),
    })
  | Variable({name: string})
  | List_literal({value: list(node)})
  | String({value: string})
  | Number({value: float})
  | Boolean({value: bool})
  | Unit;
