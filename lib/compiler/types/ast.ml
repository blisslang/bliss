type node =
  (* Program structure *)
  | Program of { body : node list }
  | Do_block of { body : node list }
  (* Functions *)
  | Lambda of { params : string list; body : node list }
  | Func_call of { callee : node; args : node list }
  (* Bindings *)
  | Let_binding of { name : string; value : node }
  (* Control flow *)
  | If_cond of { pred : node; then_ : node; else_ : node option }
  (* Variables *)
  | Variable of { name : string }
  (* Data structures *)
  | List_literal of { value : node list }
  (* Primitive values *)
  | String of { value : string }
  | Number of { value : float }
  | Boolean of { value : bool }
  | Unit
[@@deriving bliss_pretty]
