[@deriving bliss_pretty]
type op = {
  op_kind,
  op_loc: Location.location,
}

and op_kind =
  // Values
  | Push({value: Value.value})
  | Load({name: string})
  | Store({name: string})
  | Pop
  | Intrinsic({
      name: string,
      args: int,
    });
