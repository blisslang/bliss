[@deriving bliss_pretty]
type op =
  // Values
  | Push({value: Value.value})
  | Load({name: string})
  | Store({name: string})
  | Pop
  // // Moving, to a label
  // | Jump({label: string})
  // | Jump_if_false({label: string})
  // | Label({name: string})
  // // Functions
  // | Function({
  //     label: string,
  //     params: list(string),
  //   })
  // | Call({num_args: int})
  // | Return
  | Intrinsic({
      name: string,
      num_args: int,
    });
