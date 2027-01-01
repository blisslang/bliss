open Containers;
open Vm;

// In bliss:
// (let width 4)
// (let height 3)
// (let area (@* width height))
// (@println (@show area))
// (let smaller (@- area 2))
// (@println (@show (@+ area (@* smaller 2))))
// (@println (let msg "all done!"))
// Compiled into:
let code = {|
file test.bliss

loc 11 12
push 4
loc 0 13
store width
pop

loc 26 27
push 3
loc 14 28
store height
pop

loc 43 48
load width
loc 49 55
load height
loc 39 56
intrinsic @* 2
loc 29 57
store area
pop

loc 75 79
load area
loc 68 80
intrinsic @show 1
loc 58 81
intrinsic @println 1
pop

loc 99 103
load area
loc 104 105
push 2
loc 95 106
intrinsic @- 2
loc 82 107
store smaller
pop

loc 129 133
load area
loc 138 145
load smaller
loc 146 147
push 2
loc 134 148
intrinsic @* 2
loc 125 149
intrinsic @+ 2
loc 118 150
intrinsic @show 1
loc 108 151
intrinsic @println 1
pop

loc 171 182
push "all done!"
loc 162 183
store msg
loc 152 184
intrinsic @println 1
|};

let () = {
  prerr_endline("\nPARSING INSTRUCTIONS...");
  let ops = Parser.parse(code);

  prerr_endline("\nOPERATIONS:");
  List.iter(op => prerr_endline(Op.show_op(op)), ops);

  prerr_endline("\nEXECUTING INSTRUCTIONS...");
  let stack = Executor.execute(ops);

  prerr_endline("\nSTACK AFTER EXECUTING:");
  List.iter(
    value => Printf.eprintf("%s\n", Value.show_value(value)),
    stack,
  );

  prerr_newline();
};
