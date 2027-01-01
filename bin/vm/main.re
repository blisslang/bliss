open Containers;
open Vm;

let code = {|
file test.bliss
loc 9 10
push "Hello, world!"
loc 0 11
store msg
pop
loc 20 23
load msg
loc 12 24
intrinsic @print 1
|};

let () = {
  print_endline("\nPARSING INSTRUCTIONS...");
  let ops = Parser.parse(code);

  print_endline("\nOPERATIONS:");
  List.iter(op => print_endline(Op.show_op(op)), ops);
  // print_endline("\nEXECUTING INSTRUCTIONS...");
  // let stack = Executor.execute(ops);
  //
  // print_endline("\nSTACK AFTER EXECUTING:");
  // List.iter(value => Printf.printf("%s\n", Value.show_value(value)), stack);
};
