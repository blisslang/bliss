open Containers;
open Vm;

let code = {|
push 5
store msg
pop
load msg
intrinsic @print 1
|};

let () = {
  print_endline("\nPARSING INSTRUCTIONS...");
  let ops = Parser.parse(code);

  print_endline("\nOPERATIONS:");
  List.iter(op => print_endline(Op.show_op(op)), ops);

  print_endline("\nEXECUTING INSTRUCTIONS...");
  let stack = Executor.execute(ops);

  print_endline("\nSTACK AFTER EXECUTING:");
  List.iter(value => Printf.printf("%s\n", Value.show_value(value)), stack);
};
