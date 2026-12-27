// A place in the code, start and stop are positions in the file
type location = {
  file: string,
  start: int,
  stop: int,
};

let show_location = ({ start, stop, _ }) =>
  Printf.sprintf("%d-%d", start, stop);

// Used by [@deriving bliss_pretty] in the types that have a location
let doc_location = loc => Bliss_pretty_runtime.Atom(show_location(loc));

// Where we are right now, so we know where something went wrong
let current = ref(None);

// The prelude has no file, so errors in there point at the code that called it
let set = loc =>
  if (loc.file != "") {
    current := Some(loc);
  };

// Runs something, and then goes back to where we were
let keep = func => {
  let previous = current^;
  let result = func();

  current := previous;

  result;
};
