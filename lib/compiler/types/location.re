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

// From the start of the first one to the end of the last one
let span = locs => {
  let first = List.hd(locs);
  let last = List.hd(List.rev(locs));

  {
    ...first,
    stop: last.stop,
  };
};
