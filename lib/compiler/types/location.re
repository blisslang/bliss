// A place in the code, start and stop are positions in the file
type location = {
  file: string,
  start: int,
  stop: int,
};

let show_location = ({ start, stop, _ }) =>
  Printf.sprintf("%d-%d", start, stop);
