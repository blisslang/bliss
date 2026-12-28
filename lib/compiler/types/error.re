// Something is wrong in the bliss code, at this place
exception Bliss_error(Location.location, string);

let fail = (loc, message) => raise(Bliss_error(loc, message));
