open Containers;

// How many letters that are different, but swapped letters only count as one, e.g. lenght and length
let get_distance = (name, other) => {
  let sort_letters = text => String.to_list(text) |> List.sort(Char.compare);

  if (String.equal(name, other)) {
    0;
  } else if (List.equal(Char.equal, sort_letters(name), sort_letters(other))) {
    1;
  } else {
    String.edit_distance(name, other);
  };
};

// Lower is more similar, also compares without the module since its easy to forget, e.g. map -> list/map
let get_score = (name, other) =>
  Stdlib.min(
    (get_distance(name, other), 0),
    (get_distance(name, Filename.basename(other)), 1),
  );

// Finds the most similar existing names to the one that doesnt exist, within the realms of a type
let find_similar = (name, names) => {
  let scores = List.map(other => (get_score(name, other), other), names);

  // At most a third of the letters can be wrong
  let limit = (String.length(name) / 3, 1);

  let best =
    List.fold_left(
      (best, (score, _)) => Stdlib.min(best, score),
      limit,
      scores,
    );

  scores
  |> List.filter(((score, _)) => Stdlib.(==)(score, best))
  |> List.map(snd)
  |> List.sort_uniq(~cmp=String.compare);
};
