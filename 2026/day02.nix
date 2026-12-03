let lib = import <nixpkgs/lib>;
in
rec {
  parse = x: x
  |> builtins.readFile
  |> lib.strings.split "\n"
  |> lib.lists.filter (x: !lib.isList x && x != "")
  |> lib.lists.map (tiles:
    tiles
    |> lib.strings.stringToCharacters
    |> map toInt
  )
  ;

  toInt = c:
    {
      "r" = 0;
      "o" = 1;
      "y" = 2;
      "g" = 3;
      "b" = 4;
      "v" = 5;
    }.${c};

  traverse = init: xs: xs
  |> lib.lists.foldl (acc: next:
    let distance =
      if acc.current == next then
        6
      else if acc.current < next then
        next - acc.current
      else
        6 + next - acc.current;
      in
    {
      distance = acc.distance + distance;
      current = next;
    }
    ) {current= init; distance = 0;}
  |> (acc: acc.distance);

  part1 = x: parse x
    |> lib.lists.take 4
    |> map (traverse (toInt "r"))
  ;

  sub1mod6 = n: lib.trivial.mod (n + 6 - 1) 6;

  part2 = x: parse x
    |> lib.lists.takeEnd 4
    |> map (sequence:
      sequence
      |> map sub1mod6
      |> lib.lists.sort (p: q: p > q)
      |> traverse (sub1mod6 (toInt "r"))
    )
  ;
}
