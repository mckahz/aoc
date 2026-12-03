let
  lib = import <nixpkgs/lib>;
in
rec {
  inherit (lib) strings lists trivial;
  inherit (trivial) mod;

  parse =
    x:
    x
    |> builtins.readFile
    |> strings.split "\n"
    |> lists.filter (x: !lib.isList x && x != "")
    |> lists.map (tiles: tiles |> strings.stringToCharacters |> map toInt);

  toInt =
    c:
    {
      "r" = 0;
      "o" = 1;
      "y" = 2;
      "g" = 3;
      "b" = 4;
      "v" = 5;
    }
    .${c};

  traverse =
    init: xs:
    xs
    |>
      lists.foldl
        (
          acc: next:
          let
            distance =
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
        )
        {
          current = init;
          distance = 0;
        }
    |> (acc: acc.distance);

  part1 = x: parse x |> lists.take 4 |> map (traverse (toInt "r"));

  sub1mod6 = n: mod (n + 6 - 1) 6;

  part2 =
    x:
    parse x
    |> lists.takeEnd 4
    |> map (
      sequence:
      sequence
      |> map sub1mod6
      |> lists.sort (p: q: p > q)
      |> traverse (sub1mod6 (toInt "r"))
    );
}
