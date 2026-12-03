let
  lib = import <nixpkgs/lib>;
in
rec {
  inherit (lib) strings lists attrsets;

  parse =
    x:
    x
    |> builtins.readFile
    |> strings.splitString "\n"
    |> lists.dropEnd 1;

  occurrences =
    xs:
    xs
    |> lists.groupBy (n: n)
    |> attrsets.mapAttrs (_: xs: builtins.length xs)
    |> attrsets.attrsToList
    |> lists.sortOn (x: x.value);

  part1 =
    x:
    parse x
    |> occurrences
    |> lists.takeEnd 3
    |> map (x: strings.toInt x.name)
    |> lists.foldl builtins.mul 1;

  part2 =
    x:
    parse x
    |> occurrences
    |> lists.take 3
    |> map (x: strings.toInt x.name)
    |> lists.foldl builtins.mul 1;
}
