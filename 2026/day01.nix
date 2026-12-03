let lib = import <nixpkgs/lib>;
in
rec {
  parse = x:
    x
    |> builtins.readFile
    |> lib.strings.splitString "\n"
    |> lib.lists.dropEnd 1;

  occurrences = xs:
    xs
    |> lib.lists.groupBy (n: n)
    |> lib.mapAttrs (_: xs: builtins.length xs)
    |> lib.attrsets.attrsToList
    |> lib.lists.sortOn (x: x.value)
    ;

  part1 = x: parse x
    |> occurrences
    |> lib.lists.takeEnd 3
    |> map (x: lib.strings.toInt x.name)
    |> lib.lists.foldl builtins.mul 1
  ;

  part2 = x: parse x
    |> occurrences
    |> lib.lists.take 3
    |> map (x: lib.strings.toInt x.name)
    |> lib.lists.foldl builtins.mul 1
  ;
}
