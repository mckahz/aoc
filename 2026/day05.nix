let
  lib = import <nixpkgs/lib>;
in
rec {
  inherit (lib)
    lists
    strings
    attrsets
    trivial
    ;

  parse =
    x:
    x
    |> builtins.readFile
    |> strings.trim
    |> strings.splitString " "
    |> map (inst: inst |> strings.removePrefix "[" |> strings.removeSuffix "]");

  octal = x: octal' x |> strings.toIntBase10;

  octal' =
    x:
    if x == 0 then
      "0"
    else
      let
        digit = trivial.mod x 8;
      in
      octal' (x / 8) + toString digit;

  simulate =
    init: insts:
    insts
    |> lists.foldl (
      timer: inst:
      let
        int =
          inst
          |> strings.removePrefix "/"
          |> strings.removePrefix "*"
          |> strings.toIntBase10;
        from = inst |> strings.splitString "->" |> lists.head;
        to = inst |> strings.splitString "->" |> lists.last;
        new =
          if inst == "noop" then
            timer
          else if inst == "bksp" then
            timer / 10
          else if inst == "oct" then
            octal timer
          else if inst |> strings.hasPrefix "/" then
            timer / int
          else if inst |> strings.hasPrefix "*" then
            timer * int
          else if inst |> strings.hasInfix "->" then
            timer
            |> toString
            |> strings.stringToCharacters
            |> map (c: if c == from then to else c)
            |> strings.concatStrings
            |> strings.toIntBase10
          else
            timer * 10 + int;
      in
      if new >= 10000 then timer else new
    ) init;

  part1 =
    x:
    let
      insts = parse x;
    in
    lists.crossLists
      (i: j: k: [
        i
        j
        k
      ])
      [
        insts
        insts
        insts
      ]
    |> map (x: simulate 0 x)
    |> lists.unique
    |> lists.foldl builtins.add 0;

  possible = insts: possible' insts [ ] [ 0 ];

  possible' =
    insts: checked: unchecked:
    let
      newUnchecked =
        unchecked
        |> lists.concatMap (p: insts |> map (i: simulate p [ i ]))
        |> lists.unique
        |> lists.subtractLists checked
        |> lists.subtractLists unchecked;
      newChecked =
        [
          checked
          unchecked
        ]
        |> lists.flatten
        |> lists.unique;
    in
    if builtins.trace (builtins.length checked) newUnchecked == [ ] then
      newChecked
    else
      possible' insts newChecked newUnchecked;

  part2 = x: possible (parse x) |> lists.foldl' builtins.add 0;
}
