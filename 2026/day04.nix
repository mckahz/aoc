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
    |> strings.splitString "\n"
    |> lists.dropEnd 1
    |> map strings.stringToCharacters;

  pow = x: n: lists.replicate n x |> lists.foldl builtins.mul 1;

  execute = barcode: inst:
  if trivial.mod (builtins.length barcode) (builtins.length inst) == 0 then
    inst |> lists.replicate (builtins.length barcode / builtins.length inst) |> lists.flatten
  else
    inst
    |> lists.replicate (builtins.length barcode / builtins.length inst + 1)
    |> lists.flatten
    |> lists.take (builtins.length barcode);

  rle =
    xs:
    xs
    |> lists.imap1 (len: c: lists.take len xs)
    |> lists.findFirst ( inst: execute xs inst == xs ) null;

  couldMatch = barcode: inst:
    let simulation = execute barcode inst;
    in
    lists.zipListsWith (original: tentative: original == "?" || original == tentative) barcode simulation
    |> lists.all (x: x)
  ;

  smallestSequence = barcode:
        let
          colors = barcode |> lists.unique |> lists.remove "?";
        in
        if colors == [ ] then "?" else smallestSequence' barcode barcode colors |> strings.concatStrings
       ;

  smallestSequence' =
    barcode: min: colors:
    let
      unknown = lists.findFirstIndex (c: c == "?") null barcode;
    in
    if unknown == null then
      let
        code = rle barcode;
      in
      if builtins.length code <= builtins.length min then code else min
    else
      colors
      |> lists.foldl (
        acc: color:
        let
          inst = [(barcode |> lists.take unknown) [ color ]] |> lists.flatten;
          test = lists.replaceElemAt barcode unknown color;
        in
        if couldMatch test inst then
          smallestSequence' test acc colors
        else
          builtins.trace [ test inst ] acc
      ) min;

  part1 =
    x:
    parse x
    |> map smallestSequence
    |> map builtins.stringLength
    |> lists.foldl builtins.add 0;

  part2 =
    x:
    parse x
    |> strings.concatStrings
    |> smallestSequence;
}
