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

    smallestSequence = barcode: smallestSequence' barcode 1;

    smallestSequence' = barcode: smallest:
      let inst = barcode |> lists.take smallest;
          rest = barcode |> lists.drop smallest;
          works =
            inst
            |> lists.imap0 (i: c: {i=i;c=c;})
            |> lists.all (p:
              let others =
                    rest
                    |> lists.ifilter0 (i: _: trivial.mod i (builtins.length inst) == p.i)
                    |> lists.unique
                    |> lists.remove "?";
              in
              others == [] || (builtins.length others == 1 && (p.c == "?" || builtins.elem p.c others))
            );
      in
      if smallest == builtins.length barcode || works then
        smallest
      else
        smallestSequence' barcode (smallest + 1)
    ;

  part1 =
    x:
    parse x
    |> map smallestSequence
    |> lists.foldl builtins.add 0;

  part2 =
    x:
    parse x
    |> lists.flatten
    |> smallestSequence;
}
