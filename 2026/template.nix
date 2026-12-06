let lib = import <nixpkgs/lib>;
in
rec {
  inherit (lib)
    lists
    strings
    attrsets
    trivial
    ;

  parse = x: x
    |> builtins.readFile
  ;

  part1 = x: x;

  part2 = x: x;
}
