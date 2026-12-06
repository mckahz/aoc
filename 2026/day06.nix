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
    |> strings.splitString "\n"
    |> lists.concatMap (
      line:
      let
        split = line |> strings.split "-";
        init = split |> lists.head;
        others = split |> lists.last |> strings.splitString ",";
        inverse =
          others
          |> map (other: {
            name = other;
            value = [ init ];
          });
      in
      inverse
      ++ [
        {
          name = init;
          value = others;
        }
      ]
    )
    |> lists.groupBy (n: n.name)
    |> builtins.mapAttrs (n: others: others |> map ({ value, ... }: value) |> lists.concatLists);

  refine =
    graph:
    let
      vs = graph |> attrsets.filterAttrs (_: os: builtins.length os == 4) |> builtins.attrNames;
      g' =
        graph
        |> attrsets.filterAttrs (name: _: builtins.elem name vs)
        |> attrsets.mapAttrs (_: os: os |> lists.filter (o: builtins.elem o vs));
    in
    if vs == [ ] then graph |> builtins.attrNames |> lists.head else refine g';

  part1 = x: x |> parse |> refine;

  border =
    graph: path:
    let
      current = path |> lists.last;
      nexts =
        graph.${current} |> lists.filter (v: builtins.length graph.${v} < 4) |> lists.subtractLists path;
      next = lists.head nexts;
    in
    if nexts == [ ] then
      path
    else if builtins.length graph.${next} == 2 then
      path ++ [ next ]
    else
      border graph (path ++ [ next ]);

  buildMatrix =
    graph:
    let
      corners = graph |> attrsets.filterAttrs (_: others: builtins.length others == 2);
      origin = corners |> builtins.attrNames |> lists.head;
      tr = border graph [ origin ];
    in
    buildMatrix' [ tr ] graph;

  buildMatrix' =
    matrix: graph:
    let
      next =
        matrix
        |> lists.last
        |> map (
          node:
          graph.${node}
          |> lists.findFirst (other: !(lists.any (row: lists.any (cell: cell == other) row) matrix)) null
        );
    in
    if lists.all (c: c == null) next then matrix else buildMatrix' (matrix ++ [ next ]) graph;

  asCells =
    matrix:
    lists.imap0 (
      i: row:
      lists.imap0 (j: c: {
        name = c;
        value = vec j i;
      }) row
    ) matrix
    |> lists.concatLists
    |> builtins.listToAttrs;

  vec = x: y: {
    x = x;
    y = y;
  };

  diff = v: u: {
    x = v.x - u.x;
    y = v.y - u.y;
  };

  add = v: u: {
    x = v.x + u.x;
    y = v.y + u.y;
  };

  basis = b1: b2: {
    a = b1.x;
    b = b2.x;
    c = b1.y;
    d = b2.y;
  };

  inverse =
    m:
    let
      s = 1.0 / (m.a * m.d - m.b * m.c);
    in
    {
      a = s * m.d;
      b = s * -m.b;
      c = s * -m.c;
      d = s * m.a;
    };

  transform = m: v: {
    x = m.a * v.x + m.b * v.y;
    y = m.c * v.x + m.d * v.y;
  };

  part2Using =
    ps: qs: find:
    let
      b1 = basis (diff ps."2" ps."1") (diff ps."3" ps."1");
      b2 = basis (diff qs."2" qs."1") (diff qs."3" qs."1");

      find' =
        diff ps.${find} ps."1"
        |> transform (inverse b1)
        |> transform b2
        |> add qs."1";
    in
    "${toString <| trivial.floor find'.x},${toString <| trivial.floor find'.y}";

  part2 =
    x:
    let
      graph = parse x;
      ps =
        x
        |> parse
        |> buildMatrix
        |> asCells
        |> attrsets.filterAttrs (
          v: _:
          builtins.elem v [
            "1"
            "2"
            "3"
            "7"
            "2026"
          ]
        );

    in
    if builtins.length (builtins.attrNames graph) == 9 then
      part2Using ps {
        "1" = vec 11 20;
        "2" = vec 10 22;
        "3" = vec 12 20;
      } "7"
    else
      part2Using ps {
        "1" = vec 47 30;
        "2" = vec 29 59;
        "3" = vec 56 35;
      } "2026";
}
