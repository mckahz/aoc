let
  lib = import <nixpkgs/lib>;
in
rec {
  inherit (lib) lists strings;

  parse =
    x:
    x
    |> builtins.readFile
    |> strings.splitString "\n\n"
    |> map (
      line:
      line
      |> strings.splitString "\n"
      |> lists.imap0 (
        row: line:
        line
        |> strings.stringToCharacters
        |> lists.imap0 (
          col: c:
          if c == "#" then
            {
              row = row;
              col = col;
            }
          else
            null
        )
      )
      |> lists.concatLists
      |> builtins.filter (x: x != null)
    );

  countSquares =
    detection: corners:
    corners |> map (a: corners |> lists.count (detection corners a)) |> lists.foldl builtins.add 0;

  makeAxisAlignedSquare =
    corners: tl: tr:
    let
      isEast = tl.col < tr.col && tl.row == tr.row;
      dist = tr.col - tl.col;
      brExists =
        corners
        |> lists.elem {
          row = tr.row + dist;
          col = tr.col;
        };
      blExists =
        corners
        |> lists.elem {
          row = tl.row + dist;
          col = tl.col;
        };
    in
    isEast && brExists && blExists;

  part1 = x: parse x |> map (countSquares makeAxisAlignedSquare);

  makeSquare =
    corners: a: b:
    let
      dx = b.col - a.col;
      dy = b.row - a.row;
      cExists =
        corners
        |> lists.elem {
          row = a.row - dx;
          col = a.col + dy;
        };
      dExists =
        corners
        |> lists.elem {
          row = b.row - dx;
          col = b.col + dy;
        };
    in
    dx > 0 && dy >= 0 && cExists && dExists;

  part2 = x: parse x |> map (countSquares makeSquare);
}
