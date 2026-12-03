let lib = import <nixpkgs/lib>;
in
rec {
  parse = x: x
    |> builtins.readFile
    |> lib.strings.splitString "\n\n"
    |> lib.takeEnd 1
    |> map (line: line
      |> lib.strings.splitString "\n"
      |> lib.lists.imap0 (row: line:
        line
        |> lib.strings.stringToCharacters
        |> lib.lists.imap0 (col: c:
           if c == "#" then
             { row = row; col = col; }
           else
             null
         )
      )
      |> lib.lists.concatLists
      |> builtins.filter (x: x != null)
    )
  ;

  part1 = x: parse x
    |> map (corners:
    corners
    |> map (tl:
      corners
      |> lib.lists.count (tr:
        let isEast = tl.col < tr.col && tl.row == tr.row;
            dist = tr.col - tl.col;
            brExists = corners |> lib.lists.elem { row = tr.row + dist; col = tr.col; };
            blExists = corners |> lib.lists.elem { row = tl.row + dist; col = tl.col; };
        in isEast && brExists && blExists
      )
    )
    |> lib.lists.foldl builtins.add 0
    )
  ;

  part2 = x: parse x
    |> map (corners: corners
      |> map (tl:
        corners
        |> lib.lists.count (tr:
          let
              dx = tr.col - tl.col;
              dy = tr.row - tl.row;
              blExists = corners |> lib.lists.elem { row = tl.row - dx; col = tl.col + dy; };
              brExists = corners |> lib.lists.elem { row = tr.row - dx; col = tr.col + dy; };
          in dx > 0 && dy >= 0 && brExists && blExists
        )
      )
      |> lib.lists.foldl builtins.add 0
    )
    ;
}
