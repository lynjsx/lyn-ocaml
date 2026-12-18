let on sep s =
  let n = String.length sep in
  let rec go from acc =
    match Lexer.find s from sep with
    | Some i -> go (i + n) (String.sub s from (i - from) :: acc)
    | None -> List.rev (String.sub s from (String.length s - from) :: acc)
  in
  go 0 []
