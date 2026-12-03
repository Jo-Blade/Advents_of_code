open Aoc26.Parsers

type grid_content = Ground | Tree

(** Donne la liste de tous les couples possibles de 2 éléments d'une liste *)
let rec all_couples = function
  | h :: t -> List.map (fun x -> (h, x)) t @ all_couples t
  | [] -> []

(** La double liste des positions correspondant à un arbre *)
let trees ~grid (n, m) =
  List.init n (fun i ->
      List.filter (fun x -> grid x = Tree) @@ List.init m (fun j -> (i, j)))

type square = (int * int) * (int * int)
(** Un carré est identifié de facon unique par les positions des 2 coins du haut
*)

(** Teste si les 2 points passés en paramètre sont les 2 coins suppérieurs d'un
    carré *)
let is_square ~grid (((x0, y0), (x1, y1)) : square) =
  if x0 != x1 || y1 <= y0 then failwith "invalid argument"
  else
    let len = y1 - y0 in
    grid (x0 + len, y0) = Tree && grid (x1 + len, y1) = Tree

let (n, m), grid =
  run_on_argv1
  @@ grid_fun ~oob:Ground (function
    | '.' -> Some Ground
    | '#' -> Some Tree
    | _ -> None)

let () =
  let squares =
    List.filter (is_square ~grid)
    @@ List.concat_map all_couples (trees ~grid (n, m))
  in
  Printf.printf "solution part1 = %d\n" @@ List.length squares
