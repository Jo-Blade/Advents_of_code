open Aoc26.Parsers

type grid_content = Ground | Tree

(** Donne la liste de tous les couples possibles de 2 éléments d'une liste *)
let rec all_couples = function
  | h :: t -> List.map (fun x -> (h, x)) t @ all_couples t
  | [] -> []

(** Pour la partie 2, la liste de tous les couples (p1, p2) tel que p2 est en
    bas à droite de p1 *)
let rec all_couples2 = function
  | [] -> []
  | ((x, y) as h) :: t ->
      List.map
        (fun x -> (h, x))
        (List.filter (fun (x1, y1) -> x <= x1 && y < y1) t)
      @ all_couples2 t

(** La double liste des positions correspondant à un arbre *)
let trees ~grid (n, m) =
  List.init n (fun i ->
      List.filter (fun x -> grid x = Tree) @@ List.init m (fun j -> (i, j)))

type square = (int * int) * (int * int)
(** Un carré est identifié de facon unique par les positions des 2 coins du haut
*)

(** Teste si les 2 points passés en paramètre sont les 2 coins suppérieurs
    gauche/droit d'un carré *)
let is_square ~grid (((x0, y0), (x1, y1)) : square) =
  if x1 < x0 || y1 <= y0 then failwith "invalid argument"
  else
    let dx = x1 - x0 and dy = y1 - y0 in
    grid (x0 - dy, y0 + dx) = Tree && grid (x1 - dy, y1 + dx) = Tree

let (n, m), grid =
  run_on_argv1
  @@ grid_fun ~oob:Ground (function
    | '.' -> Some Ground
    | '#' -> Some Tree
    | _ -> None)

let compute ~grid s may_squares =
  Printf.printf "solution %s = %d\n" s
  @@ List.length (List.filter (is_square ~grid) may_squares)

let () =
  compute ~grid "part1" @@ List.concat_map all_couples (trees ~grid (n, m))

let () =
  compute ~grid "part2" @@ all_couples2 (List.concat (trees ~grid (n, m)))
