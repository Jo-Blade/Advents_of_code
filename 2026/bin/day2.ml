open Aoc26.Parsers

(* On mappe les couleurs vers les nombres de la base 6 *)
let map_colors = function
  | 'r' -> Some 0
  | 'o' -> Some 1
  | 'y' -> Some 2
  | 'g' -> Some 3
  | 'b' -> Some 4
  | 'v' -> Some 5
  | _ -> None

let p = repeat @@ map_next map_colors

(** Calcul de l'avancement dans de x à y dans une base n *)
let av_n n x y = if y <= x then n - (x - y) else y - x

let av6 = av_n 6

(** Obtiens la liste des couples (n_i,n_i+1) *)
let rec moves = function
  | [ _ ] | [] -> []
  | a :: b :: t -> (a, b) :: moves (b :: t)

let l_moves = moves @@ (0 :: List.of_seq (run_on_argv1 p))

let () =
  List.map (fun (a, b) -> av6 a b) l_moves
  |> List.fold_left ( + ) 0
  |> Printf.printf "solution part1 = %d\n"
