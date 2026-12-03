open Aoc26.Parsers

let p = repeat @@ (uint +<- ws)

module IntMap = Map.Make (Int)

(** Incrémenter la key x du map m *)
let incrkey m x =
  let open IntMap in
  add x Option.(value ~default:0 @@ map (fun x -> x + 1) (find_opt x m)) m

(** Calculer le nombre d'occurrences de chaque nombre *)
let listfreqs =
  Seq.fold_left incrkey IntMap.empty @@ run_on_argv1 p |> IntMap.to_list

(** Multiplier les 3 premiers éléments de la liste *)
let compute n = function
  | (k1, _) :: (k2, _) :: (k3, _) :: _ ->
      Printf.printf "solution %s = %d\n" n (k1 * k2 * k3)
  | _ -> failwith "pas assez d'élements"

(** Multiplier les 3 nombres les plus fréquents *)
let () =
  compute "part1" @@ List.sort (fun (_, a) (_, b) -> -Int.compare a b) listfreqs

(** Multiplier les 3 nombres les moins fréquents *)
let () =
  compute "part2" @@ List.sort (fun (_, a) (_, b) -> Int.compare a b) listfreqs
