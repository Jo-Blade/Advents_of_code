open Aoc26.Parsers

(** Module afin d'avoir une égalité custom sur les couleurs *)
module Colors = struct
  type t = Red | Orange | Yellow | Green | Blue | Violet | WildCard

  (* inutile au final *)
  let _equal c1 c2 = if c1 = WildCard || c2 = WildCard then true else c1 = c2

  (** true si une liste de couleurs contient uniquement une seule couleur (en
      prenant en compte les wildcards) *)
  let rec is_monochrome = function
    | [] | [ _ ] -> true
    | WildCard :: t -> is_monochrome t
    | c1 :: WildCard :: t -> is_monochrome (c1 :: t)
    | c1 :: c2 :: t -> c1 = c2 && is_monochrome (c2 :: t)

  let of_char = function
    | 'r' -> Some Red
    | 'o' -> Some Orange
    | 'y' -> Some Yellow
    | 'g' -> Some Green
    | 'b' -> Some Blue
    | 'v' -> Some Violet
    | '?' -> Some WildCard
    | _ -> None
end

let p = repeat @@ (repeat (map_next Colors.of_char) +<- char '\n')

(** Renvoie n listes, la n-ième liste l_n contient tous les (i mod n) éléments
    de la liste d'origine *)
let partition_mod n l =
  let arr = Array.make n [] in
  List.iteri
    (fun i x ->
      let k = i mod n in
      arr.(k) <- x :: arr.(k))
    l;
  List.init n (fun i -> List.rev arr.(i))

(** Teste si la liste de couleurs en paramètre est k périodique *)
let k_periodicity k l =
  let classes = partition_mod k l in
  List.fold_left ( && ) true @@ List.map Colors.is_monochrome classes

(** Astuce trouvée sur internet: Si seq est périodique, alors son suffixe est
    aussi un préfixe. Donc on peut calculer la longueur de cette période à
    partir du résultat du LPS de l'algorithme de recherche KMP *)
let periodicity (barcode : Colors.t Seq.t) =
  let l = List.of_seq barcode in
  let all_tests =
    (* Décalage d'indice car on doit commencer à k = 1 *)
    Seq.init (List.length l) (fun k -> k_periodicity (k + 1) l)
  in
  1 + (Option.get @@ Seq.find_index (fun x -> x) all_tests)

let barcodes = run_on_argv1 p

let () =
  Printf.printf "solution part1 = %d\n"
    (Seq.map periodicity barcodes |> Seq.fold_left ( + ) 0)

let () =
  Printf.printf "solution part2 = %d\n" @@ periodicity (Seq.concat barcodes)
