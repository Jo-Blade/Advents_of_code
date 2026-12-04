open Aoc26.Parsers

(** Module afin d'avoir une égalité custom sur les couleurs *)
module Colors = struct
  type t = Red | Orange | Yellow | Green | Blue | Violet | WildCard

  let equal c1 c2 = if c1 = WildCard || c2 = WildCard then true else c1 = c2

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

module KMPColors = Aoc26.Kmp.Make (Colors)
(** Pouvoir calculer le "longest prefix which is also a suffix" sur des suites
    de couleurs *)

(** Astuce trouvée sur internet: Si seq est périodique, alors son suffixe est
    aussi un préfixe. Donc on peut calculer la longueur de cette période à
    partir du résultat du LPS de l'algorithme de recherche KMP *)
let periodicity (seq : Colors.t Seq.t) =
  let arr = Iarray.of_seq seq in
  let n = Iarray.length arr in
  let lps =
    List.fold_left max 0 @@ List.init n (KMPColors.lps n (Iarray.get arr))
  in
  n - lps

let () =
  Seq.map periodicity (run_on_argv1 p) |> Seq.iter (Printf.printf "debug: %d\n")

let () =
  Printf.printf "solution part1 = %d\n"
    (Seq.map periodicity (run_on_argv1 p) |> Seq.fold_left ( + ) 0)
