open Aoc26.Parsers

(** Module afin d'avoir une égalité custom sur les couleurs *)
module Colors = struct
  type t = Red | Orange | Yellow | Green | Blue | Violet | WildCard

  (* inutile au final *)
  let _equal c1 c2 = if c1 = WildCard || c2 = WildCard then true else c1 = c2

  (** true si une séquence de couleurs contient uniquement une seule couleur (en
      prenant en compte les wildcards) *)
  let is_monochrome l =
    Seq.filter (function WildCard -> false | _ -> true) l |> fun seq ->
    match Seq.uncons seq with
    | Some (h, t) -> Seq.for_all (fun x -> x = h) t
    | None -> true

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

(** Renvoie n séquences, la n-ième séquence s_n contient tous les (i mod n)
    éléments de la séquence d'origine. *)
let partition_mod n seq =
  if n <= 0 then invalid_arg "partition_mod";
  Seq.init n (fun k ->
      let rec filter i seq () =
        match seq () with
        | Seq.Nil -> Seq.Nil
        | Seq.Cons (x, tail) ->
            if i mod n = k then Seq.Cons (x, filter (i + 1) tail)
            else filter (i + 1) tail ()
      in
      filter 0 seq)

(** Teste si la liste de couleurs en paramètre est k périodique *)
let k_periodicity k l =
  let classes = partition_mod k l in
  Seq.for_all Colors.is_monochrome classes

(** Renvoie la longueur de la plus petite période d'un barcode *)
let periodicity (barcode : Colors.t Seq.t) =
  (* let l = List.of_seq barcode in *)
  let all_tests =
    (* Décalage d'indice car on doit commencer à k = 1 *)
    Seq.init (Seq.length barcode) (fun k -> k_periodicity (k + 1) barcode)
  in
  1 + (Option.get @@ Seq.find_index (fun x -> x) all_tests)

let barcodes = run_on_argv1 p

let () =
  Printf.printf "solution part1 = %d\n"
    (Seq.map periodicity barcodes |> Seq.fold_left ( + ) 0)

let () =
  Printf.printf "solution part2 = %d\n" @@ periodicity (Seq.concat barcodes)
