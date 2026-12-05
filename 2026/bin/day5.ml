module Parsing = struct
  open Aoc26.Parsers

  type btn =
    | Digit of int
    | Mult of int
    | Div of int
    | Repl of int * int
    | Oct
    | Bksp

  let p_btn p = char '[' +-> p +<- char ']'
  let p_digit = p_btn @@ uint |> map (fun n -> Digit n)
  let p_mult = p_btn @@ map (fun n -> Mult n) @@ (char '*' +-> uint)
  let p_div = p_btn @@ map (fun n -> Div n) @@ (char '/' +-> uint)

  let p_repl =
    p_btn @@ combine2 (fun n1 n2 -> Repl (n1, n2)) (uint +<- str "->") uint

  let p_oct = p_btn @@ map (fun _ -> Oct) @@ str "oct"
  let p_bksp = p_btn @@ map (fun _ -> Bksp) @@ str "bksp"

  let p =
    sep_by (char ' ')
    @@ (p_digit +|| p_mult +|| p_div +|| p_repl +|| p_oct +|| p_bksp)
end

(** Donne l'écriture du nombre n écrit en base b dans la base b' *)
let rec to_base b b' n =
  if n = 0 then 0 else (to_base b b' (n / b') * b) + (n mod b')

(** Remplace tous les digits d par d' dans l'écriture en base 10 de n *)
let rec replace d d' n =
  if n = 0 then d'
  else
    (if n < 10 then 0 else replace d d' (n / 10) * 10)
    +
    let curr_d = n mod 10 in
    if curr_d = d then d' else curr_d

(** Press the button passed in parameter and return the new number
    @param btn the button to press
    @param n the current value displayed on screen
    @return the new value displayed on screen after btn has been pressed *)
let press (btn : Parsing.btn) value =
  match btn with
  | Digit n -> (value * 10) + n
  | Mult n -> value * n
  | Div n -> value / n
  | Repl (n1, n2) -> replace n1 n2 value
  | Oct -> to_base 10 8 value
  | Bksp -> value / 10

(** Compute all reachable numbers after n button press *)
let reachables_p1 (l : Parsing.btn list) n =
  let rec aux value = function
    | 0 -> []
    | n ->
        List.map (fun b -> press b value) l
        |> List.map (fun v -> v :: aux v (n - 1))
        |> List.flatten
  in
  List.sort_uniq Int.compare (0 :: aux 0 n)

(** Compute all reachable numbers after any number of button press *)
let reachables_p2 (l : Parsing.btn list) =
  let module IntSet = Set.Make (Int) in
  let rec aux value (set : IntSet.t) =
    if value > 9999 then set
    else
      let set' = IntSet.add value set in
      if set = set' then set
      else
        List.map (fun b -> press b value) l
        |> List.fold_left (fun s v -> aux v s) set'
  in
  IntSet.to_list @@ aux 0 IntSet.empty

let btns = List.of_seq @@ Aoc26.Parsers.run_on_argv1 Parsing.p

let compute s l =
  Printf.printf "solution %s = %d\n" s @@ List.fold_left ( + ) 0 l

let () = compute "part1" @@ reachables_p1 btns 3
let () = compute "part2" @@ reachables_p2 btns
