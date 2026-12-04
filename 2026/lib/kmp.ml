(* Incomplete implementation of the KMS pattern search
   We provide it as a monad on a generic type that implements equal. That way we can handle non strings types
 *)

module type EQUAL = sig
  type t

  val equal : t -> t -> bool
end

module Make (Eq : EQUAL) = struct
  type t = Eq.t

  (** Syntaxic sugar *)
  let ( =! ) = Eq.equal

  (** Compute the longest prefix which is also a suffix of pat of length n.
      @return the function f: f i = lps[i] *)
  let lps n (pat : int -> 'a) : int -> int =
    let open Array in
    let lps = make n 0 in
    let rec update len i : unit =
      if i >= n then ()
      else if pat i =! pat len then (
        lps.(i) <- len + 1;
        update (len + 1) (i + 1))
      else if len = 0 then update len (i + 1)
      else update (len - 1) i
    in
    update 0 1;
    fun i -> lps.(i)
end
