type ('a, 'b) t
(*@ mutable model : ('a, 'b) map *)

val add : ('a, 'b) t -> 'a -> 'b -> ('a, 'b) t
(*@ m1 = add m0 a b
    ensures m1 = m0[a -> b]
*)
