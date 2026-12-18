(**************************************************************************)
(*                                                                        *)
(*  GOSPEL -- A Specification Language for OCaml                          *)
(*                                                                        *)
(*  Copyright (c) 2018- The VOCaL Project                                 *)
(*                                                                        *)
(*  This software is free software, distributed under the MIT license     *)
(*  (as described in file LICENSE enclosed).                              *)
(**************************************************************************)

val x : int ref
val f : unit -> int
(*@ y = f ()
    consumes x
    requires x = 0
    ensures x = 0 *)
(* {gospel_expected|
[1] File "./consumed_global_post.mli", line 16, characters 12-13:
    16 |     ensures x = 0 *)
                     ^
    Error: Unbound value x
    
|gospel_expected} *)
