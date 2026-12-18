(**************************************************************************)
(*                                                                        *)
(*  GOSPEL -- A Specification Language for OCaml                          *)
(*                                                                        *)
(*  Copyright (c) 2018- The VOCaL Project                                 *)
(*                                                                        *)
(*  This software is free software, distributed under the MIT license     *)
(*  (as described in file LICENSE enclosed).                              *)
(**************************************************************************)

exception E

val x : int ref
val f : unit -> int
(*@ y = f ()
    consumes x
    raises E
      ensures x = 0 *)
(* {gospel_expected|
[1] File "./xconsumed_global_post.mli", line 18, characters 14-15:
    18 |       ensures x = 0 *)
                       ^
    Error: Unbound value x
    
|gospel_expected} *)
