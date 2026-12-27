(** Persistent arrays.

    [set] and [push] give a new array and leave the old one as it was, like a
    list, yet [get] and [set] take constant time on the newest version, like
    an array: the versions share one array, which each access hands to the
    version it reads ("rerooting"; Conchon and Filliâtre, {i A Persistent
    Union-Find Data Structure}, 2007). Going back to an older version costs
    the number of changes made since.

    This is the [PArraySig] of the Rocq theory
    (rocq-fungi/src/theory/model/Sigs.v), so it is the array to give
    [Disjoint.Make]:
{[
      module Uf = Disjoint.Make (String) (Map.Make (String)) (Parray)
]}
    Handwritten and not verified: test/structures/parray_tests.ml checks it
    against lists. The versions share mutable state, so they are not safe to
    use from several domains at once.

    Usage:
{[
      let a = Parray.of_list [ 1; 2; 3 ]
      let b = Parray.set a 0 10
      let _ = Parray.to_list a      (* [1; 2; 3] *)
      let _ = Parray.to_list b      (* [10; 2; 3] *)
      let _ = Parray.get b 5 0      (* 0: no index 5 *)
]} *)

(** An array of values of type ['a]. *)
type 'a t

(** The array of length 0. *)
val empty : 'a t

(** The number of values. *)
val length : 'a t -> int

(** [get a i d]: the value at index [i]; [d] if [i] is not an index of [a],
    which are [0] to [length a - 1]. *)
val get : 'a t -> int -> 'a -> 'a

(** [set a i v]: [a] with [v] at index [i]; [a] itself if [i] is not an index
    of it. *)
val set : 'a t -> int -> 'a -> 'a t

(** [push a v]: [a] with [v] added at the end, at index [length a]. *)
val push : 'a t -> 'a -> 'a t

(** The array of the values of a list, in its order. *)
val of_list : 'a list -> 'a t

(** The values, from index [0]. *)
val to_list : 'a t -> 'a list
