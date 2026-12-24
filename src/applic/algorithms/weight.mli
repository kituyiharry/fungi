(** What the algorithms need of the weights of the edges, written once.

    The signatures are those that the wrappers take: {!Span.Make} and
    {!Shortest.Make} take an {!S}, {!Shortest.All.Make} and {!Flow.Make} a
    {!Group}, and {!Matching.module-Stable} an {!Ordered}. OCaml's [Int] and [Float],
    and Zarith's [Z] and [Q], are all of them as they are:
    [Flow.Make (G) (Int)].

    The algorithms extracted from Rocq take the order as [leb x y], whether
    [x] is less than or equal to [y], rather than [compare]. {!Leb},
    {!Monoid} and {!Path_group} give a weight in that form, which the
    wrappers pass on; code that applies the extracted functors itself can use
    them too. *)

(** {1 The signatures} *)

(** Values in a total order. *)
module type Ordered = sig
    (** The values. *)
    type t

    (** A total order: negative if [x] is less than [y], zero if they are
        equal, positive if [x] is greater. *)
    val compare : t -> t -> int
end

(** Weights that can be added and compared: a sum, and an order that sums
    keep. *)
module type S = sig
    include Ordered

    (** The weight of nothing: the cost of no edges. *)
    val zero : t

    (** [add x y]: the sum of two weights. *)
    val add : t -> t -> t
end

(** {!S}, with the inverse of [add]. *)
module type Group = sig
    include S

    (** [sub x y]: [x - y], so that [add (sub x y) y] is [x]. *)
    val sub : t -> t -> t
end

(** {1 In the form of the extracted code} *)

(** The order as [leb]: [leb x y] is [compare x y <= 0]. *)
module Leb (W : Ordered) : sig
    type t = W.t

    val leb : t -> t -> bool
end

(** A weight as [Sigs.WeightSig]: [zero], [add] and [leb]. *)
module Monoid (W : S) : Sigs.WeightSig with type t = W.t

(** A weight as [Sigs.PathGroupSig]: [zero], [add], [leb] and [sub]. *)
module Path_group (W : Group) : Sigs.PathGroupSig with type t = W.t
