(* See weight.mli. *)

module type Ordered = sig
    type t
    val compare : t -> t -> int
end

module type S = sig
    include Ordered
    val zero : t
    val add : t -> t -> t
end

module type Group = sig
    include S
    val sub : t -> t -> t
end

module Leb (W : Ordered) = struct
    type t = W.t
    let leb x y = W.compare x y <= 0
end

module Monoid (W : S) = struct
    include Leb (W)
    let zero = W.zero
    let add = W.add
end

module Path_group (W : Group) = struct
    include Monoid (W)
    let sub = W.sub
end
