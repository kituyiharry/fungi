(** Labels for {!Fungi.Serde} from [[@@deriving sexp]].

    A type with [sexp_of_t] and [t_of_sexp], such as one that derives them
    with ppx_sexp_conv, is written as its S-expression, and read back from it:

    {[
      open Sexplib0.Sexp_conv

      type city = Paris | Rome | Oslo [@@deriving sexp]

      module City  = struct type t = city [@@deriving sexp] let compare = compare end
      module Trips = Fungi.Ordgraph.Make_ord (City)
      module IO    = Fungi.Serde.Make (Fungi_sexp.Label (City)) (Fungi.Serde.Int) (Trips)

      let s = IO.to_dot g  (* "Paris" -> "Rome" ["label"="3"]; ... *)
    ]}

    A derived [t_of_sexp] reads back what [sexp_of_t] writes, as {!Fungi.Serde}
    asks of a label. The text is that of [Sexplib0.Sexp.to_string]: [Paris],
    [(Stop 3)], [(Paris Rome)]. *)

(** The label of [T]: its S-expression, on one line. Text that is not an
    S-expression, or not one of a [T.t], is not read:

    {[
      module City_label = Fungi_sexp.Label (City)   (* Paris <-> "Paris" *)
      module IO = Fungi.Serde.Make (City_label) (Fungi.Serde.Int) (Trips)
    ]} *)
module Label (T : sig
    type t
    val sexp_of_t : t -> Sexplib0.Sexp.t
    val t_of_sexp : Sexplib0.Sexp.t -> t
end) : Fungi.Serde.LABEL with type t = T.t
