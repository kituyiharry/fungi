(** The label of [T]: its S-expression, on one line:

    {[
      open Sexplib0.Sexp_conv

      type city = Paris | Rome | Oslo [@@deriving sexp]

      module City  = struct type t = city [@@deriving sexp] let compare = compare end
      module Trips = Fungi.Ordgraph.Make_ord (City)
      module IO    = Fungi.Serde.Make (Fungi_sexp.Label (City)) (Fungi.Serde.Int) (Trips)
    ]} *)
module Label (T : sig
    type t
    val sexp_of_t : t -> Sexplib0.Sexp.t
    val t_of_sexp : Sexplib0.Sexp.t -> t
end) = struct
    type t = T.t

    let to_label x = Sexplib0.Sexp.to_string (T.sexp_of_t x)

    (* [t_of_sexp] raises for an S-expression that is not a [T.t] *)
    let of_label s =
        match Parsexp.Single.parse_string s with
        | Ok sexp -> (try Some (T.t_of_sexp sexp) with _ -> None)
        | Error _ -> None
end
