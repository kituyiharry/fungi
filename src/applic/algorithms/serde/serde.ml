(* Writing graphs out, and reading them back: the labels and formats, over the
   documents extracted from Rocq (graphserde.ml). See serde.mli. *)

module type LABEL = sig
    type t
    val to_label : t -> string
    val of_label : string -> t option
end

module Int = struct
    type t = int
    let to_label = string_of_int
    let of_label = int_of_string_opt
end

module Float = struct
    type t = float
    (* the fewest digits that read back as [x] *)
    let to_label x =
        let back s = float_of_string_opt s = Some x in
        let s15 = Printf.sprintf "%.15g" x in
        if back s15 then s15
        else let s16 = Printf.sprintf "%.16g" x in
        if back s16 then s16 else Printf.sprintf "%.17g" x
    let of_label = float_of_string_opt
end

module Bool = struct
    type t = bool
    let to_label = string_of_bool
    let of_label = bool_of_string_opt
end

module Unit = struct
    type t = unit
    let to_label () = ""
    let of_label _ = Some ()
end

(** A label from [to_string] and [of_string]; text that makes [of_string]
    raise is not read:

    {[
      module I64 = Serde.Of_string (Int64)   (* "12" reads back; "x" does not *)
    ]} *)
module Of_string (T : sig
    type t
    val to_string : t -> string
    val of_string : string -> t
end) = struct
    type t = T.t
    let to_label = T.to_string
    let of_label s = try Some (T.of_string s) with _ -> None
end

type attr = string * string

type stmt = Graphserde.stmt =
    | Node of string * attr list
    | Link of string * string * attr list
    | Group of string * attr list * stmt list

type doc = Graphserde.doc = {
    doc_kind  : View.kind;
    doc_name  : string;
    doc_attrs : attr list;
    doc_stmts : stmt list;
}

type error =
    | Syntax of { line : int; column : int; message : string }
    | Bad_vertex of string
    | Bad_weight of string

let string_of_error = function
    | Syntax { line; column; message } -> Printf.sprintf "line %d, column %d: %s" line column message
    | Bad_vertex s -> Printf.sprintf "not a vertex: %S" s
    | Bad_weight s -> Printf.sprintf "not a weight: %S" s

let of_rocq : Graphserde.error -> error = function
    | Graphserde.BadVertex s -> Bad_vertex s
    | Graphserde.BadWeight s -> Bad_weight s

module type FORMAT = sig
    val write : doc -> string
    val read  : string -> (doc, error) result
end

module Dot = struct
    let write = Dot.write
    let read s =
        Result.map_error (fun { Dot.line; column; message } -> Syntax { line; column; message })
            (Dot.read s)
end

(* last, so that [String] above means the standard one *)
module String = struct
    type t = string
    let to_label s = s
    let of_label s = Some s
end

module type S = sig
    type vertex
    type weight
    type graph
    val to_doc :
        ?name:string -> ?attrs:attr list ->
        ?vertex_attrs:(vertex -> attr list) ->
        ?edge_attrs:(vertex -> vertex -> weight option -> attr list) ->
        ?clusters:(vertex -> int option) -> ?cluster_name:(int -> string) ->
        ?cluster_attrs:(int -> attr list) ->
        graph -> doc
    val of_doc : doc -> (graph, error) result
    val write :
        (module FORMAT) ->
        ?name:string -> ?attrs:attr list ->
        ?vertex_attrs:(vertex -> attr list) ->
        ?edge_attrs:(vertex -> vertex -> weight option -> attr list) ->
        ?clusters:(vertex -> int option) -> ?cluster_name:(int -> string) ->
        ?cluster_attrs:(int -> attr list) ->
        graph -> string
    val read : (module FORMAT) -> string -> (graph, error) result
    val to_dot :
        ?name:string -> ?attrs:attr list ->
        ?vertex_attrs:(vertex -> attr list) ->
        ?edge_attrs:(vertex -> vertex -> weight option -> attr list) ->
        ?clusters:(vertex -> int option) -> ?cluster_name:(int -> string) ->
        ?cluster_attrs:(int -> attr list) ->
        graph -> string
    val of_dot : string -> (graph, error) result
end

(* What [Make] and [Make_undirected] share: the formats, over a [to_doc] and
   an [of_doc] from Rocq. *)
module Formats (D : sig
    type vertex
    type weight
    type graph
    val to_doc :
        string -> attr list -> (vertex -> attr list) ->
        (vertex -> vertex -> weight option -> attr list) -> graph -> doc
    val to_doc_clustered :
        string -> attr list -> (vertex -> attr list) ->
        (vertex -> vertex -> weight option -> attr list) ->
        (vertex -> int option) -> (int -> string) -> (int -> attr list) -> graph -> doc
    val of_doc : doc -> (graph, Graphserde.error) result
end) = struct
    type vertex = D.vertex
    type weight = D.weight
    type graph  = D.graph

    let to_doc ?(name = "") ?(attrs = []) ?(vertex_attrs = fun _ -> [])
            ?(edge_attrs = fun _ _ _ -> []) ?clusters
            ?(cluster_name = Printf.sprintf "cluster_%d") ?(cluster_attrs = fun _ -> []) g =
        match clusters with
        | None -> D.to_doc name attrs vertex_attrs edge_attrs g
        | Some cl ->
            D.to_doc_clustered name attrs vertex_attrs edge_attrs cl cluster_name cluster_attrs g

    let of_doc d = Result.map_error of_rocq (D.of_doc d)

    let write (module F : FORMAT) ?name ?attrs ?vertex_attrs ?edge_attrs
            ?clusters ?cluster_name ?cluster_attrs g =
        F.write (to_doc ?name ?attrs ?vertex_attrs ?edge_attrs
                    ?clusters ?cluster_name ?cluster_attrs g)

    let read (module F : FORMAT) s = Result.bind (F.read s) of_doc

    let to_dot ?name ?attrs ?vertex_attrs ?edge_attrs ?clusters ?cluster_name ?cluster_attrs g =
        write (module Dot) ?name ?attrs ?vertex_attrs ?edge_attrs
            ?clusters ?cluster_name ?cluster_attrs g

    let of_dot s = read (module Dot) s
end

(** Writing and reading the directed graphs of [G], with the vertices written
    by [V] and the weights by [W]:

    {[
      module Net = Ordgraph.Make_ord (String)
      module IO  = Serde.Make (Serde.String) (Serde.Int) (Net)

      let g = Net.(empty |> add_vertex "a" |> add_vertex "b" |> add_weight 3 "a" "b")
      let s = IO.to_dot g   (* digraph { "a"; "b"; "a" -> "b" ["label"="3"]; } *)
      let r = IO.of_dot s   (* Ok g, or Error e *)
    ]} *)
module Make (V : LABEL) (W : LABEL) (G : Sigs.DirectedSig with type elt = V.t) =
    Formats (struct
        type vertex = V.t
        type weight = W.t
        type graph  = W.t G.graph
        include Graphserde.Make (V) (W) (G)
    end)

(** Writing and reading the undirected graphs of [U], each edge once:

    {[
      module Roads = Ordgraph.Make_undirected (String)
      module IO    = Serde.Make_undirected (Serde.String) (Serde.Int) (Roads)

      let r = Roads.(empty |> add_vertex "a" |> add_vertex "b" |> add_weight 3 "a" "b")
      let s = IO.to_dot r   (* graph { "a"; "b"; "a" -- "b" ["label"="3"]; } *)
    ]} *)
module Make_undirected (V : LABEL) (W : LABEL) (U : Sigs.UndirectedSig with type elt = V.t) =
    Formats (struct
        type vertex = V.t
        type weight = W.t
        type graph  = W.t U.graph
        include Graphserde.MakeUndirected (V) (W) (U)
    end)
