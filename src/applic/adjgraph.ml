[@@@warning "-a"]
# 1 "src/extract/adjgraph.ml"

(** val app : 'a1 list -> 'a1 list -> 'a1 list **)

let rec app l m =
  match l with
  | [] -> m
  | a :: l1 -> a :: (app l1 m)

(** val map : ('a1 -> 'a2) -> 'a1 list -> 'a2 list **)

let rec map f = function
| [] -> []
| a :: l0 -> (f a) :: (map f l0)

(** val flat_map : ('a1 -> 'a2 list) -> 'a1 list -> 'a2 list **)

let rec flat_map f = function
| [] -> []
| x :: l0 -> app (f x) (flat_map f l0)

(** val fold_left : ('a1 -> 'a2 -> 'a1) -> 'a2 list -> 'a1 -> 'a1 **)

let rec fold_left f l a0 =
  match l with
  | [] -> a0
  | b :: l0 -> fold_left f l0 (f a0 b)

(** val forallb : ('a1 -> bool) -> 'a1 list -> bool **)

let rec forallb f = function
| [] -> true
| a :: l0 -> (&&) (f a) (forallb f l0)

type ('v, 'g) graphOps = { vertices : ('g -> 'v list);
                           succs : ('g -> 'v -> 'v list) }

type 'v decEq = 'v -> 'v -> bool

(** val edges : ('a1, 'a2) graphOps -> 'a2 -> ('a1 * 'a1) list **)

let edges h g =
  flat_map (fun u -> map (fun v -> (u, v)) (h.succs g u)) (h.vertices g)

type ('v, 'g) predOps = 'g -> 'v -> 'v list

(** val preds : ('a1, 'a2) predOps -> 'a2 -> 'a1 -> 'a1 list **)

let preds predOps0 =
  predOps0

type ('v, 'g) graphCons = { gc_empty : 'g; gc_vertex : ('v -> 'g -> 'g);
                            gc_edge : ('v -> 'v -> 'g -> 'g) }

type ('v, 'g) graphRemove = 'v -> 'g -> 'g

type ('v, 'w, 'g) weighted = 'g -> 'v -> 'v -> 'w option

(** val weight :
    ('a1, 'a2, 'a3) weighted -> 'a3 -> 'a1 -> 'a1 -> 'a2 option **)

let weight weighted0 =
  weighted0

(** val wedges :
    ('a1, 'a3) graphOps -> ('a1, 'a2, 'a3) weighted -> 'a3 ->
    (('a1 * 'a1) * 'a2) list **)

let wedges h h0 g =
  flat_map (fun pat ->
    let (u, v) = pat in
    (match weight h0 g u v with
     | Some w -> ((u, v), w) :: []
     | None -> []))
    (edges h g)

type ('v, 'w, 'g) weightedCons = 'w -> 'v -> 'v -> 'g -> 'g

module type Key =
 sig
  type t

  val eq_dec : t -> t -> bool
 end

module type SetSig =
 sig
  type elt

  type t

  val empty : t

  val add : elt -> t -> t

  val remove : elt -> t -> t

  val mem : elt -> t -> bool

  val elements : t -> elt list
 end

module type MapSig =
 sig
  type key

  type 'x t

  val empty : 'a1 t

  val add : key -> 'a1 -> 'a1 t -> 'a1 t

  val remove : key -> 'a1 t -> 'a1 t

  val find : key -> 'a1 t -> 'a1 option

  val keys : 'a1 t -> key list
 end

module Make =
 functor (K:Key) ->
 functor (S:SetSig with type elt = K.t) ->
 functor (M:MapSig with type key = K.t) ->
 struct
  type 'w adj = { inc : S.t; out : S.t; edg : 'w M.t }

  (** val inc : 'a1 adj -> S.t **)

  let inc a =
    a.inc

  (** val out : 'a1 adj -> S.t **)

  let out a =
    a.out

  (** val edg : 'a1 adj -> 'a1 M.t **)

  let edg a =
    a.edg

  type 'w graph = 'w adj M.t

  (** val noadj : 'a1 adj **)

  let noadj =
    { inc = S.empty; out = S.empty; edg = M.empty }

  (** val has_vertex : 'a1 graph -> K.t -> bool **)

  let has_vertex g v =
    match M.find v g with
    | Some _ -> true
    | None -> false

  (** val outs : 'a1 graph -> K.t -> S.t **)

  let outs g u =
    match M.find u g with
    | Some a -> a.out
    | None -> S.empty

  (** val ins : 'a1 graph -> K.t -> S.t **)

  let ins g v =
    match M.find v g with
    | Some a -> a.inc
    | None -> S.empty

  (** val wgt : 'a1 graph -> K.t -> K.t -> 'a1 option **)

  let wgt g u v =
    match M.find u g with
    | Some a -> M.find v a.edg
    | None -> None

  (** val has_edge : 'a1 graph -> K.t -> K.t -> bool **)

  let has_edge g u v =
    S.mem v (outs g u)

  (** val empty : 'a1 graph **)

  let empty =
    M.empty

  (** val add_vertex : K.t -> 'a1 graph -> 'a1 graph **)

  let add_vertex v g =
    if has_vertex g v then g else M.add v noadj g

  (** val add_out : 'a1 option -> K.t -> K.t -> 'a1 graph -> 'a1 graph **)

  let add_out ow u v g =
    match M.find u g with
    | Some a ->
      M.add u { inc = a.inc; out = (S.add v a.out); edg =
        (match ow with
         | Some w -> M.add v w a.edg
         | None -> a.edg) }
        g
    | None -> g

  (** val add_in : K.t -> K.t -> 'a1 graph -> 'a1 graph **)

  let add_in u v g =
    match M.find v g with
    | Some b -> M.add v { inc = (S.add u b.inc); out = b.out; edg = b.edg } g
    | None -> g

  (** val link : 'a1 option -> K.t -> K.t -> 'a1 graph -> 'a1 graph **)

  let link ow u v g =
    add_in u v (add_out ow u v g)

  (** val add_edge : K.t -> K.t -> 'a1 graph -> 'a1 graph **)

  let add_edge u v g =
    if (&&) (has_vertex g u) (has_vertex g v) then link None u v g else g

  (** val add_weight : 'a1 -> K.t -> K.t -> 'a1 graph -> 'a1 graph **)

  let add_weight w u v g =
    if (&&) (has_vertex g u) (has_vertex g v) then link (Some w) u v g else g

  (** val del_out : K.t -> 'a1 graph -> K.t -> 'a1 graph **)

  let del_out v g u =
    match M.find u g with
    | Some a ->
      M.add u { inc = a.inc; out = (S.remove v a.out); edg =
        (M.remove v a.edg) } g
    | None -> g

  (** val del_in : K.t -> 'a1 graph -> K.t -> 'a1 graph **)

  let del_in v g x =
    match M.find x g with
    | Some b ->
      M.add x { inc = (S.remove v b.inc); out = b.out; edg = b.edg } g
    | None -> g

  (** val unlink : K.t -> 'a1 graph -> 'a1 graph **)

  let unlink v g =
    fold_left (del_in v) (S.elements (outs g v))
      (fold_left (del_out v) (S.elements (ins g v)) g)

  (** val remove_vertex : K.t -> 'a1 graph -> 'a1 graph **)

  let remove_vertex v g =
    if has_vertex g v then M.remove v (unlink v g) else g

  (** val wkeys : 'a1 graph -> K.t -> K.t list **)

  let wkeys g u =
    match M.find u g with
    | Some a -> M.keys a.edg
    | None -> []

  (** val invb : 'a1 graph -> bool **)

  let invb g =
    forallb (fun u ->
      (&&)
        ((&&) (forallb (fun v -> S.mem u (ins g v)) (S.elements (outs g u)))
          (forallb (fun v -> S.mem u (outs g v)) (S.elements (ins g u))))
        (forallb (fun v -> S.mem v (outs g u)) (wkeys g u)))
      (M.keys g)

  (** val ops : (K.t, 'a1 graph) graphOps **)

  let ops =
    { vertices = M.keys; succs = (fun g u -> S.elements (outs g u)) }

  (** val pops : (K.t, 'a1 graph) predOps **)

  let pops g v =
    S.elements (ins g v)

  (** val wops : (K.t, 'a1, 'a1 graph) weighted **)

  let wops =
    wgt

  (** val gcons : (K.t, 'a1 graph) graphCons **)

  let gcons =
    { gc_empty = empty; gc_vertex = add_vertex; gc_edge = add_edge }

  (** val wcons : (K.t, 'a1, 'a1 graph) weightedCons **)

  let wcons =
    add_weight

  (** val grem : (K.t, 'a1 graph) graphRemove **)

  let grem =
    remove_vertex

  (** val deceq : K.t decEq **)

  let deceq =
    K.eq_dec

  (** val vertices_of : 'a1 graph -> K.t list **)

  let vertices_of g =
    ops.vertices g

  (** val succs_of : 'a1 graph -> K.t -> K.t list **)

  let succs_of g u =
    ops.succs g u

  (** val preds_of : 'a1 graph -> K.t -> K.t list **)

  let preds_of g v =
    preds pops g v

  (** val edges_of : 'a1 graph -> (K.t * K.t) list **)

  let edges_of g =
    edges ops g

  (** val wedges_of : 'a1 graph -> ((K.t * K.t) * 'a1) list **)

  let wedges_of g =
    wedges ops wops g
 end
