
type ('v, 'g) graphOps = { vertices : ('g -> 'v list);
                           succs : ('g -> 'v -> 'v list) }

type 'v decEq = 'v -> 'v -> bool

(** val edges : ('a1, 'a2) graphOps -> 'a2 -> ('a1 * 'a1) list **)

let edges h g =
  List.concat_map (fun u -> List.map (fun v -> (u, v)) (h.succs g u))
    (h.vertices g)

type ('v, 'g) predOps = 'g -> 'v -> 'v list

(** val preds : ('a1, 'a2) predOps -> 'a2 -> 'a1 -> 'a1 list **)

let preds predOps0 =
  predOps0

type ('v, 'g) graphCons = { gc_empty : 'g; gc_vertex : ('v -> 'g -> 'g);
                            gc_edge : ('v -> 'v -> 'g -> 'g) }

type ('v, 'g) graphRemove = 'v -> 'g -> 'g

type ('v, 'g) graphRemoveEdge = 'v -> 'v -> 'g -> 'g

type ('v, 'w, 'g) weighted = 'g -> 'v -> 'v -> 'w option

(** val weight :
    ('a1, 'a2, 'a3) weighted -> 'a3 -> 'a1 -> 'a1 -> 'a2 option **)

let weight weighted0 =
  weighted0

(** val wedges :
    ('a1, 'a3) graphOps -> ('a1, 'a2, 'a3) weighted -> 'a3 ->
    (('a1 * 'a1) * 'a2) list **)

let wedges h h0 g =
  List.concat_map (fun pat ->
    let (u, v) = pat in
    (match weight h0 g u v with
     | Some w -> ((u, v), w) :: []
     | None -> []))
    (edges h g)

type ('v, 'w, 'g) weightedCons = 'w -> 'v -> 'v -> 'g -> 'g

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

  val find_opt : key -> 'a1 t -> 'a1 option

  val bindings : 'a1 t -> (key * 'a1) list
 end

module Make =
 functor (S:SetSig) ->
 functor (M:MapSig with type key = S.elt) ->
 struct
  (** val keys : 'a1 M.t -> S.elt list **)

  let keys m =
    List.map fst (M.bindings m)

  (** val eq_dec : S.elt -> S.elt -> bool **)

  let eq_dec x y =
    if S.mem x (S.add y S.empty) then true else false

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

  (** val has_vertex : 'a1 graph -> S.elt -> bool **)

  let has_vertex g v =
    match M.find_opt v g with
    | Some _ -> true
    | None -> false

  (** val outs : 'a1 graph -> S.elt -> S.t **)

  let outs g u =
    match M.find_opt u g with
    | Some a -> a.out
    | None -> S.empty

  (** val ins : 'a1 graph -> S.elt -> S.t **)

  let ins g v =
    match M.find_opt v g with
    | Some a -> a.inc
    | None -> S.empty

  (** val wgt : 'a1 graph -> S.elt -> S.elt -> 'a1 option **)

  let wgt g u v =
    match M.find_opt u g with
    | Some a -> M.find_opt v a.edg
    | None -> None

  (** val has_edge : 'a1 graph -> S.elt -> S.elt -> bool **)

  let has_edge g u v =
    S.mem v (outs g u)

  (** val empty : 'a1 graph **)

  let empty =
    M.empty

  (** val add_vertex : S.elt -> 'a1 graph -> 'a1 graph **)

  let add_vertex v g =
    if has_vertex g v then g else M.add v noadj g

  (** val add_out : 'a1 option -> S.elt -> S.elt -> 'a1 graph -> 'a1 graph **)

  let add_out ow u v g =
    match M.find_opt u g with
    | Some a ->
      M.add u { inc = a.inc; out = (S.add v a.out); edg =
        (match ow with
         | Some w -> M.add v w a.edg
         | None -> a.edg) }
        g
    | None -> g

  (** val add_in : S.elt -> S.elt -> 'a1 graph -> 'a1 graph **)

  let add_in u v g =
    match M.find_opt v g with
    | Some b -> M.add v { inc = (S.add u b.inc); out = b.out; edg = b.edg } g
    | None -> g

  (** val link : 'a1 option -> S.elt -> S.elt -> 'a1 graph -> 'a1 graph **)

  let link ow u v g =
    add_in u v (add_out ow u v g)

  (** val add_edge : S.elt -> S.elt -> 'a1 graph -> 'a1 graph **)

  let add_edge u v g =
    if (&&) (has_vertex g u) (has_vertex g v) then link None u v g else g

  (** val add_weight : 'a1 -> S.elt -> S.elt -> 'a1 graph -> 'a1 graph **)

  let add_weight w u v g =
    if (&&) (has_vertex g u) (has_vertex g v) then link (Some w) u v g else g

  (** val del_out : S.elt -> 'a1 graph -> S.elt -> 'a1 graph **)

  let del_out v g u =
    match M.find_opt u g with
    | Some a ->
      M.add u { inc = a.inc; out = (S.remove v a.out); edg =
        (M.remove v a.edg) } g
    | None -> g

  (** val del_in : S.elt -> 'a1 graph -> S.elt -> 'a1 graph **)

  let del_in v g x =
    match M.find_opt x g with
    | Some b ->
      M.add x { inc = (S.remove v b.inc); out = b.out; edg = b.edg } g
    | None -> g

  (** val unlink : S.elt -> 'a1 graph -> 'a1 graph **)

  let unlink v g =
    (fun f l a -> List.fold_left  f a l) (del_in v) (S.elements (outs g v))
      ((fun f l a -> List.fold_left  f a l) (del_out v)
        (S.elements (ins g v)) g)

  (** val remove_vertex : S.elt -> 'a1 graph -> 'a1 graph **)

  let remove_vertex v g =
    if has_vertex g v then M.remove v (unlink v g) else g

  (** val remove_edge : S.elt -> S.elt -> 'a1 graph -> 'a1 graph **)

  let remove_edge u v g =
    del_in u (del_out v g u) v

  (** val wkeys : 'a1 graph -> S.elt -> S.elt list **)

  let wkeys g u =
    match M.find_opt u g with
    | Some a -> keys a.edg
    | None -> []

  (** val invb : 'a1 graph -> bool **)

  let invb g =
    List.for_all (fun u ->
      (&&)
        ((&&)
          (List.for_all (fun v -> S.mem u (ins g v)) (S.elements (outs g u)))
          (List.for_all (fun v -> S.mem u (outs g v)) (S.elements (ins g u))))
        (List.for_all (fun v -> S.mem v (outs g u)) (wkeys g u)))
      (keys g)

  (** val ops : (S.elt, 'a1 graph) graphOps **)

  let ops =
    { vertices = keys; succs = (fun g u -> S.elements (outs g u)) }

  (** val pops : (S.elt, 'a1 graph) predOps **)

  let pops g v =
    S.elements (ins g v)

  (** val wops : (S.elt, 'a1, 'a1 graph) weighted **)

  let wops =
    wgt

  (** val gcons : (S.elt, 'a1 graph) graphCons **)

  let gcons =
    { gc_empty = empty; gc_vertex = add_vertex; gc_edge = add_edge }

  (** val wcons : (S.elt, 'a1, 'a1 graph) weightedCons **)

  let wcons =
    add_weight

  (** val grem : (S.elt, 'a1 graph) graphRemove **)

  let grem =
    remove_vertex

  (** val grem_edge : (S.elt, 'a1 graph) graphRemoveEdge **)

  let grem_edge =
    remove_edge

  (** val deceq : S.elt decEq **)

  let deceq =
    eq_dec

  type elt = S.elt

  (** val weight_of : 'a1 graph -> S.elt -> S.elt -> 'a1 option **)

  let weight_of g u v =
    weight wops g u v

  (** val vertices_of : 'a1 graph -> S.elt list **)

  let vertices_of g =
    ops.vertices g

  (** val succs_of : 'a1 graph -> S.elt -> S.elt list **)

  let succs_of g u =
    ops.succs g u

  (** val preds_of : 'a1 graph -> S.elt -> S.elt list **)

  let preds_of g v =
    preds pops g v

  (** val edges_of : 'a1 graph -> (S.elt * S.elt) list **)

  let edges_of g =
    edges ops g

  (** val wedges_of : 'a1 graph -> ((S.elt * S.elt) * 'a1) list **)

  let wedges_of g =
    wedges ops wops g
 end
