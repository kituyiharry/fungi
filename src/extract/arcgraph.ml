
(** val in_dec : ('a1 -> 'a1 -> bool) -> 'a1 -> 'a1 list -> bool **)

let rec in_dec h a = function
| [] -> false
| y :: l0 -> let s = h y a in if s then true else in_dec h a l0

(** val nodup : ('a1 -> 'a1 -> bool) -> 'a1 list -> 'a1 list **)

let rec nodup decA = function
| [] -> []
| x :: xs -> if in_dec decA x xs then nodup decA xs else x :: (nodup decA xs)

type ('v, 'g) graphOps = { vertices : ('g -> 'v list);
                           succs : ('g -> 'v -> 'v list) }

type 'v decEq = 'v -> 'v -> bool

(** val dec_eq : 'a1 decEq -> 'a1 -> 'a1 -> bool **)

let dec_eq decEq0 =
  decEq0

(** val edges : ('a1, 'a2) graphOps -> 'a2 -> ('a1 * 'a1) list **)

let edges h g =
  List.concat_map (fun u -> List.map (fun v -> (u, v)) (h.succs g u))
    (h.vertices g)

type ('v, 'g) predOps = 'g -> 'v -> 'v list

(** val preds : ('a1, 'a2) predOps -> 'a2 -> 'a1 -> 'a1 list **)

let preds predOps0 =
  predOps0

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

type ('v, 'w) arcgraph = { verts : 'v list; arcs : ('v * 'v) list;
                           wts : (('v * 'v) * 'w) list }

(** val eqb : 'a1 decEq -> 'a1 -> 'a1 -> bool **)

let eqb dec x y =
  if dec_eq dec x y then true else false

(** val keep : 'a1 decEq -> 'a1 -> 'a1 -> bool **)

let keep dec v x =
  Bool.not (eqb dec x v)

(** val has_vertex : 'a1 decEq -> ('a1, 'a2) arcgraph -> 'a1 -> bool **)

let has_vertex dec g v =
  if in_dec (dec_eq dec) v g.verts then true else false

(** val has_edge : 'a1 decEq -> ('a1, 'a2) arcgraph -> 'a1 -> 'a1 -> bool **)

let has_edge dec g u v =
  (&&) (has_vertex dec g u)
    (List.exists (fun a -> (&&) (eqb dec (fst a) u) (eqb dec (snd a) v))
      g.arcs)

(** val succs_of : 'a1 decEq -> ('a1, 'a2) arcgraph -> 'a1 -> 'a1 list **)

let succs_of dec g u =
  nodup (dec_eq dec)
    (List.map snd (List.filter (fun a -> eqb dec (fst a) u) g.arcs))

(** val preds_of : 'a1 decEq -> ('a1, 'a2) arcgraph -> 'a1 -> 'a1 list **)

let preds_of dec g v =
  nodup (dec_eq dec)
    (List.map fst (List.filter (fun a -> eqb dec (snd a) v) g.arcs))

(** val wgt : 'a1 decEq -> ('a1, 'a2) arcgraph -> 'a1 -> 'a1 -> 'a2 option **)

let wgt dec g u v =
  Option.map snd
    (List.find_opt (fun t0 ->
      (&&) (eqb dec (fst (fst t0)) u) (eqb dec (snd (fst t0)) v)) g.wts)

(** val empty : ('a1, 'a2) arcgraph **)

let empty =
  { verts = []; arcs = []; wts = [] }

(** val add_vertex : 'a1 -> ('a1, 'a2) arcgraph -> ('a1, 'a2) arcgraph **)

let add_vertex v g =
  { verts = (v :: g.verts); arcs = g.arcs; wts = g.wts }

(** val add_edge :
    'a1 decEq -> 'a1 -> 'a1 -> ('a1, 'a2) arcgraph -> ('a1, 'a2) arcgraph **)

let add_edge dec u v g =
  if (&&) (has_vertex dec g u) (has_vertex dec g v)
  then { verts = g.verts; arcs = ((u, v) :: g.arcs); wts = g.wts }
  else g

(** val add_weight :
    'a1 decEq -> 'a2 -> 'a1 -> 'a1 -> ('a1, 'a2) arcgraph -> ('a1, 'a2)
    arcgraph **)

let add_weight dec w u v g =
  if (&&) (has_vertex dec g u) (has_vertex dec g v)
  then { verts = g.verts; arcs = ((u, v) :: g.arcs); wts = (((u, v),
         w) :: g.wts) }
  else g

(** val remove_vertex :
    'a1 decEq -> 'a1 -> ('a1, 'a2) arcgraph -> ('a1, 'a2) arcgraph **)

let remove_vertex dec v g =
  { verts = (List.filter (keep dec v) g.verts); arcs =
    (List.filter (fun a -> (&&) (keep dec v (fst a)) (keep dec v (snd a)))
      g.arcs);
    wts =
    (List.filter (fun t0 ->
      (&&) (keep dec v (fst (fst t0))) (keep dec v (snd (fst t0)))) g.wts) }

(** val keep_arc : 'a1 decEq -> 'a1 -> 'a1 -> ('a1 * 'a1) -> bool **)

let keep_arc dec u v a =
  Bool.not ((&&) (eqb dec (fst a) u) (eqb dec (snd a) v))

(** val remove_edge :
    'a1 decEq -> 'a1 -> 'a1 -> ('a1, 'a2) arcgraph -> ('a1, 'a2) arcgraph **)

let remove_edge dec u v g =
  { verts = g.verts; arcs = (List.filter (keep_arc dec u v) g.arcs); wts =
    (List.filter (fun t0 -> keep_arc dec u v (fst t0)) g.wts) }

(** val ops : 'a1 decEq -> ('a1, ('a1, 'a2) arcgraph) graphOps **)

let ops h =
  { vertices = (fun g -> nodup (dec_eq h) g.verts); succs = (succs_of h) }

(** val pops : 'a1 decEq -> ('a1, ('a1, 'a2) arcgraph) predOps **)

let pops =
  preds_of

(** val wops : 'a1 decEq -> ('a1, 'a2, ('a1, 'a2) arcgraph) weighted **)

let wops =
  wgt

module type EqSig =
 sig
  type t

  val equal : t -> t -> bool
 end

module Make =
 functor (K:EqSig) ->
 struct
  (** val eq_dec : K.t -> K.t -> bool **)

  let eq_dec x y =
    if K.equal x y then true else false

  (** val deceq : K.t decEq **)

  let deceq =
    eq_dec

  type elt = K.t

  type 'w graph = (K.t, 'w) arcgraph

  (** val empty : 'a1 graph **)

  let empty =
    empty

  (** val add_vertex : K.t -> 'a1 graph -> 'a1 graph **)

  let add_vertex =
    add_vertex

  (** val add_edge : K.t -> K.t -> 'a1 graph -> 'a1 graph **)

  let add_edge x =
    add_edge deceq x

  (** val add_weight : 'a1 -> K.t -> K.t -> 'a1 graph -> 'a1 graph **)

  let add_weight x =
    add_weight deceq x

  (** val remove_vertex : K.t -> 'a1 graph -> 'a1 graph **)

  let remove_vertex x =
    remove_vertex deceq x

  (** val remove_edge : K.t -> K.t -> 'a1 graph -> 'a1 graph **)

  let remove_edge x =
    remove_edge deceq x

  (** val has_vertex : 'a1 graph -> K.t -> bool **)

  let has_vertex g v =
    has_vertex deceq g v

  (** val has_edge : 'a1 graph -> K.t -> K.t -> bool **)

  let has_edge g u v =
    has_edge deceq g u v

  (** val vertices_of : 'a1 graph -> K.t list **)

  let vertices_of g =
    (ops deceq).vertices g

  (** val succs_of : 'a1 graph -> K.t -> K.t list **)

  let succs_of g u =
    (ops deceq).succs g u

  (** val preds_of : 'a1 graph -> K.t -> K.t list **)

  let preds_of g v =
    preds (pops deceq) g v

  (** val weight_of : 'a1 graph -> K.t -> K.t -> 'a1 option **)

  let weight_of g u v =
    weight (wops deceq) g u v

  (** val edges_of : 'a1 graph -> (K.t * K.t) list **)

  let edges_of g =
    edges (ops deceq) g

  (** val wedges_of : 'a1 graph -> ((K.t * K.t) * 'a1) list **)

  let wedges_of g =
    wedges (ops deceq) (wops deceq) g
 end
