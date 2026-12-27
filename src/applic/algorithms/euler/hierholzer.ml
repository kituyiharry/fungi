(* Generated in rocq-fungi by src/extract/Extract.v, from
   src/theory/algo/euler/Euler.v.
   Do not edit: change the Rocq model there and rebuild. *)
[@@@warning "-a"]

(** Eulerian trails: Hierholzer's algorithm.

    An Eulerian trail goes along every edge of a graph once. In a directed
    graph, each edge is taken the way it points; in an undirected one, either
    way. A trail may come back to vertices it has been to; it is a circuit
    when it ends where it starts.

    - [steps], [arcs_of], [trail], [circuit] and [eulerian] say what these
      are, for any representation of a graph.
    - [Hierholzer] is the algorithm. [start] reads the degrees: a trail must
      start where more edges leave than arrive, or, in an undirected graph, at
      a vertex of odd degree; and if every vertex is balanced, anywhere there
      is an edge. If more vertices are unbalanced than that, there is no trail.
      [visit] then walks from the start along edges not taken yet, until it is
      stuck, and, coming back, makes a circuit at each vertex that still has
      edges, which it splices in there. Each vertex is written when all its
      edges are taken, so the trail comes out in order, front first. If edges
      are left at the end, they can't be reached from the start: there is no
      trail.
    - [run] does all that, and [run_circuit] keeps only a circuit.
    - [Trails] runs them on any graph that has the view of View.v.

    What is proved, for every well-formed graph of any lawful representation,
    directed or undirected ([HierholzerLaws]): what [run] finds is a trail
    ([trail_sound], from [run_found]), and if it finds none, there is none
    ([trail_complete], from [run_complete]); the same for circuits
    ([circuit_sound], [circuit_complete]). [TrailsLaws] says the same of
    [trail_of] and [circuit_of].

    How it is proved: before each step, the edges not taken yet are
    balanced, except where the walk is and where the trail must end
    ([balanced]): there, one more edge leaves than arrives, or arrives than
    leaves (in an undirected graph, the degree is odd). So a walk can only get
    stuck at that end ([visit_right]); then, back at a vertex, its edges are
    balanced everywhere, and the walk from it gets stuck at it again: that is
    the circuit spliced in. If edges are left at the end, they touch no vertex
    of the trail, as the trail's vertices have none left and the rest is
    balanced. But a trail of the whole graph would have to cross from one to
    the other: so there is none.

    Each step takes an edge, so the walk is at most as deep as the number of
    edges: [visit] gets one more than that as fuel, and never runs out. *)

(** val last : 'a1 list -> 'a1 -> 'a1 **)

let rec last l d =
  match l with
  | [] -> d
  | a :: l' -> (match l' with
                | [] -> a
                | _ :: _ -> last l' d)



module type SetSig = Sigs.SetSig

module type MapSig = Sigs.MapSig

module type ViewSig = Sigs.ViewSig

module Hierholzer =
 functor (S:SetSig) ->
 functor (M:MapSig with type key = S.elt) ->
 struct
  (** val look : 'a1 -> 'a1 M.t -> S.elt -> 'a1 **)

  (** [look d m v]: what [m] has for [v]; [d] if nothing. *)
  let look d m v =
    match M.find_opt v m with
    | Some a -> a
    | None -> d

  type state = S.elt list M.t * S.t M.t

  (** val coq_State : S.elt list M.t -> S.t M.t -> state **)

  let coq_State r u =
    (r, u)

  (** val rest : state -> S.elt list M.t **)

  let rest =
    fst

  (** val used : state -> S.t M.t **)

  let used =
    snd

  (** val skip : S.t -> S.elt list -> S.elt list **)

  (** [l] from its first vertex that is not in [us]. *)
  let rec skip us l = match l with
  | [] -> []
  | v :: l' -> if S.mem v us then skip us l' else l

  (** val pick : View.kind -> state -> S.elt -> S.elt option * state **)

  (** [pick k st u]: an edge from [u] not taken yet, to [v], with the state
      once it is taken: [Some v]; [None] if there is none. *)
  let pick k st u =
    match skip (look S.empty (used st) u) (look [] (rest st) u) with
    | [] -> (None, (coq_State (M.add u [] (rest st)) (used st)))
    | v :: l ->
      ((Some v),
        (coq_State (M.add u l (rest st))
          (match k with
           | View.Directed -> used st
           | View.Undirected ->
             M.add v (S.add u (look S.empty (used st) v)) (used st))))

  (** val visit :
      View.kind -> int -> S.elt -> state -> S.elt list -> state * S.elt list **)

  (** [visit k fuel u st acc]: from [u], take every edge it can reach that is
      not taken yet, and put the trail they make in front of [acc]. Each edge
      from [u] is followed as far as it goes, and coming back, the next is
      taken; [u] is written when none is left. *)
  let rec visit k fuel u st acc =
    (fun fO fS n -> if n=0 then fO () else fS (n-1))
      (fun _ -> (st, acc))
      (fun n ->
      let (o, st') = pick k st u in
      (match o with
       | Some v ->
         let (st2, acc2) = visit k n v st' acc in visit k n u st2 acc2
       | None -> (st', (u :: acc))))
      fuel

  (** val live : state -> S.elt -> S.elt list **)

  (** The successors of [a] whose edge is not taken yet. *)
  let live st a =
    List.filter (fun b -> Bool.not (S.mem b (look S.empty (used st) a)))
      (look [] (rest st) a)

  (** val init : S.elt list -> (S.elt -> S.elt list) -> state **)

  (** No edge taken yet. *)
  let init vs succs =
    coq_State
      ((fun f l a -> List.fold_left  f a l) (fun m a -> M.add a (succs a) m)
        vs M.empty)
      M.empty

  (** val indegrees : S.elt list -> (S.elt -> S.elt list) -> int M.t **)

  (** How many edges arrive at each vertex. *)
  let indegrees vs succs =
    (fun f l a -> List.fold_left  f a l) (fun m a ->
      (fun f l a -> List.fold_left  f a l) (fun m0 b ->
        M.add b (Stdlib.Int.succ (look 0 m0 b)) m0) (succs a) m)
      vs M.empty

  (** val loopless : (S.elt -> S.elt list) -> S.elt -> int **)

  (** The neighbours of [v] other than itself: its degree, but for loops,
      which add 2 and so do not change whether it is even. *)
  let loopless succs v =
    List.length
      (List.filter (fun w -> Bool.not (S.mem w (S.add v S.empty))) (succs v))

  (** val size : S.elt list -> (S.elt -> S.elt list) -> int **)

  (** The number of edges. *)
  let size vs succs =
    (fun f l a -> List.fold_left  f a l) (fun n a ->
      (+) n (List.length (succs a))) vs 0

  (** val start :
      View.kind -> S.elt list -> (S.elt -> S.elt list) -> S.elt option option **)

  (** [start k vs succs]: where a trail must start, by the degrees:
      [Some (Some s)]; [Some None] if there is no edge; [None] if the degrees
      allow no trail. *)
  let start k vs succs =
    let any =
      List.find_opt (fun v ->
        match succs v with
        | [] -> false
        | _ :: _ -> true) vs
    in
    (match k with
     | View.Directed ->
       let ins = indegrees vs succs in
       let out = fun v -> List.length (succs v) in
       let inn = fun v -> look 0 ins v in
       (match List.filter (fun v -> Bool.not ((=) (out v) (inn v))) vs with
        | [] -> Some any
        | a :: l ->
          (match l with
           | [] -> None
           | b :: l0 ->
             (match l0 with
              | [] ->
                if (&&) ((=) (out a) (Stdlib.Int.succ (inn a)))
                     ((=) (inn b) (Stdlib.Int.succ (out b)))
                then Some (Some a)
                else if (&&) ((=) (out b) (Stdlib.Int.succ (inn b)))
                          ((=) (inn a) (Stdlib.Int.succ (out a)))
                     then Some (Some b)
                     else None
              | _ :: _ -> None)))
     | View.Undirected ->
       (match List.filter (fun v ->
                Bool.not ((fun n -> n land 1 = 0) (loopless succs v))) vs with
        | [] -> Some any
        | a :: l ->
          (match l with
           | [] -> None
           | _ :: l0 -> (match l0 with
                         | [] -> Some (Some a)
                         | _ :: _ -> None))))

  (** val run :
      View.kind -> S.elt list -> (S.elt -> S.elt list) -> S.elt list option **)

  (** [run k vs succs]: an Eulerian trail of the graph with the vertices [vs]
      and the successors [succs], directed or undirected as [k] says; [None]
      if there is none. *)
  let run k vs succs =
    match start k vs succs with
    | Some o ->
      (match o with
       | Some s ->
         let (st, w) =
           visit k (Stdlib.Int.succ (size vs succs)) s (init vs succs) []
         in
         if List.for_all (fun a ->
              match live st a with
              | [] -> true
              | _ :: _ -> false) vs
         then Some w
         else None
       | None -> Some [])
    | None -> None

  (** val closedb : S.elt list -> bool **)

  (** [w] ends where it starts. *)
  let closedb w = match w with
  | [] -> true
  | u :: _ -> S.mem (last w u) (S.add u S.empty)

  (** val run_circuit :
      View.kind -> S.elt list -> (S.elt -> S.elt list) -> S.elt list option **)

  (** [run_circuit k vs succs]: an Eulerian circuit; [None] if there is none. *)
  let run_circuit k vs succs =
    match run k vs succs with
    | Some w -> if closedb w then Some w else None
    | None -> None
 end

(** The functions to extract, over any graph with the view of View.v. *)
module Trails =
 functor (S:SetSig) ->
 functor (M:MapSig with type key = S.elt) ->
 functor (G:ViewSig with type elt = S.elt) ->
 struct
  module Run = Hierholzer(S)(M)

  (** val trail_of : 'a1 G.graph -> S.elt list option **)

  (** [trail_of g]: the vertices of an Eulerian trail of [g], in order, the
      first again at the end if it is a circuit; [None] if there is none. It
      goes along every edge once: in a directed graph the way it points, in
      an undirected one either way. A graph with no edge gives [[]]. *)
  let trail_of g =
    Run.run G.kind (G.vertices_of g) (G.succs_of g)

  (** val circuit_of : 'a1 G.graph -> S.elt list option **)

  (** [circuit_of g]: an Eulerian circuit of [g]: a trail that ends where it
      starts; [None] if there is none. *)
  let circuit_of g =
    Run.run_circuit G.kind (G.vertices_of g) (G.succs_of g)
 end
