(* Generated in rocq-fungi by src/extract/Extract.v, from
   src/theory/algo/clique/Clique.v.
   Do not edit: change the Rocq model there and rebuild. *)
[@@@warning "-a"]

(** Maximal cliques: the Bron–Kerbosch algorithm.

    A clique is a set of vertices that are all adjacent to each other. It is
    maximal when no other vertex is adjacent to all of it: no larger clique
    has it. Two vertices are adjacent when each has an edge to the other: in
    an undirected graph, when there is an edge between them. An edge from a
    vertex to itself does not count, as in [Graph.Cluster], which this
    replaces.

    - [adj], [clique] and [maximal] say what these are, for any
      representation of a graph. [maximal_iff] gives another way to say it:
      every vertex adjacent to all of the clique is in it.
    - [BronKerbosch] is the algorithm. It grows a clique [r], with [p] the
      vertices that could still be added to it and [x] those that could be,
      but whose cliques have all been listed. Each vertex [v] of [p] in turn
      is added to [r], [p] and [x] are cut down to the neighbours of [v], and
      the search goes on from there; then [v] moves from [p] to [x]. When [p]
      and [x] are both empty, [r] is maximal, and listed.
      To add [v], the search goes through its neighbours or through [p] and
      [x], whichever is shorter ([step]), so each step takes time for the
      smaller of the two.
    - [run] does just that. [run_pivot] first picks a pivot [u] in [p] or [x],
      the one with the most neighbours in [p] (Tomita's rule), and adds only
      the vertices of [p] that are not neighbours of [u]: each clique with
      one of those neighbours also has one of the others, or [u]. On graphs
      with many cliques, this skips most of the search, for the cost of
      picking [u] at each step.
    - [Cliques] runs them on any graph that has the view of View.v.

    What is proved, for every well-formed graph of any lawful representation
    ([BronKerboschLaws]): [run] and [run_pivot] list each maximal clique of
    the graph once. What is listed is a maximal clique ([cliques_sound]),
    every maximal clique is listed ([cliques_complete]), and no two lists
    have the same vertices ([cliques_distinct]); the same for
    [cliques_pivot]. One proof does both: it holds for any pivot that is in
    [p] or [x] ([pivot_sound], [pivot_complete], [pivot_distinct]), and for
    no pivot. [maximal_gequiv]: the maximal cliques do not depend on how the
    graph is stored.

    [CliquesLaws] states these for the extracted functions.

    How it is proved: [r] is a clique, and [p] and [x] together hold the
    vertices adjacent to all of [r]. Then what the search lists from there is
    every maximal clique with [r] and other vertices of [p], once each. A
    clique is listed in the branch of the first of its vertices that is
    added; the later branches do not list it, as that vertex is in [x] by
    then, so not in their cliques. With a pivot [u], a maximal clique has a
    vertex that is not a neighbour of [u]: if all of them were, [u] would be
    adjacent to all of it, and so in it, and then a neighbour of itself.

    The search goes at most as deep as the number of vertices, as each step
    adds one to [r]: [fuel] is their list, and is never used up. *)

module type SetSig = Sigs.SetSig

module type MapSig = Sigs.MapSig

module type ViewSig = Sigs.ViewSig

(** The Bron–Kerbosch algorithm, with sets [S] of vertices and maps [M] from
    them. A clique is listed with the vertex added last first. *)
module BronKerbosch =
 functor (S:SetSig) ->
 functor (M:MapSig with type key = S.elt) ->
 struct
  (** val of_list : S.elt list -> S.t **)

  (** The set of the vertices of [l]. *)
  let of_list l =
    (fun f l a -> List.fold_left  f a l) (fun s x -> S.add x s) l S.empty

  (** val look : 'a1 -> 'a1 M.t -> S.elt -> 'a1 **)

  (** [look d m v]: what [m] has for [v]; [d] if nothing. *)
  let look d m v =
    match M.find_opt v m with
    | Some a -> a
    | None -> d

  (** val succ_sets : S.elt list -> (S.elt -> S.elt list) -> S.t M.t **)

  (** The successors of each vertex, as a set. *)
  let succ_sets vs succs =
    (fun f l a -> List.fold_left  f a l) (fun m v ->
      M.add v (of_list (succs v)) m) vs M.empty

  (** val neighbours_of :
      S.t M.t -> (S.elt -> S.elt list) -> S.elt -> S.t * (S.elt list * int) **)

  (** The neighbours of [v]: its successors that have an edge back, other
      than itself, with [out] the successors of each vertex as a set. As a
      set, as a list, and their number. *)
  let neighbours_of out succs v =
    let s =
      S.remove v
        (of_list
          (List.filter (fun u -> S.mem v (look S.empty out u)) (succs v)))
    in
    let l = S.elements s in (s, (l, (List.length l)))

  (** val neighbours :
      S.elt list -> (S.elt -> S.elt list) -> (S.t * (S.elt list * int)) M.t **)

  (** The neighbours of each vertex. *)
  let neighbours vs succs =
    let out = succ_sets vs succs in
    (fun f l a -> List.fold_left  f a l) (fun m v ->
      M.add v (neighbours_of out succs v) m) vs M.empty

  (** val count : (S.elt -> bool) -> S.elt list -> int **)

  (** The number of vertices of [l] that [f] says yes to. *)
  let count f l =
    (fun f l a -> List.fold_left  f a l) (fun n w ->
      if f w then Stdlib.Int.succ n else n) l 0

  (** val step :
      S.t -> S.elt list -> int -> int -> S.elt list -> S.t -> S.elt list ->
      S.t -> S.t -> S.elt list -> S.elt list * S.elt list **)

  (** [step n l d size p ps x xs gone done]: the next [p] and [x], after
      adding a vertex: those of [p] and [x] that are its neighbours. [n] has
      its neighbours, [l] lists them, and there are [d]; [ps] and [xs] are [p]
      and [x] as sets, [size] their number of vertices, and [done] the
      vertices added before, which have moved from [p] to [x], with [gone]
      their set. It goes through [l] or through [p] and [x], whichever is
      shorter. *)
  let step n l d size p ps x xs gone done0 =
    if (<) size d
    then ((List.filter (fun w -> (&&) (S.mem w n) (Bool.not (S.mem w gone)))
            p),
           (List.append (List.filter (fun w -> S.mem w n) done0)
             (List.filter (fun w -> S.mem w n) x)))
    else ((List.filter (fun w -> (&&) (S.mem w ps) (Bool.not (S.mem w gone)))
            l),
           (List.filter (fun w -> (||) (S.mem w xs) (S.mem w gone)) l))

  (** val branch :
      (S.elt -> S.t -> S.elt list -> S.elt list list -> S.elt list list) ->
      S.elt list -> S.t -> S.elt list -> S.elt list list -> S.elt list list **)

  (** [branch next cands gone done acc]: add each of [cands] in turn, with
      [next]. [done] lists the ones added before, and [gone] is their set:
      they have moved from [p] to [x]. *)
  let rec branch next cands gone done0 acc =
    match cands with
    | [] -> acc
    | v :: cands0 ->
      branch next cands0 (S.add v gone) (v :: done0) (next v gone done0 acc)

  (** val candidates :
      (S.elt -> S.t) -> (S.elt list -> S.t -> S.elt list -> S.elt option) ->
      S.elt list -> S.t -> S.elt list -> S.elt list **)

  (** The vertices of [p] to add: all of them, or, with a pivot [u], those
      that are not neighbours of [u]. [ps] is [p] as a set, and [x] the
      vertices whose cliques are listed. *)
  let candidates nset pivot p ps x =
    match pivot p ps x with
    | Some u ->
      let n = nset u in List.filter (fun v -> Bool.not (S.mem v n)) p
    | None -> p

  (** val expand :
      (S.elt -> S.t) -> (S.elt -> S.elt list * int) -> (S.elt list -> S.t ->
      S.elt list -> S.elt option) -> S.elt list -> S.elt list -> S.elt list
      -> S.elt list -> S.elt list list -> S.elt list list **)

  (** [expand nset nlist pivot fuel r p x acc]: the maximal cliques with [r]
      and other vertices of [p], in front of [acc]. [nset v] is the set of the
      neighbours of [v], and [nlist v] the list of them with their number.
      [fuel] is a list at least as long as [r] can still get: its elements
      are not used, only its length, to show that the search ends. *)
  let rec expand nset nlist pivot fuel r p x acc =
    match p with
    | [] -> (match x with
             | [] -> r :: acc
             | _ :: _ -> acc)
    | _ :: _ ->
      (match fuel with
       | [] -> acc
       | _ :: fuel0 ->
         let ps = of_list p in
         let xs = of_list x in
         let size = (+) (List.length p) (List.length x) in
         branch (fun v gone done0 acc0 ->
           let l = nlist v in
           let px = step (nset v) (fst l) (snd l) size p ps x xs gone done0 in
           expand nset nlist pivot fuel0 (v :: r) (fst px) (snd px) acc0)
           (candidates nset pivot p ps x) S.empty [] acc)

  (** val no_pivot :
      (S.elt -> S.t) -> (S.elt -> S.elt list * int) -> S.elt list -> S.t ->
      S.elt list -> S.elt option **)

  (** No pivot: add every vertex of [p]. *)
  let no_pivot _ _ _ _ _ =
    None

  (** val tomita :
      (S.elt -> S.t) -> (S.elt -> S.elt list * int) -> S.elt list -> S.t ->
      S.elt list -> S.elt option **)

  (** Tomita's pivot: the vertex of [p] or [x] with the most neighbours in
      [p], the first of them if there are several. Each is counted through
      its neighbours or through [p], whichever is shorter. *)
  let tomita nset nlist p ps x =
    let lp = List.length p in
    let score = fun w ->
      let l = nlist w in
      if (<) lp (snd l)
      then count (fun y -> S.mem y (nset w)) p
      else count (fun y -> S.mem y ps) (fst l)
    in
    (match List.append p x with
     | [] -> None
     | u :: us ->
       Some
         (fst
           ((fun f l a -> List.fold_left  f a l) (fun best w ->
             let n = score w in if (<) (snd best) n then (w, n) else best) us
             (u, (score u)))))

  (** val run_with :
      ((S.elt -> S.t) -> (S.elt -> S.elt list * int) -> S.elt list -> S.t ->
      S.elt list -> S.elt option) -> S.elt list -> (S.elt -> S.elt list) ->
      S.elt list list **)

  (** [run_with pivot vs succs]: the maximal cliques of the graph with the
      vertices [vs] and the successors [succs], with the pivots that [pivot]
      picks. *)
  let run_with pivot vs succs =
    let m = neighbours vs succs in
    let nset = fun v -> fst (look (S.empty, ([], 0)) m v) in
    let nlist = fun v -> snd (look (S.empty, ([], 0)) m v) in
    expand nset nlist (pivot nset nlist) vs [] vs [] []

  (** val run : S.elt list -> (S.elt -> S.elt list) -> S.elt list list **)

  (** [run vs succs]: the maximal cliques, with no pivot. *)
  let run vs succs =
    run_with no_pivot vs succs

  (** val run_pivot :
      S.elt list -> (S.elt -> S.elt list) -> S.elt list list **)

  (** [run_pivot vs succs]: the maximal cliques, with Tomita's pivot. *)
  let run_pivot vs succs =
    run_with tomita vs succs
 end

(** The maximal cliques of the graph [G], with sets [S] of its vertices and
    maps [M] from them. From OCaml, use [Clique.Make], which makes the sets
    and the maps from the order in the view. *)
module Cliques =
 functor (S:SetSig) ->
 functor (M:MapSig with type key = S.elt) ->
 functor (G:ViewSig with type elt = S.elt) ->
 struct
  module Run = BronKerbosch(S)(M)

  (** val cliques : 'a1 G.graph -> S.elt list list **)

  (** [cliques g]: the maximal cliques of [g], each once, with no pivot. Two
      vertices are adjacent when each has an edge to the other, as in an
      undirected graph; an edge from a vertex to itself does not count. *)
  let cliques g =
    Run.run (G.vertices_of g) (G.succs_of g)

  (** val cliques_pivot : 'a1 G.graph -> S.elt list list **)

  (** [cliques_pivot g]: the same, with Tomita's pivot. *)
  let cliques_pivot g =
    Run.run_pivot (G.vertices_of g) (G.succs_of g)
 end
