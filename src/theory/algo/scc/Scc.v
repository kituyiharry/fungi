(** * Strongly connected components, over a view of a graph

    Tarjan's algorithm (Tarjan.v) and Kosaraju's (Kosaraju.v), over the view
    of a graph (model/View.v), giving the same thing: the strongly connected
    components, each as the list of its vertices, in a topological order:
    an edge goes from a component to the same one or to one after it.

    With them:
    - [index cs]: for each vertex, the position of its component in [cs],
      from 0;
    - [condense g cs]: the edges between components, as pairs of positions
      [(i, j)]: the graph of the components, which has no cycle. A pair
      comes once for each edge of [g] between the two, so it may come more
      than once.

    - [Components] is the code, extracted to OCaml.
    - [ComponentsLaws] proves it, for every graph [g] that keeps the laws of
      the view:
      - [tarjan_spec], [kosaraju_spec]: each gives the [components] of [g]
        (Strong.v): two vertices are in the same list exactly when each
        reaches the other ([components_spec]);
      - [agree]: they give the same components, each with the same vertices,
        maybe in another order;
      - [index_spec]: [index] gives the position of the component of a
        vertex;
      - [condense_spec], [condense_forward]: [condense] has the pair [(i, j)]
        exactly when an edge goes from component [i] to another, [j]; and
        then [i < j].

    An undirected graph holds each edge as two arcs, one each way: its
    components are its connected components. *)

From Stdlib Require Import List Arith Lia Permutation.
Import ListNotations.
From Fungi.spec  Require Import Graph GraphEquiv.
From Fungi.model Require Import Sigs View.
From Fungi.algo.scc Require Export Strong.
From Fungi.algo.scc Require Kosaraju Tarjan.

(* no induction principles: they would be extracted *)
#[local] Unset Elimination Schemes.

(** ** The code *)

(** The components of the graphs of [G], with sets [S] and maps [M] of its
    vertices. From OCaml, use [Scc.Make]. *)
Module Components (S : SetSig) (M : MapSig with Definition key := S.elt)
    (G : ViewSig with Definition elt := S.elt).
  Module K := Kosaraju.Kosaraju S M.
  Module T := Tarjan.Tarjan S M.

  (** [tarjan g]: the strongly connected components of [g], in a
      topological order, by Tarjan's algorithm. *)
  Definition tarjan {W : Type} (g : G.graph W) : list (list S.elt) :=
    T.tarjan (G.vertices_of g) (G.succs_of g).

  (** [kosaraju g]: the same, by Kosaraju's algorithm. *)
  Definition kosaraju {W : Type} (g : G.graph W) : list (list S.elt) :=
    K.kosaraju (G.vertices_of g) (G.succs_of g).

  (** [m] with each vertex of [c] at [i]. *)
  Definition add_all (i : nat) (m : M.t nat) (c : list S.elt) : M.t nat :=
    fold_left (fun m x => M.add x i m) c m.

  (** [index cs]: each vertex at the position of its list in [cs], from 0. *)
  Definition index (cs : list (list S.elt)) : M.t nat :=
    fst (fold_left (fun acc c => (add_all (snd acc) (fst acc) c, S (snd acc))) cs (M.empty, 0)).

  (** The pairs [(i, j)] for the edges from [x], at [i], to a vertex in
      another list, at [j]. *)
  Definition out_pairs (ix : M.t nat) (i : nat) (ys : list S.elt) : list (nat * nat) :=
    fold_right (fun y acc => match M.find_opt y ix with
                             | Some j => if Init.Nat.eqb i j then acc else (i, j) :: acc
                             | None   => acc
                             end) [] ys.

  (** [condense g cs]: a pair [(i, j)] for each edge of [g] from a vertex at
      [i] to one at another position [j], with [ix = index cs]. *)
  Definition condense {W : Type} (g : G.graph W) (ix : M.t nat) : list (nat * nat) :=
    flat_map (fun x => match M.find_opt x ix with
                       | Some i => out_pairs ix i (G.succs_of g x)
                       | None   => []
                       end) (G.vertices_of g).
End Components.

(** ** It is right *)

Module ComponentsLaws (S : SetSig) (M : MapSig with Definition key := S.elt)
    (G : LawfulViewSig with Definition elt := S.elt).
  Include Components S M G.
  Module KL := Kosaraju.KosarajuLaws S M.
  Module TL := Tarjan.TarjanLaws S M.

  (* The spec's view of [G]. *)
  Module I := ViewInstances G.
  Import I.
  Module SF := SetFacts S.

  (** *** The index *)

  Lemma find_add_all i c m x :
    M.find_opt x (add_all i m c) = if in_dec SF.eq_dec x c then Some i else M.find_opt x m.
  Proof.
    unfold add_all. revert m. induction c as [| y c IH]; intro m; cbn [fold_left].
    - destruct (in_dec SF.eq_dec x []) as [[] | _]. reflexivity.
    - rewrite IH. destruct (in_dec SF.eq_dec x c) as [Hx | Hx];
        destruct (in_dec SF.eq_dec x (y :: c)) as [Hy | Hy].
      + reflexivity.
      + exfalso. apply Hy. now right.
      + destruct Hy as [-> | Hy]; [apply M.find_add_eq | contradiction].
      + rewrite (M.find_add_neq _ x y); [reflexivity |]. intros ->. apply Hy. now left.
  Qed.

  Lemma index_fold cs : forall m i0, NoDup (concat cs) -> forall x,
    (forall k c, nth_error cs k = Some c -> In x c ->
       M.find_opt x (fst (fold_left (fun acc c => (add_all (snd acc) (fst acc) c, S (snd acc))) cs (m, i0)))
       = Some (i0 + k)) /\
    (~ In x (concat cs) ->
       M.find_opt x (fst (fold_left (fun acc c => (add_all (snd acc) (fst acc) c, S (snd acc))) cs (m, i0)))
       = M.find_opt x m).
  Proof.
    induction cs as [| c cs IH]; intros m i0 Hn x; cbn [fold_left fst snd].
    { split; [intros [| k] c' E; discriminate | reflexivity]. }
    cbn [concat] in Hn. pose proof (NoDup_app_remove_l _ _ Hn) as Hn'.
    destruct (IH (add_all i0 m c) (S i0) Hn' x) as [IH1 IH2]. split.
    - intros [| k] c' E Hx; cbn in E.
      + injection E as <-. rewrite IH2.
        * rewrite find_add_all. destruct (in_dec SF.eq_dec x c) as [_ | Hn0]; [f_equal; lia | contradiction].
        * exact (nodup_app_apart c (concat cs) x Hn Hx).
      + rewrite (IH1 k c' E Hx). f_equal. lia.
    - intro Hx. rewrite IH2 by (intro H; apply Hx; cbn; apply in_app_iff; now right).
      rewrite find_add_all. destruct (in_dec SF.eq_dec x c) as [Hc | _]; [| reflexivity].
      exfalso. apply Hx. cbn. apply in_app_iff. now left.
  Qed.

  (** [index cs] gives each vertex the position of its list. *)
  Theorem index_spec cs x k : NoDup (concat cs) ->
    M.find_opt x (index cs) = Some k <-> exists c, nth_error cs k = Some c /\ In x c.
  Proof.
    intro Hn. destruct (index_fold cs M.empty 0 Hn x) as [H1 H2]. unfold index. split.
    - intro E. destruct (in_dec SF.eq_dec x (concat cs)) as [Hx | Hx].
      + apply in_concat in Hx as (c & Hc & Hxc). apply In_nth_error in Hc as [k' Ek'].
        rewrite (H1 k' c Ek' Hxc) in E. injection E as <-. exists c. split; [exact Ek' | exact Hxc].
      + rewrite (H2 Hx), M.find_empty in E. discriminate.
    - intros (c & Ec & Hx). rewrite (H1 k c Ec Hx). reflexivity.
  Qed.

  (** A vertex in no list has no position. *)
  Theorem index_none cs x : NoDup (concat cs) ->
    M.find_opt x (index cs) = None <-> ~ In x (concat cs).
  Proof.
    intro Hn. destruct (index_fold cs M.empty 0 Hn x) as [H1 H2]. unfold index. split.
    - intros E Hx. apply in_concat in Hx as (c & Hc & Hxc). apply In_nth_error in Hc as [k Ek].
      rewrite (H1 k c Ek Hxc) in E. discriminate.
    - intro Hx. rewrite (H2 Hx). apply M.find_empty.
  Qed.

  (** *** The edges between components *)

  Lemma in_out_pairs ix i ys a b :
    In (a, b) (out_pairs ix i ys) <-> a = i /\ i <> b /\ exists y, In y ys /\ M.find_opt y ix = Some b.
  Proof.
    induction ys as [| y ys IH]; cbn.
    - split; [intros [] | intros (_ & _ & y & [] & _)].
    - destruct (M.find_opt y ix) as [j |] eqn:Ey.
      + destruct (Nat.eqb_spec i j) as [-> | Hne].
        * rewrite IH. split.
          -- intros (-> & Hb & y' & Hy' & E'). split; [reflexivity |]. split; [exact Hb |]. eauto.
          -- intros (-> & Hb & y' & [<- | Hy'] & E'); [congruence |]. split; [reflexivity |]. eauto.
        * cbn. rewrite IH. split.
          -- intros [[= <- <-] | (-> & Hb & y' & Hy' & E')]; [split; [reflexivity |]; split; [exact Hne | eauto] |].
             split; [reflexivity |]. split; [exact Hb |]. eauto.
          -- intros (-> & Hb & y' & [<- | Hy'] & E').
             ++ left. rewrite Ey in E'. injection E' as <-. reflexivity.
             ++ right. split; [reflexivity |]. split; [exact Hb |]. eauto.
      + rewrite IH. split.
        * intros (-> & Hb & y' & Hy' & E'). split; [reflexivity |]. split; [exact Hb |]. eauto.
        * intros (-> & Hb & y' & [<- | Hy'] & E'); [congruence |]. split; [reflexivity |]. split; [exact Hb |]. eauto.
  Qed.

  Section Laws.
    Context {W : Type}.
    Implicit Types (g : G.graph W) (cs : list (list S.elt)).

    (** Tarjan's algorithm gives the strongly connected components. *)
    Theorem tarjan_spec g : G.inv g -> components g (tarjan g).
    Proof.
      intro Hwf. replace (tarjan g) with (TL.tarjan (vertices g) (succs g)) by reflexivity.
      exact (TL.tarjan_spec g Hwf).
    Qed.

    (** So does Kosaraju's. *)
    Theorem kosaraju_spec g : G.inv g -> components g (kosaraju g).
    Proof.
      intro Hwf. replace (kosaraju g) with (KL.kosaraju (vertices g) (succs g)) by reflexivity.
      exact (KL.kosaraju_spec g Hwf).
    Qed.

    (** They give the same components. *)
    Theorem agree g : G.inv g ->
      forall c, In c (tarjan g) -> exists c', In c' (kosaraju g) /\ Permutation c c'.
    Proof.
      intro Hwf. exact (components_unique g _ _ Hwf (tarjan_spec g Hwf) (kosaraju_spec g Hwf)).
    Qed.

    (** [condense] has a pair for each edge between two components. *)
    Theorem condense_spec g cs i j : NoDup (concat cs) ->
      In (i, j) (condense g (index cs)) <->
      i <> j /\ exists x y, edge g x y /\ M.find_opt x (index cs) = Some i /\
                            M.find_opt y (index cs) = Some j.
    Proof.
      intro Hn. unfold condense. rewrite in_flat_map. split.
      - intros (x & Hx & Hin). destruct (M.find_opt x (index cs)) as [i' |] eqn:Ex; [| destruct Hin].
        apply in_out_pairs in Hin as (-> & Hij & y & Hy & Ey).
        split; [exact Hij |]. exists x, y. split; [split; [exact Hx | exact Hy] |]. auto.
      - intros (Hij & x & y & [Hx Hy] & Ex & Ey). exists x. split; [exact Hx |].
        rewrite Ex. apply in_out_pairs. split; [reflexivity |]. split; [exact Hij |]. eauto.
    Qed.

    (** With the components, an edge goes from a position to the same or a
        later one. *)
    Lemma edge_index g cs x y i j : components g cs -> edge g x y ->
      M.find_opt x (index cs) = Some i -> M.find_opt y (index cs) = Some j -> i <= j.
    Proof.
      intros Hc Hxy Ex Ey. pose proof (comp_nodup g cs Hc) as Hn.
      apply (index_spec cs x i Hn) in Ex as (c & Ec & Hxc).
      destruct (nth_error_split cs i Ec) as (c1 & c2 & E & Hlen).
      destruct (comp_forward g cs Hc c1 c c2 E x y Hxc Hxy) as [Hy | Hy].
      - assert (Ei : M.find_opt y (index cs) = Some i) by (apply (index_spec cs y i Hn); eauto).
        rewrite Ei in Ey. injection Ey as <-. lia.
      - apply in_concat in Hy as (c' & Hc' & Hyc'). apply In_nth_error in Hc' as [k Ek].
        assert (Ej : nth_error cs (S i + k) = Some c').
        { rewrite E, nth_error_app2 by lia. subst i. replace (S (length c1) + k - length c1) with (S k) by lia.
          exact Ek. }
        assert (Ey' : M.find_opt y (index cs) = Some (S i + k)) by (apply (index_spec cs y _ Hn); eauto).
        rewrite Ey' in Ey. injection Ey as <-. lia.
    Qed.

    (** So the pairs of [condense] go forward: the graph of the components
        has no cycle. *)
    Theorem condense_forward g cs i j : components g cs ->
      In (i, j) (condense g (index cs)) -> i < j.
    Proof.
      intros Hc Hin. apply (condense_spec g cs i j (comp_nodup g cs Hc)) in Hin
        as (Hij & x & y & Hxy & Ex & Ey).
      pose proof (edge_index g cs x y i j Hc Hxy Ex Ey). lia.
    Qed.
  End Laws.
End ComponentsLaws.
