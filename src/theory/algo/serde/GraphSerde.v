(** * Writing a graph out, and reading it back

    A graph is written as a [doc]: the statements of a DOT file, with the
    vertices as text. Printing a [doc] as text, and parsing text into one, is
    left to OCaml (Serde, src/applic/algorithms/serde): this file is about
    what is in the document.
<<
      digraph "g" {            Node "1" []
        "1";                   Node "2" []
        "2";                   Link "1" "2" [("label", "7")]
        "1" -> "2" [label="7"];
      }
>>
    - A vertex is written as its label: [to_label] of a [LabelSig], which
      [of_label] reads back. A weight is the [label] attribute of its edge.
      [LawfulLabelSig] asks that [of_label] read back what [to_label] wrote.
    - [FiniteLabel] makes a lawful label for a type with finitely many
      values, from a printer, such as one from QuickChick's [QCDerive Show],
      and the list of the values. Its laws can be checked by computation.
    - [Make] writes and reads a directed graph, [MakeUndirected] an
      undirected one, which writes each edge once. Attributes for display,
      such as colours, can be given to the graph, each vertex and each edge;
      reading ignores them.
    - [Laws] and [UndirectedLaws] prove that reading what was written gives
      the same graph ([of_to_doc]), for labels that read back, and that what
      is read from any document is well formed ([of_doc_inv]).

    [encode] and [decode] work on lists of vertices and of edges with their
    weights, for any labels: both kinds of graph use them. *)

From Stdlib Require Import List Bool String.
Import ListNotations.
From Fungi.spec      Require Import Graph GraphCons GraphWeight GraphEquiv.
From Fungi.model     Require Import Directed View.
From Fungi.model     Require UGraph.
From Fungi.transform Require Import Convert.
From Fungi.transform Require UndirectedBuild.

(** ** Documents *)

(** An attribute: a key, and its value. *)
Definition attr : Type := string * string.

(** A statement: a vertex, with its attributes, or an edge from [src] to
    [dst], with its attributes. *)
Inductive stmt : Type :=
| Node (id : string) (attrs : list attr)
| Link (src dst : string) (attrs : list attr).

(** A document: whether the graph is directed ([OneWay], [digraph]) or not
    ([TwoWay], [graph]), its name, its attributes and its statements. *)
Record doc : Type := {
  doc_kind  : kind;
  doc_name  : string;
  doc_attrs : list attr;
  doc_stmts : list stmt
}.

(** Why a document could not be read: a vertex or a weight that [of_label]
    does not read. *)
Inductive error : Type :=
| BadVertex (label : string)
| BadWeight (label : string).

(** A value, or why there is none. OCaml's [result]. *)
Inductive result (A E : Type) : Type :=
| Ok  (a : A)
| Err (e : E).
Arguments Ok {A E}. Arguments Err {A E}.

(** ** Labels *)

(** How to write a vertex or a weight as text, and read it back. *)
Module Type LabelSig.
  (** The values. *)
  Parameter t : Type.
  (** [to_label x]: [x] as text. *)
  Parameter to_label : t -> string.
  (** [of_label s]: the value that [s] is the text of, if any. *)
  Parameter of_label : string -> option t.
End LabelSig.

(** [of_label] reads back what [to_label] writes. So [to_label] never writes
    two values the same: two vertices are never one in the file. *)
Module Type LabelLaws (Import L : LabelSig).
  Axiom of_to_label : forall x, of_label (to_label x) = Some x.
End LabelLaws.

Module Type LawfulLabelSig := LabelSig <+ LabelLaws.

(** *** Labels for finite types *)

(** A type with finitely many values: [all] lists them, and [show] prints
    each, as [to_label]. [show] may come from QuickChick's [QCDerive Show]:
    see test/rocq/theory/SerdeLabels.v. *)
Module Type FiniteSig.
  Parameter t    : Type.
  Parameter show : t -> string.
  Parameter all  : list t.
End FiniteSig.

(** Every value is in [all], and no two print the same. For a type of
    constructors without arguments, [intros []; cbn; tauto] proves the
    first, and [apply strings_nodup; vm_compute; reflexivity] the second. *)
Module Type FiniteLaws (Import F : FiniteSig).
  Axiom all_spec   : forall x, In x all.
  Axiom show_nodup : NoDup (map show all).
End FiniteLaws.

Module Type LawfulFiniteSig := FiniteSig <+ FiniteLaws.

(** [nodupb l]: whether [l] has no string twice, as a computation. *)
Fixpoint nodupb (l : list string) : bool :=
  match l with
  | []     => true
  | s :: l => negb (existsb (String.eqb s) l) && nodupb l
  end.

Lemma strings_nodup l : nodupb l = true -> NoDup l.
Proof.
  induction l as [| s l IH]; cbn; intro H; [constructor |].
  apply andb_prop in H as [Hs Hl]. constructor; [| exact (IH Hl)].
  intro Hin. apply negb_true_iff in Hs.
  assert (existsb (String.eqb s) l = true) as E
    by (apply existsb_exists; exists s; split; [exact Hin | apply String.eqb_refl]).
  congruence.
Qed.

(* [f] tells apart the values of a list with no two images the same *)
Lemma nodup_map_inj {A B : Type} (f : A -> B) (l : list A) x y :
  NoDup (map f l) -> In x l -> In y l -> f x = f y -> x = y.
Proof.
  induction l as [| a l IH]; cbn; [contradiction |].
  intro N. inversion N as [| ? ? Ha Nl]; subst.
  intros [<- | Hx] [<- | Hy] E; try reflexivity.
  - exfalso. apply Ha. rewrite E. apply in_map, Hy.
  - exfalso. apply Ha. rewrite <- E. apply in_map, Hx.
  - exact (IH Nl Hx Hy E).
Qed.

(** The label of a finite type: [show], read back by looking for the value
    that prints as the text. Reading takes a pass over [all]. *)
Module FiniteLabel (F : LawfulFiniteSig) <: LawfulLabelSig with Definition t := F.t.
  Definition t : Type := F.t.
  Definition to_label : t -> string := F.show.
  Definition of_label (s : string) : option t := find (fun x => String.eqb (F.show x) s) F.all.

  Lemma of_to_label : forall x, of_label (to_label x) = Some x.
  Proof.
    intro x. unfold of_label, to_label.
    destruct (find (fun y => String.eqb (F.show y) (F.show x)) F.all) as [y|] eqn:E.
    - apply find_some in E as [Hy Hs]. apply String.eqb_eq in Hs.
      f_equal. exact (nodup_map_inj F.show F.all y x F.show_nodup Hy (F.all_spec x) Hs).
    - exfalso. pose proof (find_none _ _ E x (F.all_spec x)) as H. cbn in H.
      rewrite String.eqb_refl in H. discriminate.
  Qed.
End FiniteLabel.

(** ** Writing *)

(** The attribute that holds the weight of an edge. Graphviz shows it next to
    the edge. *)
Definition weight_key : string := "label".
(* kept folded, so that proofs compare it rather than its letters *)
Arguments weight_key : simpl never.

(** [find_attr k l]: the value of the first attribute [k] of [l]. *)
Fixpoint find_attr (k : string) (l : list attr) : option string :=
  match l with
  | []            => None
  | (k', v) :: l  => if String.eqb k k' then Some v else find_attr k l
  end.

(** The attributes [l], but for the weight, which only [weight_attrs] gives. *)
Definition other_attrs (l : list attr) : list attr :=
  filter (fun a => negb (String.eqb weight_key (fst a))) l.

Section Encode.
  Context {V W : Type} (to_v : V -> string) (to_w : W -> string).

  (** The weight of an edge, as an attribute: none if it has no weight. *)
  Definition weight_attrs (ow : option W) : list attr :=
    match ow with
    | Some w => [(weight_key, to_w w)]
    | None   => []
    end.

  (** The statement for a vertex, with the attributes [va] gives it. *)
  Definition node_stmt (va : V -> list attr) (v : V) : stmt := Node (to_v v) (va v).

  (** The statement for an edge, with its weight and the attributes [ea] gives
      it. *)
  Definition link_stmt (ea : V -> V -> option W -> list attr) (e : V * V * option W) : stmt :=
    let '(u, v, ow) := e in Link (to_v u) (to_v v) (weight_attrs ow ++ other_attrs (ea u v ow)).

  (** [encode k name ga va ea vs es]: the document of the vertices [vs] and the
      edges [es], with the attributes [ga] for the graph. *)
  Definition encode (k : kind) (name : string) (ga : list attr)
      (va : V -> list attr) (ea : V -> V -> option W -> list attr)
      (vs : list V) (es : list (V * V * option W)) : doc :=
    {| doc_kind  := k;
       doc_name  := name;
       doc_attrs := ga;
       doc_stmts := map (node_stmt va) vs ++ map (link_stmt ea) es |}.
End Encode.

(** ** Reading *)

Section Decode.
  Context {V W : Type} (of_v : string -> option V) (of_w : string -> option W).

  Definition read_vertex (s : string) : result V error :=
    match of_v s with
    | Some v => Ok v
    | None   => Err (BadVertex s)
    end.

  (** The weight in the attributes, if there is one. *)
  Definition read_weight (l : list attr) : result (option W) error :=
    match find_attr weight_key l with
    | None   => Ok None
    | Some s => match of_w s with
                | Some w => Ok (Some w)
                | None   => Err (BadWeight s)
                end
    end.

  (** An edge, and the edge back if [both]: an undirected edge in a directed
      graph. *)
  Definition expand (both : bool) (e : V * V * option W) : list (V * V * option W) :=
    let '(u, v, ow) := e in
    (u, v, ow) :: (if both then [(v, u, ow)] else []).

  (** The ends of an edge. *)
  Definition ends (e : V * V * option W) : list V := let '(u, v, _) := e in [u; v].

  (** [decode both ss]: the vertices and the edges of the statements [ss]. The
      ends of each edge are vertices too, as in DOT. *)
  Fixpoint decode (both : bool) (ss : list stmt) : result (list V * list (V * V * option W)) error :=
    match ss with
    | [] => Ok ([], [])
    | Node s _ :: ss =>
        match read_vertex s with
        | Err e => Err e
        | Ok v  =>
            match decode both ss with
            | Err e      => Err e
            | Ok (vs, es) => Ok (v :: vs, es)
            end
        end
    | Link s d l :: ss =>
        match read_vertex s, read_vertex d, read_weight l with
        | Err e, _, _ | _, Err e, _ | _, _, Err e => Err e
        | Ok u, Ok v, Ok ow =>
            match decode both ss with
            | Err e      => Err e
            | Ok (vs, es) => Ok (u :: v :: vs, expand both (u, v, ow) ++ es)
            end
        end
    end.
End Decode.

(** ** What is read is what was written *)

Section Roundtrip.
  Context {V W : Type} (to_v : V -> string) (of_v : string -> option V)
          (to_w : W -> string) (of_w : string -> option W)
          (Hv : forall v, of_v (to_v v) = Some v)
          (Hw : forall w, of_w (to_w w) = Some w).

  Lemma find_other k l : String.eqb k weight_key = true -> find_attr k (other_attrs l) = None.
  Proof.
    intro Hk. apply String.eqb_eq in Hk as ->.
    induction l as [| [k v] l IH]; [reflexivity |]. cbn.
    destruct (String.eqb weight_key k) eqn:E; cbn; [exact IH |]. rewrite E. exact IH.
  Qed.

  Lemma read_weight_attrs ow l :
    read_weight of_w (weight_attrs to_w ow ++ other_attrs l) = Ok ow.
  Proof.
    unfold read_weight. destruct ow as [w |]; cbn.
    - rewrite String.eqb_refl, Hw. reflexivity.
    - rewrite (find_other weight_key l (String.eqb_refl _)). reflexivity.
  Qed.

  Lemma decode_app both ss1 ss2 vs1 es1 vs2 es2 :
    decode of_v of_w both ss1 = Ok (vs1, es1) -> decode of_v of_w both ss2 = Ok (vs2, es2) ->
    decode of_v of_w both (ss1 ++ ss2) = Ok (vs1 ++ vs2, es1 ++ es2).
  Proof.
    revert vs1 es1. induction ss1 as [| s ss1 IH]; intros vs1 es1 H1 H2.
    - cbn in H1. injection H1 as <- <-. exact H2.
    - cbn in H1 |- *. destruct s as [s l | s d l].
      + destruct (read_vertex of_v s) as [v | e]; [| discriminate].
        destruct (decode of_v of_w both ss1) as [[vs es] | e] eqn:E; [| discriminate].
        injection H1 as <- <-. rewrite (IH vs es eq_refl H2). reflexivity.
      + destruct (read_vertex of_v s) as [u | e], (read_vertex of_v d) as [v | e'],
                 (read_weight of_w l) as [ow | e'']; try discriminate.
        destruct (decode of_v of_w both ss1) as [[vs es] | e] eqn:E; [| discriminate].
        injection H1 as <- <-. rewrite (IH vs es eq_refl H2), app_assoc. reflexivity.
  Qed.

  (** Reading the document of [vs] and [es] gives [vs], and the ends of the
      edges, and the edges, each both ways if [both]. *)
  Theorem decode_encode both k name ga va ea vs es :
    decode of_v of_w both (doc_stmts (encode to_v to_w k name ga va ea vs es)) =
    Ok (vs ++ flat_map ends es, flat_map (expand both) es).
  Proof.
    cbn. change (flat_map (expand both) es) with ([] ++ flat_map (expand both) es).
    apply decode_app.
    - induction vs as [| v vs IH]; [reflexivity |]. cbn.
      unfold read_vertex. rewrite Hv, IH. reflexivity.
    - induction es as [| [[u v] ow] es IH]; [reflexivity |]. cbn.
      unfold read_vertex. rewrite !Hv, read_weight_attrs, IH. reflexivity.
  Qed.

  Lemma in_expand_false (e : V * V * option W) es : In e (flat_map (expand false) es) <-> In e es.
  Proof.
    rewrite in_flat_map. split.
    - intros ([[u v] ow] & Hin & [<- | []]). exact Hin.
    - intro Hin. exists e. destruct e as [[u v] ow]. split; [exact Hin | left; reflexivity].
  Qed.

  Lemma in_ends (x : V) (es : list (V * V * option W)) : In x (flat_map ends es) <-> exists u v ow, In (u, v, ow) es /\ (x = u \/ x = v).
  Proof.
    rewrite in_flat_map. split.
    - intros ([[u v] ow] & Hin & Hx). exists u, v, ow. cbn in Hx. intuition.
    - intros (u & v & ow & Hin & Hx). exists (u, v, ow). cbn. intuition.
  Qed.
End Roundtrip.

(** ** Directed graphs *)

(** Writing and reading the graphs of [G], with the vertices written by [VL]
    and the weights by [WL]. From OCaml, use [Serde.Make]. *)
Module Make (VL : LabelSig) (WL : LabelSig) (G : DirectedSig with Definition elt := VL.t).

  #[local] Hint Extern 0 (GraphCons _ (G.graph ?W)) =>
    exact (@Build_GraphCons G.elt (G.graph W) (@G.empty W) (@G.add_vertex W) (@G.add_edge W))
    : typeclass_instances.
  #[local] Hint Extern 0 (WeightedCons _ _ (G.graph ?W)) => exact (@G.add_weight W) : typeclass_instances.

  (** [entries g]: the edges of [g], with their weights. *)
  Definition entries (g : G.graph WL.t) : list (G.elt * G.elt * option WL.t) :=
    flat_map (fun u => map (fun v => (u, v, G.weight_of g u v)) (G.succs_of g u)) (G.vertices_of g).

  (** [to_doc name ga va ea g]: the document of [g], named [name], with the
      attributes [ga] for the graph, [va v] for each vertex [v] and
      [ea u v ow] for each edge. An attribute [label] from [ea] is dropped: the
      [label] of an edge is its weight. *)
  Definition to_doc (name : string) (ga : list attr) (va : G.elt -> list attr)
      (ea : G.elt -> G.elt -> option WL.t -> list attr) (g : G.graph WL.t) : doc :=
    encode VL.to_label WL.to_label OneWay name ga va ea (G.vertices_of g) (entries g).

  (** [of_doc d]: the graph of [d], or why it can't be read. An undirected
      document ([TwoWay]) gives each edge both ways. *)
  Definition of_doc (d : doc) : result (G.graph WL.t) error :=
    Eval cbv beta iota delta [build copy_entry copy_vertices gc_empty gc_vertex gc_edge gc_weight] in
    let both := match doc_kind d with OneWay => false | TwoWay => true end in
    match decode VL.of_label WL.of_label both (doc_stmts d) with
    | Err e       => Err e
    | Ok (vs, es) => Ok (build vs es)
    end.
End Make.

Module Laws (VL : LawfulLabelSig) (WL : LawfulLabelSig) (G : DirectedSig with Definition elt := VL.t).
  Include Make VL WL G.
  Module GI := DirectedInstances G.
  Import GI.

  Section Laws.
    Context {dec : DecEq G.elt}.
    Implicit Types (g : G.graph WL.t) (u v : G.elt).

    Lemma in_entries g u v ow :
      G.inv g -> In (u, v, ow) (entries g) <-> edge g u v /\ weight g u v = ow.
    Proof.
      intro Hg. unfold entries. rewrite in_flat_map. split.
      - intros (x & Hx & Hin). apply in_map_iff in Hin as (y & [= -> -> <-] & Hy).
        split; [split; [exact Hx | exact Hy] | reflexivity].
      - intros [[Hu Hv] <-]. exists u. split; [exact Hu |].
        apply in_map_iff. exists v. split; [reflexivity | exact Hv].
    Qed.

    Lemma of_doc_build d vs es :
      decode VL.of_label WL.of_label
        (match doc_kind d with OneWay => false | TwoWay => true end) (doc_stmts d) = Ok (vs, es) ->
      of_doc d = Ok (build vs es : G.graph WL.t).
    Proof. intro H. unfold of_doc. rewrite H. reflexivity. Qed.

    (** What is read from any document is well formed. *)
    Theorem of_doc_inv d g : of_doc d = Ok g -> G.inv g.
    Proof.
      unfold of_doc.
      destruct (decode _ _ _ _) as [[vs es] | e]; [| discriminate]. intros [= <-].
      change (wf (build vs es : G.graph WL.t)). unfold build.
      assert (Hv : forall vs (r : G.graph WL.t), wf r -> wf (copy_vertices vs r)).
      { induction vs0 as [| v vs0 IH]; intros r Hr; [exact Hr |]. apply IH, wf_gc_vertex, Hr. }
      assert (He : forall es (r : G.graph WL.t), wf r -> wf (fold_left copy_entry es r)).
      { induction es0 as [| [[u v] [w |]] es0 IH]; intros r Hr; [exact Hr | |];
          apply IH; [apply wf_gc_weight | apply wf_gc_edge]; exact Hr. }
      apply He, Hv, wf_gc_empty.
    Qed.

    (** Reading the document of [g] gives [g] back, whatever the attributes.
<<
        g  ------- to_doc ------->  .
         \                          |
           \  identity              | of_doc
             \                      v
               ------------------>  ==
>>
*)
    Theorem of_to_doc name ga va ea g :
      G.inv g -> exists g', of_doc (to_doc name ga va ea g) = Ok g' /\ G.inv g' /\ wequiv g g'.
    Proof.
      intro Hg. eexists. split.
      - apply of_doc_build. unfold to_doc.
        apply (decode_encode _ _ _ _ VL.of_to_label WL.of_to_label).
      - apply (build_spec (G2 := G.graph WL.t) g).
        + exact Hg.
        + intro x. rewrite in_app_iff, (in_ends x (entries g)). split.
          * intros [Hx | (u & v & ow & Hin & [-> | ->])]; [exact Hx | |];
              apply (in_entries g u v ow Hg) in Hin as [He _];
              [exact (edge_vertex_l g u v He) | exact (edge_vertex_r g u v Hg He)].
          * intro Hx. left. exact Hx.
        + intros u v ow. rewrite in_expand_false. apply in_entries, Hg.
    Qed.
  End Laws.
End Laws.

(** ** Undirected graphs *)

(** Writing and reading the graphs of [U]: each edge is written once. From
    OCaml, use [Serde.Make_undirected]. *)
Module MakeUndirected (VL : LabelSig) (WL : LabelSig)
                      (U : UGraph.UndirectedSig with Definition elt := VL.t).

  #[local] Hint Extern 0 (GraphCons _ (U.graph ?W)) =>
    exact (@Build_GraphCons U.elt (U.graph W) (@U.empty W) (@U.add_vertex W) (@U.add_edge W))
    : typeclass_instances.
  #[local] Hint Extern 0 (WeightedCons _ _ (U.graph ?W)) => exact (@U.add_weight W) : typeclass_instances.

  (** [entries g]: the edges of [g], each once, with their weights. *)
  Definition entries (g : U.graph WL.t) : list (U.elt * U.elt * option WL.t) :=
    map (fun e => (fst e, snd e, U.weight_of g (fst e) (snd e))) (U.edges_of g).

  (** [to_doc name ga va ea g]: the document of [g], as in [Make]. *)
  Definition to_doc (name : string) (ga : list attr) (va : U.elt -> list attr)
      (ea : U.elt -> U.elt -> option WL.t -> list attr) (g : U.graph WL.t) : doc :=
    encode VL.to_label WL.to_label TwoWay name ga va ea (U.vertices_of g) (entries g).

  (** [of_doc d]: the graph of [d], or why it can't be read. In a directed
      document ([OneWay]), [u -> v] and [v -> u] are the same edge. *)
  Definition of_doc (d : doc) : result (U.graph WL.t) error :=
    Eval cbv beta iota delta [build copy_entry copy_vertices gc_empty gc_vertex gc_edge gc_weight] in
    match decode VL.of_label WL.of_label false (doc_stmts d) with
    | Err e       => Err e
    | Ok (vs, es) => Ok (build vs es)
    end.
End MakeUndirected.

Module UndirectedLaws (VL : LawfulLabelSig) (WL : LawfulLabelSig)
                      (U : UGraph.UndirectedSig with Definition elt := VL.t).
  Include MakeUndirected VL WL U.
  Module UB := UndirectedBuild.Laws U.
  Import UB UB.UI.

  Section Laws.
    Context {dec : DecEq U.elt}.
    Implicit Types (g : U.graph WL.t) (u v : U.elt).

    Lemma in_entries g u v ow :
      In (u, v, ow) (entries g) <-> In (u, v) (U.edges_of g) /\ U.weight_of g u v = ow.
    Proof.
      unfold entries. rewrite in_map_iff. split.
      - intros ([x y] & [= -> -> <-] & Hin). auto.
      - intros [Hin <-]. exists (u, v). auto.
    Qed.

    (** Reading the document of [g] gives [g] back, whatever the attributes. *)
    Theorem of_to_doc name ga va ea g :
      exists g', of_doc (to_doc name ga va ea g) = Ok g' /\ wequiv g g'.
    Proof.
      eexists. split.
      - unfold of_doc, to_doc.
        rewrite (decode_encode _ _ _ _ VL.of_to_label WL.of_to_label). reflexivity.
      - change (wequiv g (build (U.vertices_of g ++ flat_map ends (entries g))
                               (flat_map (expand false) (entries g)) : U.graph WL.t)).
        apply build_spec.
        + intro x. rewrite in_app_iff, (in_ends x (entries g)). split.
          * intros [Hx | (u & v & ow & Hin & Hx)]; [exact Hx |].
            apply in_entries in Hin as [Hin _].
            assert (He : U.has_edge g u v = true) by (apply U.edges_of_spec; auto).
            apply U.has_edge_vertex in He as [Hu Hv]. apply vertex_iff.
            destruct Hx as [-> | ->]; assumption.
          * intro Hx. left. exact Hx.
        + intros u v ow. rewrite in_expand_false, in_entries. intros [Hin <-].
          split; [apply edge_iff, U.edges_of_spec; auto | reflexivity].
        + intros u v He. apply edge_iff, U.edges_of_spec in He as [Hin | Hin].
          * exists (U.weight_of g u v). left. rewrite in_expand_false. apply in_entries. auto.
          * exists (U.weight_of g v u). right. rewrite in_expand_false. apply in_entries. auto.
        + intros u v He. split.
          * apply edge_iff. rewrite U.has_edge_sym. apply edge_iff, He.
          * cbn. apply U.weight_of_sym.
    Qed.
  End Laws.
End UndirectedLaws.
