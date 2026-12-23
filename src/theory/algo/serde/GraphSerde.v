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
    - [to_doc_clustered] writes the same, with the vertices of each cluster,
      and the edges between them, in a subgraph: [Group]. Graphviz draws a
      box around each whose name starts with [cluster]. Reading flattens the
      groups, and gives the same graph back ([of_to_doc_clustered]).

    [encode] and [decode] work on lists of vertices and of edges with their
    weights, for any labels: both kinds of graph use them. *)

From Stdlib Require Import List Bool String Permutation.
Import ListNotations.
From Fungi.spec      Require Import Graph GraphCons GraphWeight GraphEquiv.
From Fungi.model     Require Import Directed View.
From Fungi.model     Require UGraph.
From Fungi.transform Require Import Convert.
From Fungi.transform Require UndirectedBuild.

(** ** Documents *)

(** An attribute: a key, and its value. *)
Definition attr : Type := string * string.

(** A statement: a vertex, with its attributes; an edge from [src] to [dst],
    with its attributes; or a subgraph, with its name, its attributes and its
    statements. *)
Inductive stmt : Type :=
| Node (id : string) (attrs : list attr)
| Link (src dst : string) (attrs : list attr)
| Group (id : string) (attrs : list attr) (body : list stmt).

(** [flat1 s]: the vertices and edges of [s], out of its subgraphs. *)
Fixpoint flat1 (s : stmt) : list stmt :=
  match s with
  | Group _ _ body => flat_map flat1 body
  | s              => [s]
  end.

(** [flatten ss]: the statements [ss], out of their subgraphs, in order. *)
Definition flatten (ss : list stmt) : list stmt := flat_map flat1 ss.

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

(** *** Clusters *)

(** Whether the statement [p] is in cluster [i]. *)
Definition in_cluster (i : nat) (p : option nat * stmt) : bool :=
  match fst p with
  | Some j => Init.Nat.eqb i j
  | None   => false
  end.

(** The first cluster of [ps]. *)
Fixpoint first_cluster (ps : list (option nat * stmt)) : option nat :=
  match ps with
  | []                => None
  | (Some i, _) :: _  => Some i
  | (None, _) :: ps   => first_cluster ps
  end.

(** [gather fuel cn ca ps]: the statements of [ps], each with its cluster,
    if any: those of each cluster [i] in a [Group] named [cn i] with the
    attributes [ca i], in the order of their first statement, and then the
    others. [fuel] is as long as [ps], or longer: each group takes one. *)
Fixpoint gather {A : Type} (fuel : list A) (cn : nat -> string) (ca : nat -> list attr)
    (ps : list (option nat * stmt)) : list stmt :=
  match fuel with
  | []        => map snd ps
  | _ :: fuel =>
      match first_cluster ps with
      | None   => map snd ps
      | Some i => Group (cn i) (ca i) (map snd (filter (in_cluster i) ps))
                  :: gather fuel cn ca (filter (fun p => negb (in_cluster i p)) ps)
      end
  end.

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

  (** The cluster of an edge: that of its ends, if they are in the same. *)
  Definition edge_cluster (cl : V -> option nat) (e : V * V * option W) : option nat :=
    let '(u, v, _) := e in
    match cl u, cl v with
    | Some i, Some j => if Init.Nat.eqb i j then Some i else None
    | _, _           => None
    end.

  (** [encode_clustered k name ga va ea cl cn ca vs es]: the document of
      [encode k name ga va ea vs es], with the vertices [v] of each cluster
      [i], [cl v = Some i], and the edges between two of them, in a [Group]
      named [cn i] with the attributes [ca i]. *)
  Definition encode_clustered (k : kind) (name : string) (ga : list attr)
      (va : V -> list attr) (ea : V -> V -> option W -> list attr)
      (cl : V -> option nat) (cn : nat -> string) (ca : nat -> list attr)
      (vs : list V) (es : list (V * V * option W)) : doc :=
    let ps := map (fun v => (cl v, node_stmt va v)) vs ++
              map (fun e => (edge_cluster cl e, link_stmt ea e)) es in
    {| doc_kind  := k;
       doc_name  := name;
       doc_attrs := ga;
       doc_stmts := gather ps cn ca ps |}.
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
      ends of each edge are vertices too, as in DOT. It skips subgraphs:
      [flatten] them first. *)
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
    | Group _ _ _ :: ss => decode both ss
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
    - cbn in H1 |- *. destruct s as [s l | s d l | i l b].
      + destruct (read_vertex of_v s) as [v | e]; [| discriminate].
        destruct (decode of_v of_w both ss1) as [[vs es] | e] eqn:E; [| discriminate].
        injection H1 as <- <-. rewrite (IH vs es eq_refl H2). reflexivity.
      + destruct (read_vertex of_v s) as [u | e], (read_vertex of_v d) as [v | e'],
                 (read_weight of_w l) as [ow | e'']; try discriminate.
        destruct (decode of_v of_w both ss1) as [[vs es] | e] eqn:E; [| discriminate].
        injection H1 as <- <-. rewrite (IH vs es eq_refl H2), app_assoc. reflexivity.
      + exact (IH vs1 es1 H1 H2).
  Qed.

  (** The statements of a document have no subgraphs: [flatten] leaves them. *)
  Lemma flatten_flat ss : (forall s, In s ss -> flat1 s = [s]) -> flatten ss = ss.
  Proof.
    induction ss as [| s ss IH]; intro H; [reflexivity |].
    unfold flatten. cbn. fold (flatten ss).
    rewrite (H s (or_introl eq_refl)), IH by (intros t Ht; apply H; now right). reflexivity.
  Qed.

  Lemma flatten_encode k name ga va ea vs es :
    flatten (doc_stmts (encode to_v to_w k name ga va ea vs es)) =
    doc_stmts (encode to_v to_w k name ga va ea vs es).
  Proof.
    apply flatten_flat. intros s Hs. cbn in Hs. apply in_app_iff in Hs as [Hs | Hs];
      apply in_map_iff in Hs as (x & <- & _); [reflexivity |].
    destruct x as [[u v] ow]. reflexivity.
  Qed.

  (** One statement, read. *)
  Definition decode1 (both : bool) (s : stmt) : result (list V * list (V * V * option W)) error :=
    match s with
    | Node s _ =>
        match read_vertex of_v s with
        | Err e => Err e
        | Ok v  => Ok ([v], [])
        end
    | Link s d l =>
        match read_vertex of_v s, read_vertex of_v d, read_weight of_w l with
        | Err e, _, _ | _, Err e, _ | _, _, Err e => Err e
        | Ok u, Ok v, Ok ow => Ok ([u; v], expand both (u, v, ow))
        end
    | Group _ _ _ => Ok ([], [])
    end.

  Lemma decode_cons both s ss :
    decode of_v of_w both (s :: ss) =
    match decode1 both s with
    | Err e => Err e
    | Ok (vs1, es1) =>
        match decode of_v of_w both ss with
        | Err e => Err e
        | Ok (vs2, es2) => Ok (vs1 ++ vs2, es1 ++ es2)
        end
    end.
  Proof.
    destruct s as [s l | s d l | i l b]; cbn.
    - destruct (read_vertex of_v s); [| reflexivity].
      destruct (decode of_v of_w both ss) as [[vs es] | e]; reflexivity.
    - destruct (read_vertex of_v s), (read_vertex of_v d), (read_weight of_w l); try reflexivity.
      all: destruct (decode of_v of_w both ss) as [[vs es] | e]; reflexivity.
    - destruct (decode of_v of_w both ss) as [[vs es] | e]; reflexivity.
  Qed.

  (** Statements in another order are read as the same vertices and edges, in
      another order. *)
  Lemma decode_perm both ss ss' : Permutation ss ss' -> forall vs es,
    decode of_v of_w both ss = Ok (vs, es) ->
    exists vs' es', decode of_v of_w both ss' = Ok (vs', es') /\
                    Permutation vs vs' /\ Permutation es es'.
  Proof.
    induction 1 as [| x l l' Hp IH | x y l | l l' l'' H1 IH1 H2 IH2]; intros vs es Hd.
    - exists vs, es. auto.
    - rewrite decode_cons in Hd |- *.
      destruct (decode1 both x) as [[v1 e1] | e]; [| discriminate].
      destruct (decode of_v of_w both l) as [[v2 e2] | e] eqn:E; [| discriminate].
      injection Hd as <- <-. destruct (IH v2 e2 eq_refl) as (v3 & e3 & -> & Pv & Pe).
      exists (v1 ++ v3), (e1 ++ e3). split; [reflexivity |].
      split; apply Permutation_app_head; assumption.
    - rewrite !decode_cons in Hd. rewrite !decode_cons.
      destruct (decode1 both y) as [[vy ey] | e]; [| discriminate].
      destruct (decode1 both x) as [[vx ex] | e]; [| discriminate].
      destruct (decode of_v of_w both l) as [[vl el] | e]; [| discriminate].
      injection Hd as <- <-. eexists _, _. split; [reflexivity |].
      split; apply Permutation_app_swap_app.
    - destruct (IH1 vs es Hd) as (v1 & e1 & Hd1 & P1 & Q1).
      destruct (IH2 v1 e1 Hd1) as (v2 & e2 & Hd2 & P2 & Q2).
      exists v2, e2. split; [exact Hd2 |]. split; eapply Permutation_trans; eassumption.
  Qed.

  Lemma filter_perm {A : Type} (f : A -> bool) l :
    Permutation l (filter f l ++ filter (fun x => negb (f x)) l).
  Proof.
    induction l as [| x l IH]; [constructor |]. cbn.
    destruct (f x); cbn.
    - constructor. exact IH.
    - apply Permutation_cons_app. exact IH.
  Qed.

  (** Gathering the statements into clusters only moves them. *)
  Lemma gather_perm {A : Type} (fuel : list A) cn ca ps :
    (forall p, In p ps -> flat1 (snd p) = [snd p]) ->
    Permutation (flatten (gather fuel cn ca ps)) (map snd ps).
  Proof.
    revert ps. induction fuel as [| a fuel IH]; intros ps Hps; cbn.
    - rewrite flatten_flat; [reflexivity |].
      intros s Hs. apply in_map_iff in Hs as (p & <- & Hp). exact (Hps p Hp).
    - destruct (first_cluster ps) as [i |].
      + unfold flatten. cbn. fold (flatten (map snd (filter (in_cluster i) ps))).
        fold (flatten (gather fuel cn ca (filter (fun p => negb (in_cluster i p)) ps))).
        rewrite flatten_flat.
        2: { intros s Hs. apply in_map_iff in Hs as (p & <- & Hp).
             apply filter_In in Hp as [Hp _]. exact (Hps p Hp). }
        eapply Permutation_trans.
        * apply Permutation_app_head, IH.
          intros p Hp. apply filter_In in Hp as [Hp _]. exact (Hps p Hp).
        * rewrite <- map_app. apply Permutation_map, Permutation_sym, filter_perm.
      + rewrite flatten_flat; [reflexivity |].
        intros s Hs. apply in_map_iff in Hs as (p & <- & Hp). exact (Hps p Hp).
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

  (** Reading the clustered document of [vs] and [es] gives the same as the
      plain one, in another order. *)
  Theorem decode_encode_clustered both k name ga va ea cl cn ca vs es :
    exists vs' es',
      decode of_v of_w both (flatten (doc_stmts (encode_clustered to_v to_w k name ga va ea cl cn ca vs es)))
        = Ok (vs', es') /\
      Permutation (vs ++ flat_map ends es) vs' /\ Permutation (flat_map (expand both) es) es'.
  Proof.
    cbn [doc_stmts encode_clustered].
    set (ps := map (fun v => (cl v, node_stmt to_v va v)) vs ++
               map (fun e => (edge_cluster cl e, link_stmt to_v to_w ea e)) es).
    assert (Hs : map snd ps = doc_stmts (encode to_v to_w k name ga va ea vs es)).
    { subst ps. cbn. rewrite map_app, !map_map. reflexivity. }
    apply (decode_perm both (doc_stmts (encode to_v to_w k name ga va ea vs es))).
    - rewrite <- Hs. apply Permutation_sym, gather_perm.
      intros p Hp. subst ps. apply in_app_iff in Hp as [Hp | Hp];
        apply in_map_iff in Hp as (x & <- & _); [reflexivity |].
      destruct x as [[u v] ow]. reflexivity.
    - apply decode_encode.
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

  (** [to_doc_clustered name ga va ea cl cn ca g]: [to_doc name ga va ea g],
      with the vertices [v] of each cluster [i], [cl v = Some i], and the
      edges between two of them, in a [Group] named [cn i] with the
      attributes [ca i]. The groups come in the order of their first vertex,
      and then the vertices in none and the other edges. *)
  Definition to_doc_clustered (name : string) (ga : list attr) (va : G.elt -> list attr)
      (ea : G.elt -> G.elt -> option WL.t -> list attr)
      (cl : G.elt -> option nat) (cn : nat -> string) (ca : nat -> list attr)
      (g : G.graph WL.t) : doc :=
    encode_clustered VL.to_label WL.to_label OneWay name ga va ea cl cn ca (G.vertices_of g) (entries g).

  (** [of_doc d]: the graph of [d], or why it can't be read. An undirected
      document ([TwoWay]) gives each edge both ways. The statements in
      subgraphs count as if they were outside. *)
  Definition of_doc (d : doc) : result (G.graph WL.t) error :=
    Eval cbv beta iota delta [build copy_entry copy_vertices gc_empty gc_vertex gc_edge gc_weight] in
    let both := match doc_kind d with OneWay => false | TwoWay => true end in
    match decode VL.of_label WL.of_label both (flatten (doc_stmts d)) with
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
        (match doc_kind d with OneWay => false | TwoWay => true end) (flatten (doc_stmts d)) = Ok (vs, es) ->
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

    (* a document that reads as the vertices and edges of [g], in any order *)
    Lemma of_doc_perm d g vs es : G.inv g -> doc_kind d = OneWay ->
      decode VL.of_label WL.of_label false (flatten (doc_stmts d)) = Ok (vs, es) ->
      Permutation (G.vertices_of g ++ flat_map ends (entries g)) vs ->
      Permutation (flat_map (expand false) (entries g)) es ->
      exists g', of_doc d = Ok g' /\ G.inv g' /\ wequiv g g'.
    Proof.
      intros Hg Hk Hd Pv Pe.
      assert (Iv : forall x, In x vs <-> In x (G.vertices_of g ++ flat_map ends (entries g)))
        by (intro x; split; apply Permutation_in; [apply Permutation_sym |]; assumption).
      assert (Ie : forall e, In e es <-> In e (flat_map (expand false) (entries g)))
        by (intro e; split; apply Permutation_in; [apply Permutation_sym |]; assumption).
      eexists. split.
      - apply of_doc_build. rewrite Hk. exact Hd.
      - apply (build_spec (G2 := G.graph WL.t) g).
        + exact Hg.
        + intro x. rewrite Iv, in_app_iff, (in_ends x (entries g)). split.
          * intros [Hx | (u & v & ow & Hin & [-> | ->])]; [exact Hx | |];
              apply (in_entries g u v ow Hg) in Hin as [He _];
              [exact (edge_vertex_l g u v He) | exact (edge_vertex_r g u v Hg He)].
          * intro Hx. left. exact Hx.
        + intros u v ow. rewrite Ie, in_expand_false. apply in_entries, Hg.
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
      intro Hg. apply (of_doc_perm (to_doc name ga va ea g) g
        (G.vertices_of g ++ flat_map ends (entries g)) (flat_map (expand false) (entries g)) Hg eq_refl);
        [| reflexivity | reflexivity].
      unfold to_doc. rewrite flatten_encode.
      apply (decode_encode _ _ _ _ VL.of_to_label WL.of_to_label).
    Qed.

    (** The same with clusters: they are only for display. *)
    Theorem of_to_doc_clustered name ga va ea cl cn ca g :
      G.inv g -> exists g', of_doc (to_doc_clustered name ga va ea cl cn ca g) = Ok g' /\
                            G.inv g' /\ wequiv g g'.
    Proof.
      intro Hg. unfold to_doc_clustered.
      destruct (decode_encode_clustered _ _ _ _ VL.of_to_label WL.of_to_label false OneWay
                  name ga va ea cl cn ca (G.vertices_of g) (entries g)) as (vs & es & Hd & Pv & Pe).
      exact (of_doc_perm (to_doc_clustered name ga va ea cl cn ca g) g vs es Hg eq_refl Hd Pv Pe).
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

  (** [to_doc_clustered name ga va ea cl cn ca g]: the document of [g] with
      clusters, as in [Make]. *)
  Definition to_doc_clustered (name : string) (ga : list attr) (va : U.elt -> list attr)
      (ea : U.elt -> U.elt -> option WL.t -> list attr)
      (cl : U.elt -> option nat) (cn : nat -> string) (ca : nat -> list attr)
      (g : U.graph WL.t) : doc :=
    encode_clustered VL.to_label WL.to_label TwoWay name ga va ea cl cn ca (U.vertices_of g) (entries g).

  (** [of_doc d]: the graph of [d], or why it can't be read. In a directed
      document ([OneWay]), [u -> v] and [v -> u] are the same edge. The
      statements in subgraphs count as if they were outside. *)
  Definition of_doc (d : doc) : result (U.graph WL.t) error :=
    Eval cbv beta iota delta [build copy_entry copy_vertices gc_empty gc_vertex gc_edge gc_weight] in
    match decode VL.of_label WL.of_label false (flatten (doc_stmts d)) with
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

    (* a document that reads as the vertices and edges of [g], in any order *)
    Lemma of_doc_perm d g vs es :
      decode VL.of_label WL.of_label false (flatten (doc_stmts d)) = Ok (vs, es) ->
      Permutation (U.vertices_of g ++ flat_map ends (entries g)) vs ->
      Permutation (flat_map (expand false) (entries g)) es ->
      exists g', of_doc d = Ok g' /\ wequiv g g'.
    Proof.
      intros Hd Pv Pe.
      assert (Iv : forall x, In x vs <-> In x (U.vertices_of g ++ flat_map ends (entries g)))
        by (intro x; split; apply Permutation_in; [apply Permutation_sym |]; assumption).
      assert (Ie : forall e, In e es <-> In e (flat_map (expand false) (entries g)))
        by (intro e; split; apply Permutation_in; [apply Permutation_sym |]; assumption).
      eexists. split.
      - unfold of_doc. rewrite Hd. reflexivity.
      - change (wequiv g (build vs es : U.graph WL.t)).
        apply build_spec.
        + intro x. rewrite Iv, in_app_iff, (in_ends x (entries g)). split.
          * intros [Hx | (u & v & ow & Hin & Hx)]; [exact Hx |].
            apply in_entries in Hin as [Hin _].
            assert (He : U.has_edge g u v = true) by (apply U.edges_of_spec; auto).
            apply U.has_edge_vertex in He as [Hu Hv]. apply vertex_iff.
            destruct Hx as [-> | ->]; assumption.
          * intro Hx. left. exact Hx.
        + intros u v ow. rewrite Ie, in_expand_false, in_entries. intros [Hin <-].
          split; [apply edge_iff, U.edges_of_spec; auto | reflexivity].
        + intros u v He. apply edge_iff, U.edges_of_spec in He as [Hin | Hin].
          * exists (U.weight_of g u v). left. rewrite Ie, in_expand_false. apply in_entries. auto.
          * exists (U.weight_of g v u). right. rewrite Ie, in_expand_false. apply in_entries. auto.
        + intros u v He. split.
          * apply edge_iff. rewrite U.has_edge_sym. apply edge_iff, He.
          * cbn. apply U.weight_of_sym.
    Qed.

    (** Reading the document of [g] gives [g] back, whatever the attributes. *)
    Theorem of_to_doc name ga va ea g :
      exists g', of_doc (to_doc name ga va ea g) = Ok g' /\ wequiv g g'.
    Proof.
      apply (of_doc_perm (to_doc name ga va ea g) g
        (U.vertices_of g ++ flat_map ends (entries g)) (flat_map (expand false) (entries g)));
        [| reflexivity | reflexivity].
      unfold to_doc. rewrite flatten_encode.
      apply (decode_encode _ _ _ _ VL.of_to_label WL.of_to_label).
    Qed.

    (** The same with clusters: they are only for display. *)
    Theorem of_to_doc_clustered name ga va ea cl cn ca g :
      exists g', of_doc (to_doc_clustered name ga va ea cl cn ca g) = Ok g' /\ wequiv g g'.
    Proof.
      unfold to_doc_clustered.
      destruct (decode_encode_clustered _ _ _ _ VL.of_to_label WL.of_to_label false TwoWay
                  name ga va ea cl cn ca (U.vertices_of g) (entries g)) as (vs & es & Hd & Pv & Pe).
      exact (of_doc_perm _ g vs es Hd Pv Pe).
    Qed.
  End Laws.
End UndirectedLaws.
