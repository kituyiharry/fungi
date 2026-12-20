(** * Labels from QuickChick's [QCDerive Show]

    QuickChick derives a printer ([Show]) for a type, but not a parser, so
    the printer alone is not a label: [GraphSerde.LabelSig] must read back
    what it writes. For a type with finitely many values,
    [GraphSerde.FiniteLabel] makes the parser: it looks for the value that
    prints as the text. Its laws are checked by computation, so each new type
    costs two one-line proofs.

    Here, colours as vertices: their printer derived, their label made by
    [FiniteLabel], and a graph of them written out and read back with
    [GraphSerde]. *)

From Stdlib Require Import List String.
Import ListNotations.
From QuickChick Require Import QuickChick.
From Fungi.model Require Import Sigs.
From Fungi.model Require ArcGraph.
From Fungi.algo.serde Require Import GraphSerde.
From Fungi.impl Require ListImpl.

Inductive color := Red | Green | Blue.

(* The code that QCDerive writes still names Coq.*, and has a fixpoint that
   does not recurse: QuickChick's warnings, not ours. *)
Set Warnings "-deprecated-dirpath-Coq,-non-recursive".
QCDerive Show for color.
Set Warnings "+deprecated-dirpath-Coq,+non-recursive".

(** The colours, for [FiniteLabel]: the derived printer and every value. *)
Module Color <: LawfulFiniteSig.
  Definition t := color.
  Definition show (c : t) : string := QuickChick.Show.show c.
  Definition all : list t := [Red; Green; Blue].

  Lemma all_spec : forall x, In x all.
  Proof. intros []; cbn; tauto. Qed.

  Lemma show_nodup : NoDup (map show all).
  Proof. apply strings_nodup. vm_compute. reflexivity. Qed.
End Color.

Module ColorLabel := FiniteLabel Color.

Module ColorEq <: EqSig.
  Definition t := color.
  Definition equal (a b : t) : bool :=
    match a, b with
    | Red, Red | Green, Green | Blue, Blue => true
    | _, _ => false
    end.
  Lemma equal_spec : forall x y, equal x y = true <-> x = y.
  Proof. intros [] []; cbn; split; congruence. Qed.
End ColorEq.

(** Arc lists over the colours, with [nat] weights written in hexadecimal. *)
Module ColorGraph := ArcGraph.Make ColorEq.
Module ColorSerde := GraphSerde.Laws ColorLabel ListImpl.NatLabel ColorGraph.

Definition palette : ColorGraph.graph nat :=
  ColorGraph.add_weight 3 Red Green
    (ColorGraph.add_vertex Blue (ColorGraph.add_vertex Green (ColorGraph.add_vertex Red ColorGraph.empty))).

Definition palette_doc :=
  ColorSerde.to_doc "palette" [] (fun _ => []) (fun _ _ _ => []) palette.

(** The derived printer is the label, and [FiniteLabel] reads it back. *)
Example green_label : ColorLabel.to_label Green = "Green"%string.
Proof. vm_compute. reflexivity. Qed.

Example blue_read : ColorLabel.of_label "Blue" = Some Blue.
Proof. vm_compute. reflexivity. Qed.

Example purple_unread : ColorLabel.of_label "Purple" = None.
Proof. vm_compute. reflexivity. Qed.

(** The palette written out: each colour by its derived name, and the
    weight in hexadecimal. *)
Example palette_written :
  doc_stmts palette_doc =
  [Node "Blue" []; Node "Green" []; Node "Red" [];
   Link "Red" "Green" [("label", "0x3")]]%string.
Proof. vm_compute. reflexivity. Qed.

(** ...and read back: the same colours and the same weight. That it always
    gives the same graph back is [ColorSerde.of_to_doc]. *)
Example palette_read :
  match ColorSerde.of_doc palette_doc with
  | Ok g  => ColorGraph.vertices_of g = [Red; Green; Blue] /\ ColorGraph.weight_of g Red Green = Some 3
  | Err _ => False
  end.
Proof. vm_compute. split; reflexivity. Qed.
