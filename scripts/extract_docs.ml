(* Copies the doc comments of Rocq sources into an extracted OCaml file.

     extract_docs FILE.ml[i] SPEC.v ... MODEL.v

   prints FILE.ml[i] with the [(** ... *)] comment directly above each Rocq
   definition, module or record field placed above the OCaml item extracted
   from it. Extraction itself drops every comment. The opening comment of the
   last source (the module being extracted) becomes the file's own.

   An item is found by its module path, so [add_edge] and [Make.add_edge] each
   get their own comment. Plain [(* ... *)] comments and section headings are
   not copied. A path that the model defines gets the model's comment, even if
   another source defines it too: [GraphSerde.Make] is not [UGraph.Make]. A path
   defined more than once otherwise, in the model or across the other sources,
   is left without a comment: extraction renames one of the two, and no comment
   is better than the wrong one.

   In an interface, the types that extraction leaves behind for erased proofs
   are kept out of odoc's output, between two [(**/**)].

   A module that [Include]s another, such as a functor sealed with a signature
   around the definitions it includes, gets the comments of the included
   module for the items it has no comments of its own for: a [Make] that
   includes [Core] documents [Make.add] with the comment of [Core.add].

   Only lines holding comments are added; the code is never changed. Fields of
   a record that extracts to an OCaml record type get no comment of their own:
   describe them in the record's.

   Each extracted file has its own copy of every signature it uses: Rocq can
   map a function or a type to OCaml, but not a signature. Two more modes
   share them, through one module, Sigs:

     extract_docs -collect FILE.mli ...

   prints, once each, the signatures at the top of two or more of the files,
   in an order where each comes after those it mentions. One whose copies
   differ is left out, with those that mention it, and stays in each file:
   MatSig names the type of a cell [cell] where Graphmatrix defines it, and
   [Matrix.cell] elsewhere.

     extract_docs -shared SIGS FILE.ml[i] SOURCE.v ...

   is the first mode, with each signature that SIGS, the output of
   [-collect], has replaced by [module type X = Sigs.X], once it is checked
   to be the same. Signatures hold no code, so nothing that runs changes, and
   OCaml checks every functor against the signature as before.

     extract_docs -no-opening FILE SOURCE.v ...

   is the first mode, without the file's opening comment.

   Modules are copied too: Traversal.Search is in traversal.ml and in
   maxflow.ml, each extracted file having its own copy of every module it
   uses. With

     extract_docs -alias OWNER OWNER.ml[i] FILE.ml[i] SOURCE.v ...

   (as many [-alias] as wanted), each module at the top of FILE whose text,
   as extracted, is the same as the one of that name at the top of OWNER is
   made [module X = OWNER.X], and each variant type the same as OWNER's is
   made [type 'a t = 'a OWNER.t = ...], so that the two modules, and the
   constructors, are one. The texts are compared before any comment is
   added. The code that runs is the same: it is OWNER's copy of the same
   extraction of the same Rocq module.

   The rules that copy the extracted files into the library use

     extract_docs [-shared SIGS] [-alias OWNER OWNER.ml]... -from SOURCES
       -pair OUT.ml OUT.mli FILE.ml SOURCE.v ...

   which writes both FILE.ml and FILE.mli, beside it, as OUT.ml and OUT.mli,
   each opening with a comment that says it is generated from SOURCES (as
   "src/theory/algo/euler/Euler.v") and with OCaml's warnings off. Each
   [-alias] owner is read from the file of the same extension. *)

let is_space c = c = ' ' || c = '\t' || c = '\n' || c = '\r'

let is_ident c =
  match c with
  | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' | '\'' -> true
  | c -> Char.code c >= 128

let is_blank s = String.trim s = ""

let read_file path = In_channel.with_open_bin path In_channel.input_all

(* ---- Rocq sources ---- *)

(* A sentence is its text, with each comment and string blanked out, and the
   doc comments inside it with their offsets in that text. *)
type token =
  | Doc of string
  | Sentence of string * (int * string) list

(* The end of the string literal that starts at [i]; [""] escapes a quote. *)
let skip_string s i =
  let n = String.length s in
  let rec go i =
    if i >= n then n
    else if s.[i] <> '"' then go (i + 1)
    else if i + 1 < n && s.[i + 1] = '"' then go (i + 2)
    else i + 1
  in
  go (i + 1)

(* The end of the comment that starts at [i]; comments nest. *)
let skip_comment s i =
  let n = String.length s in
  let rec go depth i =
    if i + 1 >= n then failwith "unterminated comment"
    else if s.[i] = '"' then go depth (skip_string s i)
    else if s.[i] = '(' && s.[i + 1] = '*' then go (depth + 1) (i + 2)
    else if s.[i] = '*' && s.[i + 1] = ')' then
      if depth = 1 then i + 2 else go (depth - 1) (i + 2)
    else go depth (i + 1)
  in
  go 1 (i + 2)

(* The text of the comment [s.[i..j)] if it is a doc comment. *)
let doc_text s i j =
  if j - i > 5 && s.[i + 2] = '*' && is_space s.[i + 3] then
    Some (String.sub s (i + 3) (j - i - 5))
  else None

let is_heading doc =
  let doc = String.trim doc in
  doc <> "" && doc.[0] = '*'

(* Only a comment directly above a sentence documents it: one followed by a
   blank line, or by another comment, is dropped. *)
let tokenize s =
  let n = String.length s in
  let buf = Buffer.create 256 in
  let tokens = ref [] and inner = ref [] in
  let blank_line i =
    let rec go newlines i =
      if i < n && is_space s.[i] then
        go (if s.[i] = '\n' then newlines + 1 else newlines) (i + 1)
      else newlines >= 2
    in
    go 0 i
  in
  let rec go i =
    if i < n then
      if s.[i] = '(' && i + 1 < n && s.[i + 1] = '*' then begin
        let j = skip_comment s i in
        let outside = is_blank (Buffer.contents buf) in
        (match doc_text s i j with
         | Some d when outside && not (blank_line j) -> tokens := Doc d :: !tokens
         | Some d when not outside -> inner := (Buffer.length buf, d) :: !inner
         | _ -> ());
        go j
      end
      else if s.[i] = '"' then begin
        Buffer.add_string buf "\"\"";
        go (skip_string s i)
      end
      else if s.[i] = '.' && (i + 1 = n || is_space s.[i + 1]) then begin
        tokens := Sentence (Buffer.contents buf, List.rev !inner) :: !tokens;
        Buffer.clear buf;
        inner := [];
        go (i + 1)
      end
      else begin
        Buffer.add_char buf s.[i];
        go (i + 1)
      end
  in
  go 0;
  List.rev !tokens

let ident_at s i =
  let n = String.length s in
  let rec stop j = if j < n && is_ident s.[j] then stop (j + 1) else j in
  let j = stop i in
  if j = i then None else Some (String.sub s i (j - i), j)

let rec skip_spaces s i =
  if i < String.length s && is_space s.[i] then skip_spaces s (i + 1) else i

(* The identifier at or after the spaces at [i], with the offset after it. *)
let next_ident s i = ident_at s (skip_spaces s i)

(* Past the attributes ([#[export]]) that start a sentence. *)
let rec skip_attributes s i =
  let i = skip_spaces s i in
  if i + 1 < String.length s && s.[i] = '#' && s.[i + 1] = '[' then
    match String.index_from_opt s i ']' with
    | Some j -> skip_attributes s (j + 1)
    | None -> i
  else i

(* Whether [:=] occurs in [s] outside parentheses. *)
let has_body s =
  let n = String.length s in
  let rec go depth i =
    if i + 1 >= n then false
    else
      match s.[i] with
      | '(' -> go (depth + 1) (i + 1)
      | ')' -> go (depth - 1) (i + 1)
      | ':' when depth = 0 && s.[i + 1] = '=' -> true
      | _ -> go depth (i + 1)
  in
  go 0 0

(* The fields of a record, with the offset of each name. *)
let fields s =
  let n = String.length s in
  let rec go depth i acc =
    if i >= n then List.rev acc
    else
      match s.[i] with
      | '{' when depth = 0 -> field 1 (i + 1) acc
      | ';' when depth = 1 -> field 1 (i + 1) acc
      | '{' | '(' | '[' -> go (depth + 1) (i + 1) acc
      | '}' | ')' | ']' -> go (depth - 1) (i + 1) acc
      | _ -> go depth (i + 1) acc
  and field depth i acc =
    match next_ident s i with
    | Some (x, j) -> go depth j ((x, j - String.length x) :: acc)
    | None -> go depth i acc
  in
  (* from [:=], so that implicit binders are not taken for fields *)
  let rec start i =
    if i + 1 >= n then n
    else if s.[i] = ':' && s.[i + 1] = '=' then i + 2
    else start (i + 1)
  in
  go 0 (start 0) []

(* A comment in a record body is about the field it follows on the same line,
   or else about the next one. *)
let field_docs text inner =
  let fields = fields text in
  let owner offset =
    let before, after = List.partition (fun (_, o) -> o < offset) fields in
    let line =
      match String.rindex_from_opt text (offset - 1) '\n' with
      | Some i -> i + 1
      | None -> 0
    in
    let trailing = not (is_blank (String.sub text line (offset - line))) in
    match List.rev before, after with
    | (x, _) :: _, _ when trailing -> Some x
    | _, (x, _) :: _ -> Some x
    | _, [] -> None
  in
  let docs =
    List.filter_map (fun (o, d) -> Option.map (fun x -> (x, d)) (owner o)) inner
  in
  List.map (fun (x, _) -> (x, List.assoc_opt x docs)) fields

let modifiers =
  [ "Global"; "Local"; "Program"; "Polymorphic"; "Monomorphic"; "Cumulative";
    "NonCumulative"; "Private" ]

let definitions =
  [ "Definition"; "Fixpoint"; "CoFixpoint"; "Function"; "Let"; "Instance";
    "Inductive"; "CoInductive"; "Variant"; "Parameter"; "Parameters"; "Axiom";
    "Axioms"; "Conjecture"; "Lemma"; "Theorem"; "Corollary"; "Proposition";
    "Remark"; "Fact"; "Example" ]

let records = [ "Record"; "Structure"; "Class" ]

type key = Module of string list | Item of string list

(* [(m, n)]: module [m] includes module [n], both paths innermost first *)
let aliases : (string list * string list) list ref = ref []

(* Every definition in [source], with the doc comment above it, if any. *)
let scan source =
  let defs = ref [] in
  (* innermost first; sections are not part of an OCaml path *)
  let scopes = ref [] in
  let path x = List.filter_map Fun.id (Some x :: !scopes) in
  let item doc x = defs := (Item (path (String.uncapitalize_ascii x)), doc) :: !defs in
  let modul doc x = defs := (Module (path x), doc) :: !defs in
  let rec sentence doc text inner i =
    match next_ident text i with
    | Some (m, j) when List.mem m modifiers -> sentence doc text inner j
    | Some (("Section" | "Module" | "End") as k, j) -> scope k doc text j
    | Some (k, j) when List.mem k definitions ->
        Option.iter (fun (x, _) -> item doc x) (next_ident text j)
    | Some ("Include", j) ->
        let here = List.filter_map Fun.id !scopes in
        Option.iter (fun (x, _) ->
            match here with
            | _ :: outer -> aliases := (here, x :: outer) :: !aliases
            | [] -> ())
          (next_ident text j)
    | Some (k, j) when List.mem k records ->
        Option.iter (fun (x, _) -> item doc x) (next_ident text j);
        List.iter (fun (x, d) -> item d x) (field_docs text inner)
    | _ -> ()
  and scope kind doc text i =
    match kind, next_ident text i with
    | "Module", Some (("Type" | "Import" | "Export"), j) -> scope kind doc text j
    | "Module", Some (x, _) ->
        modul doc x;
        if not (has_body text) then scopes := Some x :: !scopes
    | "Section", _ -> scopes := None :: !scopes
    | _ -> scopes := (match !scopes with [] -> [] | _ :: rest -> rest)
  in
  let rec go = function
    | Doc d :: (Sentence (text, inner) :: rest) ->
        sentence (if is_heading d then None else Some d) text inner
          (skip_attributes text 0);
        go rest
    | Sentence (text, inner) :: rest ->
        sentence None text inner (skip_attributes text 0);
        go rest
    | Doc _ :: rest -> go rest
    | [] -> ()
  in
  go (tokenize source);
  !defs

(* The comment a source opens with, its heading made a first sentence. *)
let opening source =
  let i = skip_spaces source 0 in
  if i + 1 < String.length source && source.[i] = '(' && source.[i + 1] = '*' then
    let doc = doc_text source i (skip_comment source i) in
    Option.map
      (fun doc ->
        let doc = String.trim doc in
        if not (is_heading doc) then doc
        else
          let stop = Option.value (String.index_opt doc '\n') ~default:(String.length doc) in
          let rec title i = if doc.[i] = '*' then title (i + 1) else i in
          let start = title 0 in
          let title = String.trim (String.sub doc start (stop - start)) in
          let title = if String.ends_with ~suffix:"." title then title else title ^ "." in
          title ^ String.sub doc stop (String.length doc - stop))
      doc
  else None

(* ---- coqdoc to odoc ---- *)

(* Both write inline code as [x]. Elsewhere, braces and [@] are markup to odoc
   but plain text to coqdoc. [depth] is how many brackets are open: code may
   span lines. *)
let escape depth line =
  let buf = Buffer.create (String.length line) in
  String.iter
    (fun c ->
      (match c with
       | '[' -> incr depth
       | ']' -> decr depth
       | ('{' | '}' | '@') when !depth <= 0 -> Buffer.add_char buf '\\'
       | _ -> ());
      Buffer.add_char buf c)
    line;
  Buffer.contents buf

(* [<< >>] and [[[ ]]], on lines of their own, hold verbatim text and code. *)
let markup lines =
  let depth = ref 0 in
  let rec go block = function
    | [] -> []
    | line :: rest ->
        let indent = String.sub line 0 (skip_spaces line 0) in
        (match block, String.trim line with
         | None, "<<" -> (indent ^ "{v") :: go (Some ">>") rest
         | None, "[[" -> (indent ^ "{[") :: go (Some "]]") rest
         | Some ">>", ">>" -> (indent ^ "v}") :: go None rest
         | Some "]]", "]]" -> (indent ^ "]}") :: go None rest
         | Some _, _ -> line :: go block rest
         | None, _ -> let line = escape depth line in
             line :: go block rest)
  in
  go None lines

(* [doc] as a comment whose lines start with [indent]. *)
let comment indent doc =
  let rec strip l =
    let n = String.length l in
    if n > 0 && is_space l.[n - 1] then strip (String.sub l 0 (n - 1)) else l
  in
  let lines = List.map strip (String.split_on_char '\n' (String.trim doc)) in
  (* coqdoc wants these in the first column, so they say nothing about how far
     the comment is indented: they get the margin of the other lines *)
  let is_marker l = List.mem (String.trim l) [ "<<"; ">>"; "[["; "]]" ] in
  let margin =
    List.fold_left
      (fun m l -> if l = "" || is_marker l then m else min m (skip_spaces l 0))
      max_int (List.tl lines)
  in
  let margin = if margin = max_int then 0 else margin in
  let lines =
    List.mapi
      (fun i l -> if i > 0 && is_marker l then String.make margin ' ' ^ String.trim l else l)
      lines
  in
  let continue l =
    if l = "" then "" else indent ^ "    " ^ String.sub l margin (String.length l - margin)
  in
  match markup lines with
  | [] -> ""
  | first :: rest ->
      String.concat "\n" ((indent ^ "(** " ^ first) :: List.map continue rest) ^ " *)"

(* ---- The extracted file ---- *)

(* Past the type parameters at [i]: ['a], or [('a, 'b)]. *)
let skip_params s i =
  let i = skip_spaces s i in
  if i >= String.length s then i
  else if s.[i] = '(' then
    Option.fold ~none:i ~some:succ (String.index_from_opt s i ')')
  else if s.[i] = '\'' then Option.fold ~none:i ~some:snd (ident_at s i)
  else i

(* The name in the [(** val x : ... **)] that extraction writes above the
   definition of [x] in an implementation. *)
let announced line =
  let prefix = "(** val " in
  if String.starts_with ~prefix (String.trim line) then
    Option.map fst (next_ident line (skip_spaces line 0 + String.length prefix))
  else None

(* What a line of the file declares: extraction starts each item on its own
   line. [value] is the last name announced, which tells the definition of a
   value from a [let] inside one. *)
let declared value line =
  match next_ident line 0 with
  | Some ("val", i) -> Option.map (fun (x, _) -> `Item x) (next_ident line i)
  | Some ("let", i) ->
      let i = match next_ident line i with Some ("rec", j) -> j | _ -> i in
      (match next_ident line i with
       | Some (x, _) when value = Some x -> Some (`Item x)
       | _ -> None)
  | Some (("type" | "and"), i) ->
      Option.map (fun (x, _) -> `Item x) (next_ident line (skip_params line i))
  | Some ("module", i) ->
      (match next_ident line i with
       | Some ("type", j) -> Option.map (fun (x, _) -> `Module x) (next_ident line j)
       | x -> Option.map (fun (x, _) -> `Module x) x)
  | _ -> None

let document find lines =
  let rec go path pending value = function
    | [] -> []
    | line :: rest ->
        let indent = String.sub line 0 (skip_spaces line 0) in
        let with_doc key =
          match find key with
          | Some doc -> [ comment indent doc; line ]
          | None -> [ line ]
        in
        (match declared value line, String.trim line with
         | Some (`Item x), _ ->
             with_doc (Item (x :: path)) @ go path pending None rest
         | Some (`Module x), _ -> with_doc (Module (x :: path)) @ go path x None rest
         | None, ("sig" | "struct") ->
             line :: go (pending :: path) pending None rest
         | None, "end" ->
             line :: go (match path with [] -> [] | _ :: p -> p) pending None rest
         | None, _ ->
             let value = match announced line with None -> value | x -> x in
             line :: go path pending value rest)
  in
  go [] "" None lines

(* [type __ = Obj.t] and [type 'a sig0 = 'a] stand for erased proofs. They mean
   nothing to a reader, and nothing else in an interface mentions them. *)
let leftover line =
  match declared None line with
  | Some (`Item ("__" | "sig0")) -> true
  | _ -> false

(* Puts each run of leftovers between two [(**/**)]. *)
let rec hide = function
  | line :: rest when leftover line ->
      (* the lines up to the next item: blank, indented, or more leftovers *)
      let rec split block = function
        | l :: rest when is_blank l || is_space l.[0] || leftover l -> split (l :: block) rest
        | rest -> (block, rest)
      in
      let block, rest = split [ line ] rest in
      let rec drop_blank = function l :: ls when is_blank l -> drop_blank ls | ls -> ls in
      [ "(**/**)"; "" ] @ List.rev (drop_blank block) @ [ ""; "(**/**)"; "" ] @ hide rest
  | line :: rest -> line :: hide rest
  | [] -> []

(* ---- Shared signatures ---- *)

(* [Some x] for the line that opens the signature [x] at the top of a file. *)
let opens line =
  let prefix = "module type " in
  if String.starts_with ~prefix line && String.ends_with ~suffix:" =" line then
    Option.map fst (ident_at line (String.length prefix))
  else None

(* The file, cut into the lines outside signatures and the signatures at its
   top, each with its name and its lines, up to the [ end] that closes it. *)
let cut lines =
  let rec go acc = function
    | [] -> List.rev acc
    | line :: rest ->
        (match opens line with
         | Some x ->
             let rec body block = function
               | l :: rest when l = " end" -> (List.rev (l :: block), rest)
               | l :: rest -> body (l :: block) rest
               | [] -> failwith ("no end to the signature " ^ x)
             in
             let block, rest = body [ line ] rest in
             go (`Sig (x, block) :: acc) rest
         | None -> go (`Line line :: acc) rest)
  in
  go [] lines

let signatures lines =
  List.filter_map (function `Sig s -> Some s | `Line _ -> None) (cut lines)

(* Whether [x] is a word of [line]. *)
let mentions x line =
  let n = String.length line and k = String.length x in
  let rec go i =
    i + k <= n
    && ((String.sub line i k = x
         && (i = 0 || not (is_ident line.[i - 1]))
         && (i + k = n || not (is_ident line.[i + k])))
        || go (i + 1))
  in
  go 0

let collect files =
  let found = List.map (fun f -> (f, signatures (String.split_on_char '\n' (read_file f)))) files in
  (* each name once, in the order first seen: a signature that mentions
     another comes after it in every file, so after it here too *)
  let order =
    List.fold_left
      (fun acc (_, sigs) ->
        List.fold_left (fun acc (x, _) -> if List.mem x acc then acc else acc @ [ x ]) acc sigs)
      [] found
  in
  let copies x =
    List.filter_map (fun (f, sigs) -> Option.map (fun b -> (f, b)) (List.assoc_opt x sigs)) found
  in
  let first x = snd (List.hd (copies x)) in
  let same x = List.for_all (fun (_, b) -> b = first x) (copies x) in
  let uses x y = x <> y && List.exists (mentions y) (List.tl (first x)) in
  (* left out: those that are not shared, and those that mention them *)
  let rec keep shared =
    let shared' =
      List.filter (fun x -> List.for_all (fun y -> not (uses x y) || List.mem y shared) order) shared
    in
    if List.length shared' = List.length shared then shared else keep shared'
  in
  let shared = keep (List.filter (fun x -> List.length (copies x) >= 2 && same x) order) in
  let shared = List.filter (fun x -> List.mem x shared) order in
  print_string
    (String.concat "\n\n" (List.map (fun x -> String.concat "\n" (first x)) shared) ^ "\n")

(* [lines], with each signature of [shared] made [module type X = Sigs.X]. *)
let share shared lines =
  List.concat_map
    (function
      | `Line l -> [ l ]
      | `Sig (x, block) ->
          (match List.assoc_opt x shared with
           | Some b when b = block -> [ "module type " ^ x ^ " = Sigs." ^ x ]
           | Some _ -> failwith ("the signature " ^ x ^ " differs from the one in Sigs")
           | None -> block))
    (cut lines)

(* ---- Shared modules ---- *)

(* What a line at the top of an extracted file opens: [`Module x] for the
   module [x] (not a signature), [`Type (params, x)] for a type [x] with a
   definition to come ([type params x =]), [`Other] for another item; [None]
   for a line inside an item, or a blank one. *)
let opener line =
  let starts prefix = String.starts_with ~prefix line in
  if starts "module type " then Some `Other
  else if starts "module " then Option.map (fun (x, _) -> `Module x) (ident_at line 7)
  else if starts "type " && String.ends_with ~suffix:" =" line then
    let head = String.trim (String.sub line 5 (String.length line - 7)) in
    match String.rindex_opt head ' ' with
    | Some i -> Some (`Type (String.sub head 0 i, String.sub head (i + 1) (String.length head - i - 1)))
    | None -> Some (`Type ("", head))
  else if List.exists starts [ "let "; "type "; "val "; "exception "; "external "; "open "; "include " ]
  then Some `Other
  else None

(* The file, cut into its top items, each with what opens it and its lines;
   what comes before the first one opens nothing. *)
let items lines =
  let rec go acc cur key = function
    | [] -> List.rev ((key, List.rev cur) :: acc)
    | line :: rest ->
        (match opener line with
         | Some k -> go ((key, List.rev cur) :: acc) [ line ] (Some k) rest
         | None -> go acc (line :: cur) key rest)
  in
  go [] [] None lines

let rec drop_trailing_blanks l =
  match List.rev l with b :: r when is_blank b -> drop_trailing_blanks (List.rev r) | _ -> l

(* [lines], with each module and variant type that [theirs], the lines of
   [owner], has the same, made [owner]'s. *)
let alias_items owner theirs lines =
  let theirs = items theirs in
  let same k block =
    List.exists (fun (k', b) -> k' = Some k && drop_trailing_blanks b = drop_trailing_blanks block) theirs
  in
  let trailing block =
    let rec go = function b :: r when is_blank b -> b :: go r | _ -> [] in
    List.rev (go (List.rev block))
  in
  let variant block =
    List.for_all (fun l -> is_blank l || String.starts_with ~prefix:"|" l) (List.tl block)
  in
  List.concat_map
    (fun (key, block) ->
      match key with
      | Some (`Module x as k) when same k block ->
          ("module " ^ x ^ " = " ^ owner ^ "." ^ x) :: trailing block
      | Some (`Type (params, x) as k) when same k block && variant block ->
          let manifest = (if params = "" then "" else params ^ " ") ^ owner ^ "." ^ x in
          (List.hd block ^ " " ^ manifest ^ " =") :: List.tl block
      | _ -> block)
    (items lines)

(* The opening of a generated file, naming the Rocq sources it comes from:
   [from] is how they are named, as "src/theory/algo/euler/Euler.v". *)
let header from =
  let words = String.split_on_char ' ' ("Generated by src/extract/Extract.v from " ^ from ^ ".") in
  let lines, last =
    List.fold_left
      (fun (lines, cur) w ->
        if cur = "" then (lines, w)
        else if String.length cur + 1 + String.length w > 76 then (cur :: lines, w)
        else (lines, cur ^ " " ^ w))
      ([], "") words
  in
  "(* " ^ String.concat "\n   " (List.rev (last :: lines))
  ^ "\n   Do not edit: change the Rocq model and rebuild. *)\n[@@@warning \"-a\"]\n"

(* the file with the same name as [path] and the extension [ext], as ".mli" *)
let sibling path ~ext = Filename.remove_extension path ^ ext

let write path text =
  let oc = open_out_bin path in
  output_string oc text;
  close_out oc

let () =
  let args = List.tl (Array.to_list Sys.argv) in
  let shared, owners, opening_wanted, from, args =
    let rec flags shared owners opening from = function
      | "-shared" :: f :: rest ->
          flags (signatures (String.split_on_char '\n' (read_file f))) owners opening from rest
      | "-alias" :: owner :: f :: rest -> flags shared (owners @ [ (owner, f) ]) opening from rest
      | "-no-opening" :: rest -> flags shared owners false from rest
      | "-from" :: text :: rest -> flags shared owners opening (Some text) rest
      | rest -> (shared, owners, opening, from, rest)
    in
    flags [] [] true None args
  in
  (* [file], extracted, with the comments of [sources]; each [-alias] owner is
     read from its file with the extension of [file] *)
  let render file sources =
    let buf = Buffer.create 65536 in
    let print_string = Buffer.add_string buf in
    Option.iter (fun t -> print_string (header t)) from;
    let sources = List.map read_file sources in
    let model = List.nth sources (List.length sources - 1) in
    let others = List.filteri (fun i _ -> i < List.length sources - 1) sources in
    let table defs =
      let t = Hashtbl.create 256 in
      List.iter
        (fun (key, doc) ->
          Hashtbl.replace t key (if Hashtbl.mem t key then None else doc))
        defs;
      t
    in
    (* the model's own definitions first *)
    let own = table (scan model) and docs = table (List.concat_map scan others) in
    let lookup key =
      match Hashtbl.find_opt own key with
      | Some doc -> doc
      | None -> Option.join (Hashtbl.find_opt docs key)
    in
    (* else the comment of the same item in a module that this one includes *)
    let find key =
      match lookup key, key with
      | Some doc, _ -> Some doc
      | None, Item (x :: path) ->
          List.find_map
            (fun (m, n) -> if m = path then lookup (Item (x :: n)) else None)
            !aliases
      | None, _ -> None
    in
    if opening_wanted then
      Option.iter (fun d -> print_string ("\n" ^ comment "" d ^ "\n")) (opening model);
    let lines = String.split_on_char '\n' (read_file file) in
    let owners =
      List.map (fun (o, f) -> (o, String.split_on_char '\n' (read_file (sibling f ~ext:(Filename.extension file))))) owners
    in
    let lines = List.fold_left (fun ls (owner, theirs) -> alias_items owner theirs ls) lines owners in
    let lines = share shared lines in
    (* a shared signature is documented in Sigs *)
    let find key =
      match key with
      | Module [ x ] when List.mem_assoc x shared -> None
      | key -> find key
    in
    let lines = document find lines in
    let lines = if Filename.check_suffix file ".ml" then lines else hide lines in
    print_string (String.concat "\n" lines);
    Buffer.contents buf
  in
  match args with
  | "-collect" :: (_ :: _ as files) -> collect files
  | "-pair" :: out_ml :: out_mli :: ml :: (_ :: _ as sources) ->
      (* the aliases' modules are rebuilt from scratch for each file *)
      let saved = !aliases in
      write out_ml (render ml sources);
      aliases := saved;
      write out_mli (render (sibling ml ~ext:".mli") sources)
  | file :: (_ :: _ as sources) -> print_string (render file sources)
  | _ ->
      prerr_endline
        "usage: extract_docs [-shared SIGS] [-alias OWNER OWNER.ml[i]]... [-no-opening] [-from SOURCES]\n\
        \                    FILE.ml[i] SOURCE.v ...\n\
        \       extract_docs [-shared SIGS] [-alias OWNER OWNER.ml]... -from SOURCES\n\
        \                    -pair OUT.ml OUT.mli FILE.ml SOURCE.v ...\n\
        \       extract_docs -collect FILE.mli ...";
      exit 2
