(* DOT text, to and from the documents of Graphserde. See dot.mli. *)

open Graphserde

type error = { line : int; column : int; message : string }

(* ---- writing ---- *)

(* [s] between double quotes. A quote and a backslash are escaped, so that
   reading gives [s] back; anything else, newlines too, is written as it is. *)
let quote buf s =
    Buffer.add_char buf '"';
    String.iter (function
        | '"'  -> Buffer.add_string buf "\\\""
        | '\\' -> Buffer.add_string buf "\\\\"
        | c    -> Buffer.add_char buf c) s;
    Buffer.add_char buf '"'

let attr_list buf = function
    | [] -> ()
    | l  ->
        Buffer.add_string buf " [";
        List.iteri (fun i (k, v) ->
            if i > 0 then Buffer.add_string buf ", ";
            quote buf k; Buffer.add_char buf '='; quote buf v) l;
        Buffer.add_char buf ']'

let write_to buf d =
    let directed = d.doc_kind = View.Directed in
    Buffer.add_string buf (if directed then "digraph" else "graph");
    if d.doc_name <> "" then (Buffer.add_char buf ' '; quote buf d.doc_name);
    Buffer.add_string buf " {\n";
    List.iter (fun (k, v) ->
        Buffer.add_char buf '\t'; quote buf k; Buffer.add_char buf '='; quote buf v;
        Buffer.add_string buf ";\n") d.doc_attrs;
    let op = if directed then " -> " else " -- " in
    (* a subgraph: [subgraph "id" { ... }], its statements one tab further in *)
    let rec stmts indent l =
        List.iter (fun s ->
            Buffer.add_string buf indent;
            (match s with
             | Node (v, l)    -> quote buf v; attr_list buf l
             | Link (u, v, l) -> quote buf u; Buffer.add_string buf op; quote buf v; attr_list buf l
             | Group (id, a, body) ->
                 Buffer.add_string buf "subgraph ";
                 if id <> "" then (quote buf id; Buffer.add_char buf ' ');
                 Buffer.add_string buf "{\n";
                 let inner = indent ^ "\t" in
                 List.iter (fun (k, v) ->
                     Buffer.add_string buf inner; quote buf k; Buffer.add_char buf '=';
                     quote buf v; Buffer.add_string buf ";\n") a;
                 stmts inner body;
                 Buffer.add_string buf indent; Buffer.add_char buf '}');
            Buffer.add_string buf ";\n") l in
    stmts "\t" d.doc_stmts;
    Buffer.add_string buf "}\n"

let write d =
    let buf = Buffer.create 256 in
    write_to buf d;
    Buffer.contents buf

let output oc d = output_string oc (write d)

(* ---- reading: tokens ---- *)

exception Fail of error

type token =
    | Id of string * bool  (* the text, and whether it was quoted or HTML: then
                              it is never a keyword *)
    | Lbrace | Rbrace | Lbracket | Rbracket
    | Equal | Semi | Comma | Colon | Plus
    | Arrow  (* -> *)
    | Dash   (* -- *)
    | Eof

let describe = function
    | Id (s, _) -> Printf.sprintf "%S" s
    | Lbrace -> "'{'" | Rbrace -> "'}'" | Lbracket -> "'['" | Rbracket -> "']'"
    | Equal -> "'='" | Semi -> "';'" | Comma -> "','" | Colon -> "':'" | Plus -> "'+'"
    | Arrow -> "'->'" | Dash -> "'--'" | Eof -> "the end"

let is_space c = c = ' ' || c = '\t' || c = '\r' || c = '\n'
let is_digit c = c >= '0' && c <= '9'
let is_letter c =
    (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || c = '_' || Char.code c >= 128

(* The tokens of [src], each with its line and column. *)
let lex src =
    let n    = String.length src in
    let pos  = ref 0 and line = ref 1 and bol = ref 0 in
    let toks = ref [] in
    let fail_at l c message = raise (Fail { line = l; column = c; message }) in
    let column () = !pos - !bol + 1 in
    let at k = if !pos + k < n then Some src.[!pos + k] else None in
    (* past the character at [pos], counting lines *)
    let step () =
        if src.[!pos] = '\n' then (incr line; bol := !pos + 1);
        incr pos in
    let push t l c = toks := (t, l, c) :: !toks in
    while !pos < n do
        let l = !line and c = column () in
        match src.[!pos] with
        | ch when is_space ch -> step ()
        | '#' when String.for_all is_space (String.sub src !bol (!pos - !bol)) ->
            while !pos < n && src.[!pos] <> '\n' do step () done
        | '/' when at 1 = Some '/' ->
            while !pos < n && src.[!pos] <> '\n' do step () done
        | '/' when at 1 = Some '*' ->
            step (); step ();
            while !pos < n && not (src.[!pos] = '*' && at 1 = Some '/') do step () done;
            if !pos >= n then fail_at l c "a comment that is never closed";
            step (); step ()
        | '{' -> step (); push Lbrace l c
        | '}' -> step (); push Rbrace l c
        | '[' -> step (); push Lbracket l c
        | ']' -> step (); push Rbracket l c
        | '=' -> step (); push Equal l c
        | ';' -> step (); push Semi l c
        | ',' -> step (); push Comma l c
        | ':' -> step (); push Colon l c
        | '+' -> step (); push Plus l c
        | '-' when at 1 = Some '>' -> step (); step (); push Arrow l c
        | '-' when at 1 = Some '-' -> step (); step (); push Dash l c
        | '"' ->
            let buf = Buffer.create 16 in
            step ();
            let closed = ref false in
            while not !closed do
                if !pos >= n then fail_at l c "a string that is never closed";
                match src.[!pos], at 1 with
                | '"', _                -> step (); closed := true
                | '\\', Some '"'        -> step (); step (); Buffer.add_char buf '"'
                | '\\', Some '\\'       -> step (); step (); Buffer.add_char buf '\\'
                (* a backslash at the end of a line joins it to the next *)
                | '\\', Some '\n'       -> step (); step ()
                | ch, _                 -> step (); Buffer.add_char buf ch
            done;
            push (Id (Buffer.contents buf, true)) l c
        | '<' ->
            let buf = Buffer.create 16 in
            step ();
            let depth = ref 1 in
            while !depth > 0 do
                if !pos >= n then fail_at l c "an HTML string that is never closed";
                let ch = src.[!pos] in
                if ch = '<' then incr depth else if ch = '>' then decr depth;
                if !depth > 0 then Buffer.add_char buf ch;
                step ()
            done;
            push (Id (Buffer.contents buf, true)) l c
        | ch when is_digit ch || ch = '.' || ch = '-' ->
            let start = !pos in
            if ch = '-' then step ();
            while !pos < n && is_digit src.[!pos] do step () done;
            if !pos < n && src.[!pos] = '.' then begin
                step ();
                while !pos < n && is_digit src.[!pos] do step () done
            end;
            let s = String.sub src start (!pos - start) in
            if s = "-" || s = "." || s = "-." then fail_at l c "a number with no digits";
            push (Id (s, false)) l c
        | ch when is_letter ch ->
            let start = !pos in
            while !pos < n && (is_letter src.[!pos] || is_digit src.[!pos]) do step () done;
            push (Id (String.sub src start (!pos - start), false)) l c
        | ch -> fail_at l c (Printf.sprintf "unexpected character %C" ch)
    done;
    push Eof !line (column ());
    Array.of_list (List.rev !toks)

(* ---- reading: statements ---- *)

type parser = {
    toks             : (token * int * int) array;
    mutable i        : int;
    mutable directed : bool;
    mutable gattrs   : attr list;       (* of the graph or the subgraph being
                                           read, reversed *)
    mutable out      : stmt list;       (* of the same, reversed *)
    mutable groups   : string list ref list;  (* the open subgraphs, which
                                                 collect their vertices *)
}

(* the attributes in force: the defaults, overridden by those given *)
type scope = { node_defaults : attr list; edge_defaults : attr list }

let peek p = let (t, _, _) = p.toks.(p.i) in t
let advance p = p.i <- p.i + 1

let fail p message =
    let (_, line, column) = p.toks.(p.i) in
    raise (Fail { line; column; message })

let expect p t =
    if peek p = t then advance p
    else fail p (Printf.sprintf "expected %s, not %s" (describe t) (describe (peek p)))

(* the keyword at [p], if any: keywords are not case sensitive *)
let keyword p =
    match peek p with
    | Id (s, false) ->
        let s = String.lowercase_ascii s in
        if List.mem s [ "graph"; "digraph"; "strict"; "node"; "edge"; "subgraph" ]
        then Some s else None
    | _ -> None

(* the last value of each key, in the order in which the keys first came *)
let last_wins l =
    let rec go seen = function
        | [] -> []
        | (k, _) :: rest when List.mem k seen -> go seen rest
        | (k, _) :: rest -> (k, List.assoc k (List.rev l)) :: go (k :: seen) rest
    in
    go [] l

(* [given], then the defaults that it does not set *)
let merge given defaults =
    let given = last_wins given in
    given @ List.filter (fun (k, _) -> not (List.mem_assoc k given)) defaults

let id p =
    match peek p with
    | Id (s, quoted) ->
        advance p;
        if not quoted then s
        else begin
            let buf = Buffer.create (String.length s) in
            Buffer.add_string buf s;
            while peek p = Plus do
                advance p;
                match peek p with
                | Id (s', true) -> advance p; Buffer.add_string buf s'
                | t -> fail p (Printf.sprintf "expected a string after '+', not %s" (describe t))
            done;
            Buffer.contents buf
        end
    | t -> fail p (Printf.sprintf "expected an ID, not %s" (describe t))

let mention p v = List.iter (fun g -> if not (List.mem v !g) then g := v :: !g) p.groups

let emit p s =
    (match s with
     | Node (v, _) -> mention p v
     | Link (u, v, _) -> mention p u; mention p v
     | Group _ -> ());
    p.out <- s :: p.out

(* a vertex: an ID, and a port, which is dropped *)
let node_id p =
    let v = id p in
    if peek p = Colon then begin
        advance p; ignore (id p);
        if peek p = Colon then (advance p; ignore (id p))
    end;
    v

(* one or more [ ... ], or none *)
let attr_lists p =
    let rec items acc =
        match peek p with
        | Rbracket -> advance p; acc
        | Id _ ->
            let k = id p in
            expect p Equal;
            let v = id p in
            (match peek p with Semi | Comma -> advance p | _ -> ());
            items ((k, v) :: acc)
        | t -> fail p (Printf.sprintf "expected an attribute or ']', not %s" (describe t))
    in
    let rec lists acc =
        if peek p = Lbracket then (advance p; lists (items acc)) else acc in
    List.rev (lists [])

(* an end of an edge: a vertex, or the vertices of a subgraph *)
type operand = Single of string | Many of string list

let vertices = function Single v -> [ v ] | Many vs -> vs

let rec statements p scope =
    let scope = ref scope in
    while peek p <> Rbrace && peek p <> Eof do
        scope := statement p !scope;
        if peek p = Semi then advance p
    done

and statement p scope =
    match keyword p with
    | Some "graph" ->
        advance p;
        p.gattrs <- List.rev_append (attr_lists p) p.gattrs;
        scope
    | Some "node" ->
        advance p; { scope with node_defaults = merge (attr_lists p) scope.node_defaults }
    | Some "edge" ->
        advance p; { scope with edge_defaults = merge (attr_lists p) scope.edge_defaults }
    | Some "subgraph" -> group p scope; scope
    | Some k -> fail p (Printf.sprintf "%S is a keyword: quote it to use it as an ID" k)
    | None ->
        match peek p with
        | Lbrace -> group p scope; scope
        | Id _ ->
            let v = node_id p in
            (match peek p with
             | Equal ->
                 advance p;
                 let value = id p in
                 p.gattrs <- (v, value) :: p.gattrs
             | Arrow | Dash -> edges p scope (Single v)
             | _ ->
                 let a = attr_lists p in
                 emit p (Node (v, merge a scope.node_defaults)));
            scope
        | t -> fail p (Printf.sprintf "expected a statement, not %s" (describe t))

(* a subgraph as a statement: a [Group], unless it is the start of an edge,
   [{a b} -> c], and then its statements are read as if outside it *)
and group p scope =
    let (name, a, body, vs) = subgraph p scope in
    if peek p = Arrow || peek p = Dash then begin
        List.iter (emit p) body;
        edges p scope (Many vs)
    end
    else emit p (Group (name, a, body))

(* [subgraph name { ... }], [subgraph { ... }] or [{ ... }]: its name, its
   attributes, its statements and its vertices *)
and subgraph p scope =
    let name =
        if keyword p = Some "subgraph" then begin
            advance p;
            (match peek p with Id _ -> id p | _ -> "")
        end
        else "" in
    expect p Lbrace;
    let group = ref [] in
    let gattrs = p.gattrs and out = p.out in
    p.gattrs <- []; p.out <- [];
    p.groups <- group :: p.groups;
    statements p scope;
    expect p Rbrace;
    p.groups <- List.tl p.groups;
    let a = last_wins (List.rev p.gattrs) and body = List.rev p.out in
    p.gattrs <- gattrs; p.out <- out;
    (name, a, body, List.rev !group)

(* a subgraph at the end of an edge: its statements, as if outside it *)
and operand_subgraph p scope =
    let (_, _, body, vs) = subgraph p scope in
    List.iter (emit p) body;
    Many vs

(* the edges from [first], if an edge operator follows *)
and edges p scope first =
    let rec operands acc =
        match peek p with
        | (Arrow | Dash) as t ->
            if t = Arrow && not p.directed then
                fail p "'->' in an undirected graph: write '--'";
            if t = Dash && p.directed then
                fail p "'--' in a directed graph: write '->'";
            advance p;
            let o =
                match peek p, keyword p with
                | Lbrace, _ | _, Some "subgraph" -> operand_subgraph p scope
                | Id _, None -> let v = node_id p in mention p v; Single v
                | t, _ -> fail p (Printf.sprintf "expected a vertex or a subgraph, not %s" (describe t))
            in
            operands (o :: acc)
        | _ -> List.rev acc
    in
    (match first with Single v -> mention p v | Many _ -> ());
    match operands [] with
    | [] -> ()  (* a subgraph on its own *)
    | rest ->
        let a = merge (attr_lists p) scope.edge_defaults in
        let rec pairs = function
            | x :: (y :: _ as rest) ->
                List.iter (fun u -> List.iter (fun v -> emit p (Link (u, v, a))) (vertices y))
                    (vertices x);
                pairs rest
            | _ -> ()
        in
        pairs (first :: rest)

let read src =
    try
        let p = { toks = lex src; i = 0; directed = true; gattrs = []; out = []; groups = [] } in
        if keyword p = Some "strict" then advance p;
        (match keyword p with
         | Some "digraph" -> p.directed <- true
         | Some "graph"   -> p.directed <- false
         | _ -> fail p (Printf.sprintf "expected 'graph' or 'digraph', not %s" (describe (peek p))));
        advance p;
        let name = match peek p with Id _ -> id p | _ -> "" in
        expect p Lbrace;
        statements p { node_defaults = []; edge_defaults = [] };
        expect p Rbrace;
        if peek p <> Eof then fail p (Printf.sprintf "expected the end, not %s" (describe (peek p)));
        Ok { doc_kind  = (if p.directed then View.Directed else View.Undirected);
             doc_name  = name;
             doc_attrs = last_wins (List.rev p.gattrs);
             doc_stmts = List.rev p.out }
    with Fail e -> Error e
