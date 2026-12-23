#!/usr/bin/env python3
"""Statistics about the Rocq theory: assumptions, admits, automation, proofs
and usage.

Two passes:

  static   Reads the .v files: declarations by kind, proof sizes, Qed vs
           Defined, Admitted / admit / give_up, axioms and parameters (global,
           or interface ones inside a Module Type), commands that turn off a
           kernel check (guard, positivity, universes), imports of standard
           libraries that declare axioms, custom tactics (Ltac, Ltac2, Tactic
           Notation) and hints with how often they are used, tactic
           frequencies, and which lemmas are referenced elsewhere (a textual
           heuristic).

  dynamic  Asks Rocq, with [Print Assumptions], what every named declaration
           (theorems, definitions, fixpoints, instances, inductive types,
           classes) depends on: axioms, whether declared here, imported or
           introduced by a tactic, and constants accepted with a kernel check
           turned off. Declarations inside a functor (e.g. AdjGraph.Make) are
           checked through the modules that instantiate it (e.g.
           ListImpl.NatGraph), also when that happens inside another functor
           or with [Include]; a functor that is never instantiated is
           reported as unchecked. A module sealed by a signature
           ([Module M : SIG], e.g. UGraph.Make) hides what SIG doesn't
           name, also of a functor it includes (UGraph.Core), so that
           can't be asked about by name: it is counted as
           hidden. Its assumptions still show in the public declarations
           that use it, and it is reported as unchecked if none does.

Usage (from the repository root; needs rocq and dune on PATH, e.g. under
`opam exec --`):

  scripts/theory_stats.py                    report on src/theory (logical name Fungi)
  scripts/theory_stats.py --timing           also time each file's compilation
  scripts/theory_stats.py --json             machine-readable output
  scripts/theory_stats.py --check            exit 1 on any admit, global axiom, disabled
                                             check, or declaration that is not closed
  scripts/theory_stats.py --theory DIR=NAME  another theory (repeatable)
  scripts/theory_stats.py --no-build         skip `dune build` first
  scripts/theory_stats.py --no-dynamic       skip Print Assumptions
  scripts/theory_stats.py --no-cache         ask Rocq again about every declaration

The answers of Print Assumptions are kept in _build/theory_stats/, for each
module, under a key of its .vo, the .vo of the modules of the theory it
depends on, and the version of Rocq: a later run asks only about the
modules whose key changed. All the questions go to one `rocq repl`, which
reports a declaration it cannot find and goes on.
"""

import argparse
import hashlib
import json
import os
import re
import shutil
import subprocess
import sys
import tempfile
import time
from collections import Counter, defaultdict
from dataclasses import dataclass, field

THEOREM_KINDS = {"Lemma", "Theorem", "Corollary", "Proposition", "Fact", "Remark", "Example"}
DEFINITION_KINDS = {"Definition", "Fixpoint", "CoFixpoint", "Function"}
TYPE_KINDS = {"Record", "Structure", "Inductive", "CoInductive", "Variant"}
AXIOM_KINDS = {"Axiom", "Axioms", "Conjecture"}
PARAMETER_KINDS = {"Parameter", "Parameters"}
# outside a section these declare axioms, too
SECTION_KINDS = {"Hypothesis", "Hypotheses", "Variable", "Variables"}
CUSTOM_TACTIC_KINDS = {"Ltac", "Ltac2", "Tactic Notation", "Ltac2 Notation"}
TERMINATORS = {"Qed", "Defined", "Admitted", "Abort", "Save"}

TACTICS = set("""
intro intros revert generalize clear rename set pose remember specialize
apply eapply exact eexact refine assert enough cut
rewrite erewrite setoid_rewrite subst replace
unfold fold simpl cbn cbv lazy hnf red compute vm_compute native_compute change pattern
destruct edestruct induction elim case case_eq inversion injection discriminate
split left right exists eexists constructor econstructor
reflexivity symmetry transitivity f_equal congruence
assumption eassumption trivial auto eauto easy now tauto intuition firstorder
lia nia lra ring field typeclasses
contradiction exfalso absurd
try repeat do solve first progress idtac fail
""".split())

# tactics that search for a proof rather than take a step
AUTOMATION = {"auto", "eauto", "trivial", "easy", "now", "tauto", "intuition", "firstorder",
              "congruence", "lia", "nia", "lra", "ring", "field", "typeclasses", "autorewrite",
              "autounfold", "solve"}

# last component of a standard library module -> the axiom it brings
AXIOM_LIBS = {
    "Classical": "excluded middle (classic)",
    "Classical_Prop": "excluded middle (classic)",
    "Classical_Pred_Type": "excluded middle (classic)",
    "ClassicalEpsilon": "Hilbert's epsilon, excluded middle",
    "ClassicalChoice": "relational choice, excluded middle",
    "ClassicalDescription": "definite description, excluded middle",
    "ClassicalUniqueChoice": "unique choice, excluded middle",
    "ClassicalFacts": "none of its own: classical principles as hypotheses",
    "Epsilon": "Hilbert's epsilon",
    "IndefiniteDescription": "indefinite description",
    "Description": "definite description",
    "FunctionalExtensionality": "functional extensionality",
    "PropExtensionality": "propositional extensionality",
    "ProofIrrelevance": "proof irrelevance",
    "JMeq": "JMeq_eq",
    "Eqdep": "eq_rect_eq (uniqueness of identity proofs)",
    "Equality": "eq_rect_eq / JMeq_eq (dependent destruction, dependent induction)",
    "Program": "eq_rect_eq / JMeq_eq (dependent destruction, dependent induction)",
    "Reals": "the axioms of the real numbers",
    "Raxioms": "the axioms of the real numbers",
    "Rdefinitions": "the axioms of the real numbers",
}

DECL_RE = re.compile(
    r"^(?:#\[[^\]]*\]\s*)*"
    r"(?:(?:Local|Global|Polymorphic|Monomorphic|Program|Private|Cumulative|NonCumulative|Export)\s+)*"
    r"(Lemma|Theorem|Corollary|Proposition|Fact|Remark|Example|Definition|Fixpoint|CoFixpoint|"
    r"Let|Function|Instance|Class|Record|Structure|Inductive|CoInductive|Variant|Axioms?|"
    r"Parameters?|Conjecture|Hypothes[ie]s|Variables?|Module\s+Type|Module|Section|End|"
    r"Tactic\s+Notation|Ltac2\s+Notation|Ltac2|Ltac|Create\s+HintDb|Hint)\b\s*([A-Za-z_][\w']*)?"
)
IDENT_RE = re.compile(r"[A-Za-z_][\w']*(?:\.[A-Za-z_][\w']*)*")
STRING_RE = re.compile(r'"(?:[^"]|"")*"')
ADMIT_RE = re.compile(r"\b(admit|give_up)\b")
UNSAFE_RE = re.compile(
    r"\b(?:Local\s+|Global\s+)?Unset\s+(Guard|Positivity|Universe)\s+Checking\b|"
    r"#\[\s*bypass_check\s*\(([^)]*)\)")
DB_USE_RE = re.compile(
    r"\b(?:auto|eauto|trivial|autorewrite|autounfold|firstorder|typeclasses\s+eauto)\b"
    r"[^.;|\]]*?\bwith\s+((?:[\w']+\s*)+)")


# --------------------------------------------------------------------------
# Lexing: comments out, sentences in
# --------------------------------------------------------------------------

def strip_comments(text):
    """Blank out (nested) comments, keeping newlines so that line numbers
    survive, and strings. Returns (code, set of comment lines)."""
    out = []
    i, n, depth, line = 0, len(text), 0, 1
    comment_lines = set()
    in_string = False
    while i < n:
        c = text[i]
        if c == "\n":
            line += 1
            out.append(c)
            i += 1
            continue
        if depth > 0:
            # strings inside comments are lexed too: "*)" in one does not close
            if c == '"':
                in_string = not in_string
            elif not in_string and text.startswith("(*", i):
                depth += 1
                out.append("  ")
                i += 2
                continue
            elif not in_string and text.startswith("*)", i):
                depth -= 1
                out.append("  ")
                i += 2
                continue
            comment_lines.add(line)
            out.append(" ")
            i += 1
            continue
        if in_string:
            if c == '"':
                in_string = False
            out.append(c)
            i += 1
            continue
        if text.startswith("(*", i):
            depth += 1
            comment_lines.add(line)
            out.append("  ")
            i += 2
            continue
        if c == '"':
            in_string = True
        out.append(c)
        i += 1
    return "".join(out), comment_lines


@dataclass
class Sentence:
    line: int
    end_line: int
    text: str


def sentences(code):
    """Split comment-free code into vernacular sentences: a sentence ends at a
    '.' outside a string, followed by whitespace or the end of the file."""
    result = []
    start, line, start_line = 0, 1, None
    in_string = False
    n = len(code)
    for i, c in enumerate(code):
        if c == "\n":
            line += 1
            continue
        if start_line is None and not c.isspace():
            start_line = line
        if c == '"':
            in_string = not in_string
            continue
        if (not in_string and c == "." and (i + 1 == n or code[i + 1].isspace())
                and (i == 0 or code[i - 1] != ".")):
            text = " ".join(code[start:i + 1].split())
            if text:
                result.append(Sentence(start_line or line, line, text))
            start, start_line = i + 1, None
    return result


def without_strings(text):
    return STRING_RE.sub(" ", text)


# --------------------------------------------------------------------------
# Static pass
# --------------------------------------------------------------------------

@dataclass
class Decl:
    kind: str
    name: str
    file: str
    line: int
    qualname: str = ""          # logical name, if reachable outside any functor
    functor: str = ""           # enclosing functor's logical name, if any
    below: str = ""             # modules between that functor and it ("A.B."), if any
    in_module_type: bool = False
    module_type: str = ""       # enclosing Module Type, if any
    in_section: bool = False
    interactive: bool = False   # proved / defined with tactics
    proof_lines: int = 0
    terminator: str = ""
    admits: int = 0
    words: set = field(default_factory=set)  # identifiers used in its proof
    detail: str = ""            # hints: what and where


@dataclass
class FileStats:
    path: str
    logical: str
    lines: int = 0
    blank_lines: int = 0
    comment_lines: int = 0
    decls: list = field(default_factory=list)
    proof_words: Counter = field(default_factory=Counter)
    db_uses: Counter = field(default_factory=Counter)
    # (enclosing functor or "", module path in it or qualified module, functor ref)
    instantiations: list = field(default_factory=list)
    type_includes: list = field(default_factory=list)  # (signature, one that it includes)
    sealed: dict = field(default_factory=dict)          # module or functor -> its signature
    identifiers: Counter = field(default_factory=Counter)
    unsafe: list = field(default_factory=list)            # (what, line)
    imports: list = field(default_factory=list)           # (module, axiom, line)
    required: list = field(default_factory=list)          # modules it requires, full names


def logical_name(root, logical, path):
    rel = os.path.relpath(path, root)
    parts = rel[:-2].split(os.sep)  # drop ".v"
    return ".".join([logical] + parts)


def scan_file(root, logical, path):
    with open(path, encoding="utf-8") as fh:
        text = fh.read()
    code, comment_lines = strip_comments(text)
    raw_lines = text.split("\n")
    st = FileStats(path=path, logical=logical_name(root, logical, path))
    st.lines = len(raw_lines)
    st.blank_lines = sum(1 for l in raw_lines if not l.strip())
    st.comment_lines = len(comment_lines)

    # stack of (kind, name): kind in {"module", "functor", "type", "section"}
    stack = []
    current = None   # declaration whose proof is open
    in_proof = False

    def module_path():
        return [name for kind, name in stack if kind == "module"]

    def instance_path(inner):
        """Where a functor applied here ends up: (enclosing functor, the path
        below it), or ("", the full path) outside functors."""
        last = max((i for i, (kind, _) in enumerate(stack) if kind == "functor"), default=None)
        below = [name for kind, name in stack[0 if last is None else last + 1:] if kind == "module"]
        if last is None:
            return "", ".".join([st.logical] + below + inner)
        return enclosing_functor(), ".".join(below + inner)

    def enclosing_functor():
        for i in range(len(stack) - 1, -1, -1):
            if stack[i][0] == "functor":
                path = [name for kind, name in stack[:i + 1] if kind in ("module", "functor")]
                return ".".join([st.logical] + path)
        return ""

    def close_proof(s, how):
        nonlocal current, in_proof
        if current is not None:
            current.proof_lines = s.end_line - current.line + 1
            current.terminator = how
        current, in_proof = None, False

    for s in sentences(code):
        plain = without_strings(s.text)
        for ident in IDENT_RE.findall(plain):
            st.identifiers[ident.split(".")[-1]] += 1

        for m in UNSAFE_RE.finditer(s.text):
            what = (f"Unset {m.group(1)} Checking" if m.group(1)
                    else f"bypass_check({m.group(2).strip()})")
            st.unsafe.append((what, s.line))

        req = re.match(r"^(?:From\s+([\w.]+)\s+)?Require\s+(?:Import\s+|Export\s+)?(.*)\.$", s.text)
        if req and not in_proof:
            for mod in req.group(2).split():
                st.required.append(f"{req.group(1)}.{mod}" if req.group(1) else mod)
                last = mod.split(".")[-1]
                # the Classical family (Classical, Classical_Prop, ClassicalEpsilon,
                # Classical_sets, ...) by prefix, so modules not listed are flagged too
                axiom = AXIOM_LIBS.get(last) or (
                    "classical logic (see Print Assumptions)" if last.startswith("Classical") else None)
                if axiom:
                    full = f"{req.group(1)}.{mod}" if req.group(1) else mod
                    st.imports.append((full, axiom, s.line))
            continue

        bare = s.text[:-1].strip()
        if bare in TERMINATORS or re.match(r"^Save\s+\w+$", bare):
            close_proof(s, bare.split()[0])
            continue

        # [Include F X] puts the contents of F in the enclosing module
        inc = re.match(r"^Include\s+(?!Type\b)([\w.']+)", bare)
        if inc and not in_proof:
            types = [name for kind, name in stack if kind == "type"]
            if types:
                st.type_includes.append((types[-1], inc.group(1).split(".")[-1]))
            else:
                st.instantiations.append((*instance_path([]), inc.group(1)))
            continue

        m = DECL_RE.match(s.text)
        if m and not in_proof:
            kind = " ".join(m.group(1).split())
            name = m.group(2) or ""
            # [with Definition x := y] in a module type is a constraint, not a body
            text = re.sub(r"\bwith\s+(?:Definition|Module)\s+[\w.']+\s*:=\s*[\w.']+", "", s.text)
            has_body = ":=" in text
            in_section = any(k == "section" for k, _ in stack)
            if kind == "Module Type":
                if not has_body:
                    stack.append(("type", name))
                continue
            if kind == "Module":
                if has_body:
                    ref = text.split(":=", 1)[1].split()[0].rstrip(".")
                    st.instantiations.append((*instance_path([name]), ref))
                else:
                    # [Module F (X : T) ...] takes parameters: a functor
                    is_functor = re.match(r"^Module\s+[\w']+\s*\(", s.text) is not None
                    stack.append(("functor" if is_functor else "module", name))
                    # [Module M (X : T) : SIG.] is sealed; [<: SIG] is not
                    head = re.sub(r"\([^()]*\)", " ", s.text)
                    sig = re.match(r"^Module\s+[\w']+\s*:\s*([\w.']+)", head)
                    if sig:
                        scope = [n for k, n in stack if k in ("module", "functor")]
                        st.sealed[".".join([st.logical] + scope)] = sig.group(1).rstrip(".").split(".")[-1]
                continue
            if kind == "Section":
                stack.append(("section", name))
                continue
            if kind == "End":
                if stack:
                    stack.pop()
                continue
            if kind in SECTION_KINDS and in_section:
                continue  # section variables are discharged at [End]
            if kind == "Tactic Notation" or kind == "Ltac2 Notation":
                lit = re.search(r'"([^"]+)"', s.text)
                name = lit.group(1) if lit else name
            detail = ""
            if kind == "Hint":
                rest = re.sub(r"^.*?\bHint\s+", "", s.text)[:-1]
                body, _, dbs = rest.rpartition(" : ") if " : " in rest else (rest, "", "core")
                sub = name  # Resolve, Rewrite, Mode, Extern, ...
                items = body.split(None, 1)[1] if len(body.split(None, 1)) > 1 else ""
                detail = f"{sub} {items}".strip() + f" : {dbs.strip()}"
            in_type = any(k == "type" for k, _ in stack)
            functor = "" if in_type else enclosing_functor()
            d = Decl(kind=kind, name=name, file=path, line=s.line, in_module_type=in_type,
                     functor=functor, in_section=in_section, detail=detail)
            if in_type:
                d.module_type = [n for k, n in stack if k == "type"][-1]
            if name and not in_type and not functor:
                d.qualname = ".".join([st.logical] + module_path() + [name])
            elif functor:
                below = instance_path([])[1]
                d.below = below + "." if below else ""
            # interactive: theorem kinds always; Definition / Instance / Fixpoint
            # without a body (proved with tactics)
            if kind in THEOREM_KINDS or (kind in DEFINITION_KINDS | {"Instance"} and not has_body):
                d.interactive = True
                current = d
            st.decls.append(d)
            continue

        if s.text.startswith("Proof"):
            in_proof = True
            # [Proof term.] closes at once
            if bare != "Proof" and not re.match(r"^Proof\s+(with|using)\b", bare):
                close_proof(s, "Proof term")
            continue

        if current is not None:
            # a tactic sentence
            words = re.findall(r"[A-Za-z_][\w']*", plain)
            st.proof_words.update(words)
            current.words.update(words)
            current.admits += len(ADMIT_RE.findall(plain))
            for db_m in DB_USE_RE.finditer(plain):
                for db in db_m.group(1).split():
                    st.db_uses[db] += 1

    return st


# --------------------------------------------------------------------------
# Dynamic pass: Print Assumptions
# --------------------------------------------------------------------------

def checkable(d):
    if not d.name or d.in_module_type:
        return False
    if d.kind == "Let":  # section-local
        return False
    return (d.kind in THEOREM_KINDS or d.kind in DEFINITION_KINDS or d.kind in TYPE_KINDS
            or d.kind in {"Instance", "Class"})


def resolve_functor(ref, functors, required=()):
    """The functor [ref] names: when several files have one of that name, the
    one in a file that is required, so the answer does not depend on the
    order of a set."""
    found = sorted(f for f in functors if f == ref or f.endswith("." + ref))
    for f in found:
        if any(f.startswith(m + ".") for m in required):
            return f
    return found[0] if found else None


def assumption_queries(all_stats):
    """[(query name, Decl)] for every checkable declaration, the declarations
    inside never-instantiated functors, and those hidden by a signature."""
    functors = {d.functor for st in all_stats for d in st.decls if d.functor}
    # ...and those that declare nothing themselves, only apply other functors
    functors |= {outer for st in all_stats for outer, _, _ in st.instantiations if outer}
    instances = defaultdict(list)  # functor -> [instantiating module]
    applied = []                   # (functor, the functor it is applied in, path)
    for st in all_stats:
        for outer, path, ref in st.instantiations:
            # a functor of the same file first
            local = f"{st.logical}.{ref}"
            f = local if local in functors else resolve_functor(ref, functors, st.required)
            if f:
                applied.append((f, outer, path))
    # One applied inside another functor exists in every instance of that one,
    # which may itself be applied inside a third: repeat until nothing is new.
    changed = True
    while changed:
        changed = False
        for f, outer, path in applied:
            found = [path] if not outer else [
                ".".join(filter(None, [mod, path])) for mod in instances.get(outer, [])]
            for mod in found:
                if mod not in instances[f]:
                    instances[f].append(mod)
                    changed = True
    # A functor included ([Include F X], path "") in a sealed one is sealed
    # too: in its instances, only the names of that signature are visible.
    sealed = {m: sig for st in all_stats for m, sig in st.sealed.items()}
    inherited = defaultdict(set)   # functor -> signatures that seal it
    for f, outer, path in applied:
        if not path and outer in sealed:
            inherited[f].add(sealed[outer])
    public = defaultdict(set)      # signature -> the names in it
    for st in all_stats:
        for d in st.decls:
            if d.module_type:
                public[d.module_type].add(d.name)
    # a signature also has the names of those it includes
    includes = [pair for st in all_stats for pair in st.type_includes]
    for _ in includes:             # enough rounds for the longest chain
        for outer, inner in includes:
            public[outer] |= public[inner]
    queries, unchecked, hidden = [], [], []
    for st in all_stats:
        for d in st.decls:
            if not checkable(d):
                continue
            scope = d.functor or d.qualname.rpartition(".")[0]
            seals = ({st.sealed[scope]} if scope in st.sealed else set()) | inherited.get(d.functor, set())
            if any(d.name not in public[sig] for sig in seals):
                # nothing else in the file mentions it: no public one uses it
                (hidden if st.identifiers[d.name] > 1 else unchecked).append(d)
                continue
            if d.qualname:
                queries.append((d.qualname, d))
            elif d.functor:
                mods = instances.get(d.functor, [])
                if not mods:
                    unchecked.append(d)
                for mod in mods:
                    queries.append((mod + "." + d.below + d.name, d))
    return queries, unchecked, hidden


CACHE_VERSION = 1
CACHE_FILE = os.path.join("_build", "theory_stats", "assumptions.json")


def owner_module(query, modules):
    """The module whose .vo holds [query]: the longest one it starts with."""
    best = ""
    for m in modules:
        if query.startswith(m + ".") and len(m) > len(best):
            best = m
    return best


def vo_file(module, theories):
    for root, logical in theories["roots"]:
        if module.startswith(logical + "."):
            return os.path.join(root, *module[len(logical) + 1:].split(".")) + ".vo"
    return None


def module_keys(all_stats, theories, rocq):
    """A key for each module that changes when its .vo, or the .vo of any
    module of the theory it depends on, does, or Rocq does. A change in a
    dependency's proofs need not change the module's own .vo, so it is not
    enough by itself."""
    modules = [st.logical for st in all_stats]
    digest = {}
    for m in modules:
        f = vo_file(m, theories)
        try:
            with open(f, "rb") as fh:
                digest[m] = hashlib.sha256(fh.read()).hexdigest()
        except (OSError, TypeError):
            digest[m] = None
    deps = {}
    for st in all_stats:
        deps[st.logical] = {m for r in st.required for m in modules
                            if m != st.logical and (m == r or m.endswith("." + r))}
    closure = {}

    def close(m, seen):
        if m in closure:
            return closure[m]
        out = set()
        for d in deps.get(m, ()):
            if d not in seen:
                out |= {d} | close(d, seen | {d})
        closure[m] = out
        return out

    try:
        version = subprocess.run([rocq, "--version"], capture_output=True, text=True).stdout.strip()
    except OSError:
        version = ""
    keys = {}
    for m in modules:
        if digest[m] is None:
            keys[m] = None
            continue
        parts = [str(CACHE_VERSION), version, digest[m]]
        parts += [f"{d}={digest[d]}" for d in sorted(close(m, {m}))]
        keys[m] = hashlib.sha256("\n".join(parts).encode()).hexdigest()
    return keys


def load_cache():
    try:
        with open(CACHE_FILE) as fh:
            data = json.load(fh)
        return data.get("modules", {}) if data.get("version") == CACHE_VERSION else {}
    except (OSError, ValueError):
        return {}


def save_cache(entries):
    os.makedirs(os.path.dirname(CACHE_FILE), exist_ok=True)
    tmp = CACHE_FILE + ".tmp"
    with open(tmp, "w") as fh:
        json.dump({"version": CACHE_VERSION, "modules": entries}, fh)
    os.replace(tmp, CACHE_FILE)


def run_assumptions(queries, all_stats, theories, rocq, use_cache=True):
    """Print Assumptions for each query. Returns {query: [assumptions]} ([]
    means closed), {query: error} for queries Rocq rejected, and how many
    came from the cache.

    The results of a module are kept in CACHE_FILE, under the key of
    [module_keys]; only the modules whose key changed are asked again. Those
    queries go to one [rocq repl], which reports an error and goes on, so a
    bad query costs nothing more."""
    modules = [st.logical for st in all_stats]
    keys = module_keys(all_stats, theories, rocq)
    cache = load_cache() if use_cache else {}
    results, errors, pending = {}, {}, []
    owner = {}
    for q, _ in queries:
        m = owner[q] = owner_module(q, modules)
        entry = cache.get(m)
        if entry and keys.get(m) and entry.get("key") == keys[m]:
            if q in entry.get("results", {}):
                results[q] = entry["results"][q]
                continue
            if q in entry.get("errors", {}):
                errors[q] = entry["errors"][q]
                continue
        pending.append(q)
    cached = len(results) + len(errors)
    if pending:
        print(f"theory_stats: Print Assumptions for {len(pending)} declarations "
              f"({cached} unchanged, from the cache)", file=sys.stderr, flush=True)
        fresh, bad = ask_rocq(pending, sorted({owner[q] for q in pending if owner[q]}), theories, rocq)
        results.update(fresh)
        errors.update(bad)
    entries = {}
    for q, _ in queries:
        m = owner[q]
        if not keys.get(m):
            continue
        e = entries.setdefault(m, {"key": keys[m], "results": {}, "errors": {}})
        if q in results:
            e["results"][q] = results[q]
        elif q in errors:
            e["errors"][q] = errors[q]
    save_cache(entries)
    return results, errors, cached


def ask_rocq(pending, modules, theories, rocq):
    lines = [f"Require {m}." for m in modules]
    for q in pending:
        lines.append(f'Goal True. idtac "@@BEGIN {q}". Abort.')
        lines.append(f"Print Assumptions {q}.")
    cmd = [rocq, "repl", "-q"]
    for root, logical in theories["roots"]:
        cmd += ["-R", root, logical]
    proc = subprocess.run(cmd, input="\n".join(lines) + "\n", capture_output=True, text=True)
    # An error repeats its command ("> Print Assumptions X."), then says why,
    # up to the next prompt or blank line.
    errors, cmd_line, why = {}, None, None
    for line in proc.stderr.splitlines() + [""]:
        if line.startswith("> ") and not line.lstrip("> ").startswith("^"):
            cmd_line, why = line[2:].strip(), None
        elif line.startswith("Error:"):
            why = [line]
        elif why is not None and line.strip() and not line.startswith("Rocq <"):
            why.append(line.strip())
        elif why is not None:
            text = " ".join(why)
            m = re.match(r"^Print Assumptions (\S+)\.$", cmd_line or "")
            if m:
                errors[m.group(1)] = text
            elif cmd_line and cmd_line.startswith("Require"):
                raise RuntimeError(f"rocq failed: {cmd_line}: {text}")
            why = None
    results = {}
    parse_assumptions(proc.stdout, results)
    found = {q: results[q] for q in pending if q in results and q not in errors}
    # a query with neither an answer nor an error: Rocq stopped
    for q in pending:
        if q not in found and q not in errors:
            errors[q] = "no answer from rocq"
    return found, errors


UNSAFE_LINES = [
    (re.compile(r"^(\S+) is assumed to be guarded\.?$"), "guard checking off"),
    (re.compile(r"^(\S+) is assumed to be positive\.?$"), "positivity checking off"),
    (re.compile(r"^(\S+) relies on an unsafe hierarchy\.?$"), "universe checking off"),
    (re.compile(r"^(\S+) relies on .*$"), "unsafe"),
]


def parse_assumptions(out, results):
    """The answers in [out], after each "@@BEGIN query" line. A query that
    has none (Rocq rejected it) is left out."""
    current, found, collecting, answered = None, [], False, False

    def keep():
        if current is not None and answered:
            results[current] = found

    for line in out.splitlines():
        m = re.match(r"^@@BEGIN (\S+)$", line.strip())
        if m:
            keep()
            current, found, collecting, answered = m.group(1), [], False, False
            continue
        if current is None:
            continue
        if line.startswith("Closed under the global context"):
            collecting, answered = False, True
        elif re.match(r"^(Axioms|Section Variables|Opaque constants|Transparent constants):", line):
            collecting = line.startswith("Axioms") or line.startswith("Section Variables")
            answered = True
        elif re.match(r"^\d+ goals?$", line.strip()) or line.startswith("Fetching opaque proofs"):
            # the repl shows the goal of the next marker
            collecting = False
        elif collecting and line and not line[0].isspace() and not line.startswith(":"):
            for pat, label in UNSAFE_LINES:
                um = pat.match(line.strip())
                if um:
                    found.append(f"{um.group(1)} ({label})")
                    break
            else:
                # "name : type", or "name" with the type on the next lines
                found.append(line.split(" : ", 1)[0].split()[0])
    keep()


# --------------------------------------------------------------------------
# Timing
# --------------------------------------------------------------------------

def time_files(theories, rocq):
    times = {}
    with tempfile.TemporaryDirectory() as tmp:
        for build_root, logical in theories["roots"]:
            for dirpath, _, files in os.walk(build_root):
                for f in sorted(files):
                    if not f.endswith(".v"):
                        continue
                    path = os.path.join(dirpath, f)
                    cmd = [rocq, "compile"]
                    for root, lg in theories["roots"]:
                        cmd += ["-R", root, lg]
                    # the target must have the source's name
                    cmd += ["-o", os.path.join(tmp, f[:-2] + ".vo"), path]
                    t0 = time.perf_counter()
                    proc = subprocess.run(cmd, capture_output=True, text=True)
                    elapsed = time.perf_counter() - t0
                    times[logical_name(build_root, logical, path)] = (
                        elapsed if proc.returncode == 0 else None)
    return times


# --------------------------------------------------------------------------
# Report
# --------------------------------------------------------------------------

def is_global_assumption(d):
    if d.in_module_type:
        return False
    return (d.kind in AXIOM_KINDS or d.kind in PARAMETER_KINDS
            or (d.kind in SECTION_KINDS and not d.in_section))


def build_report(all_stats, assumptions, errors, unchecked, hidden, queries, timing):
    rel = os.path.relpath
    decls = [d for st in all_stats for d in st.decls]
    theorems = [d for d in decls if d.kind in THEOREM_KINDS]
    proofs = [d for d in decls if d.terminator]
    admitted = [d for d in decls if d.terminator == "Admitted" or d.admits]
    global_axioms = [d for d in decls if is_global_assumption(d)]
    interface = [d for d in decls if d.in_module_type and d.kind in AXIOM_KINDS | PARAMETER_KINDS]
    custom = [d for d in decls if d.kind in CUSTOM_TACTIC_KINDS]
    hints = [d for d in decls if d.kind == "Hint"]
    hint_dbs = [d for d in decls if d.kind == "Create HintDb"]

    idents, proof_words, db_uses = Counter(), Counter(), Counter()
    for st in all_stats:
        idents.update(st.identifiers)
        proof_words.update(st.proof_words)
        db_uses.update(st.db_uses)
    # references to each theorem's name outside its own statement
    usage = {d.name: idents[d.name] - 1 for d in theorems}
    tactic_names = TACTICS | {d.name for d in custom}
    tactics = Counter({t: c for t, c in proof_words.items() if t in tactic_names})
    automated = [d for d in proofs if d.words & (AUTOMATION | {c.name for c in custom})]

    dyn = []
    for q, d in queries:
        if q in errors:
            dyn.append({"name": q, "status": "error", "detail": errors[q]})
        elif q in assumptions:
            axs = assumptions[q]
            dyn.append({"name": q, "kind": d.kind, "status": "closed" if not axs else "assumes",
                        "axioms": axs, "file": rel(d.file), "line": d.line})
    used_axioms = Counter(a for r in dyn for a in r.get("axioms", []))

    files = []
    for st in all_stats:
        kinds = Counter(d.kind for d in st.decls)
        secs = None
        if timing and st.logical in timing:
            secs = "fail" if timing[st.logical] is None else round(timing[st.logical], 2)
        files.append({
            "file": rel(st.path),
            "logical": st.logical,
            "lines": st.lines,
            "blank": st.blank_lines,
            "comment": st.comment_lines,
            "code": st.lines - st.blank_lines - st.comment_lines,
            "declarations": dict(kinds),
            "proof_lines": sum(d.proof_lines for d in st.decls if d.terminator),
            "proofs": sum(1 for d in st.decls if d.terminator),
            "seconds": secs,
        })

    return {
        "summary": {
            "files": len(all_stats),
            "lines": sum(f["lines"] for f in files),
            "code_lines": sum(f["code"] for f in files),
            "theorems": len(theorems),
            "definitions": sum(1 for d in decls if d.kind in DEFINITION_KINDS),
            "instances": sum(1 for d in decls if d.kind == "Instance"),
            "classes": sum(1 for d in decls if d.kind == "Class"),
            "types": sum(1 for d in decls if d.kind in TYPE_KINDS),
            "proofs": len(proofs),
            "proof_lines": sum(d.proof_lines for d in proofs),
            "terminators": dict(Counter(d.terminator for d in proofs)),
            "admitted": len(admitted),
            "global_axioms": len(global_axioms),
            "unsafe_commands": sum(len(st.unsafe) for st in all_stats),
            "axiom_imports": sum(len(st.imports) for st in all_stats),
            "interface_axioms": sum(1 for d in interface if d.kind in AXIOM_KINDS),
            "interface_parameters": sum(1 for d in interface if d.kind in PARAMETER_KINDS),
            "checked": len(dyn),
            "closed": sum(1 for r in dyn if r["status"] == "closed"),
            "not_closed": sum(1 for r in dyn if r["status"] == "assumes"),
            "errors": len(errors),
            "unchecked": len(unchecked),
            "hidden": len(hidden),
            "custom_tactics": len(custom),
            "hints": len(hints),
            "hint_dbs": len(hint_dbs),
            "proofs_with_automation": len(automated),
        },
        "files": files,
        "admitted": [{"name": d.name, "file": rel(d.file), "line": d.line,
                      "how": d.terminator if d.terminator == "Admitted" else "admit/give_up"}
                     for d in admitted],
        "global_axioms": [{"name": d.name, "kind": d.kind, "file": rel(d.file), "line": d.line}
                          for d in global_axioms],
        "unsafe_commands": [{"what": w, "file": rel(st.path), "line": l}
                            for st in all_stats for w, l in st.unsafe],
        "axiom_imports": [{"module": m, "axiom": a, "file": rel(st.path), "line": l}
                          for st in all_stats for m, a, l in st.imports],
        "interface_axioms": sorted({(rel(d.file), f"{d.module_type}.{d.name}")
                                    for d in interface if d.kind in AXIOM_KINDS}),
        "interface_parameters": sorted({(rel(d.file), f"{d.module_type}.{d.name}")
                                        for d in interface if d.kind in PARAMETER_KINDS}),
        "assumptions": dyn,
        "axioms_used": used_axioms.most_common(),
        "unchecked": [{"name": d.name, "functor": d.functor, "file": rel(d.file), "line": d.line}
                      for d in unchecked],
        "hidden": [{"name": d.name, "file": rel(d.file), "line": d.line} for d in hidden],
        "automation": {
            "custom_tactics": [{"name": d.name, "kind": d.kind, "file": rel(d.file), "line": d.line,
                                "uses": proof_words[d.name]} for d in custom],
            "hints": [{"hint": d.detail, "file": rel(d.file), "line": d.line} for d in hints],
            "hint_dbs": [{"name": d.name, "file": rel(d.file), "line": d.line,
                          "uses": db_uses[d.name]} for d in hint_dbs],
            "db_uses": dict(db_uses),
            "automation_calls": {t: proof_words[t] for t in sorted(AUTOMATION) if proof_words[t]},
        },
        "longest_proofs": [{"name": d.name, "lines": d.proof_lines, "file": rel(d.file),
                            "line": d.line}
                           for d in sorted(proofs, key=lambda d: -d.proof_lines)[:10]],
        "most_used": [{"name": n, "references": c}
                      for n, c in sorted(usage.items(), key=lambda kv: -kv[1])[:10] if c > 0],
        "unreferenced": sorted(n for n, c in usage.items() if c <= 0),
        "tactics": tactics.most_common(20),
    }


def print_report(r):
    s = r["summary"]
    print("== Theory statistics ==\n")
    print(f"files {s['files']}, lines {s['lines']} ({s['code_lines']} code)")
    print(f"theorems {s['theorems']}, definitions {s['definitions']}, instances {s['instances']}, "
          f"classes {s['classes']}, inductive types/records {s['types']}")
    term = ", ".join(f"{k} {v}" for k, v in sorted(s["terminators"].items()))
    print(f"proofs {s['proofs']} ({term}), {s['proof_lines']} lines of proof")
    print()

    print("-- Soundness --")
    print(f"admitted / admit:            {s['admitted']}")
    print(f"global axioms/parameters:    {s['global_axioms']}")
    print(f"kernel checks turned off:    {s['unsafe_commands']}")
    print(f"imports declaring axioms:    {s['axiom_imports']} (used only if a proof relies on them)")
    print(f"interface axioms:            {s['interface_axioms']} "
          f"(in Module Types, over {s['interface_parameters']} parameters; "
          f"assumed of each implementation)")
    print(f"Print Assumptions:           {s['checked']} checked, {s['closed']} closed, "
          f"{s['not_closed']} with assumptions, {s['errors']} errors, {s['unchecked']} unchecked")
    if s["hidden"]:
        print(f"                             {s['hidden']} more hidden by a signature, "
              f"checked through the public ones that use them")
    for a in r["admitted"]:
        print(f"  ADMITTED  {a['name']}  ({a['file']}:{a['line']}, {a['how']})")
    for a in r["global_axioms"]:
        print(f"  AXIOM     {a['name']}  ({a['kind']}, {a['file']}:{a['line']})")
    for u in r["unsafe_commands"]:
        print(f"  UNSAFE    {u['what']}  ({u['file']}:{u['line']})")
    for i in r["axiom_imports"]:
        print(f"  IMPORT    {i['module']}: {i['axiom']}  ({i['file']}:{i['line']})")
    for a in r["assumptions"]:
        if a["status"] == "assumes":
            print(f"  ASSUMES   {a['name']}: {', '.join(a['axioms'])}")
        elif a["status"] == "error":
            print(f"  ERROR     {a['name']}: {a['detail']}")
    for u in r["unchecked"]:
        print(f"  UNCHECKED {u['name']}  ({u['file']}:{u['line']}, its functor is never "
              f"instantiated, or a signature hides it and nothing uses it)")
    if r["axioms_used"]:
        print("  axioms used: " + ", ".join(f"{a} ({c})" for a, c in r["axioms_used"]))
    print()

    print("-- Files --")
    timed = any(f["seconds"] is not None for f in r["files"])
    header = f"{'file':42} {'code':>5} {'cmnt':>5} {'thm':>4} {'def':>4} {'inst':>4} {'proof ln':>8}"
    print(header + (f" {'secs':>6}" if timed else ""))
    for f in r["files"]:
        d = f["declarations"]
        thm = sum(v for k, v in d.items() if k in THEOREM_KINDS)
        dfn = sum(v for k, v in d.items() if k in DEFINITION_KINDS)
        row = (f"{f['file']:42} {f['code']:>5} {f['comment']:>5} {thm:>4} {dfn:>4} "
               f"{d.get('Instance', 0):>4} {f['proof_lines']:>8}")
        if timed:
            secs = f["seconds"]
            row += f" {secs:>6.2f}" if isinstance(secs, float) else f" {str(secs):>6}"
        print(row)
    print()

    for key, title in (("interface_axioms", "Interface axioms (assumed of every implementation)"),
                       ("interface_parameters", "Interface parameters (provided by every implementation)")):
        if r[key]:
            print(f"-- {title} --")
            by_file = defaultdict(list)
            for f, n in r[key]:
                by_file[f].append(n)
            for f, names in by_file.items():
                print(f"  {f}: {', '.join(names)}")
            print()

    a = r["automation"]
    print("-- Automation --")
    print(f"proofs using automation: {s['proofs_with_automation']} of {s['proofs']}")
    if a["automation_calls"]:
        print("  calls: " + ", ".join(f"{t} {c}" for t, c in a["automation_calls"].items()))
    print(f"custom tactics: {s['custom_tactics']}")
    for t in a["custom_tactics"]:
        print(f"  {t['kind']:15} {t['name']}  used {t['uses']}x  ({t['file']}:{t['line']})")
    print(f"hints: {s['hints']}")
    for h in a["hints"]:
        print(f"  Hint {h['hint']}  ({h['file']}:{h['line']})")
    print(f"hint databases: {s['hint_dbs']}")
    for h in a["hint_dbs"]:
        print(f"  {h['name']}  used {h['uses']}x  ({h['file']}:{h['line']})")
    other = {db: c for db, c in a["db_uses"].items() if db not in {h["name"] for h in a["hint_dbs"]}}
    if other:
        print("  other databases used: " + ", ".join(f"{db} {c}x" for db, c in other.items()))
    print()

    print("-- Longest proofs (lines) --")
    for p in r["longest_proofs"]:
        print(f"  {p['lines']:>4}  {p['name']}  ({p['file']}:{p['line']})")
    print()

    print("-- Most referenced lemmas (textual) --")
    for u in r["most_used"]:
        print(f"  {u['references']:>4}  {u['name']}")
    print()

    if r["unreferenced"]:
        print("-- Lemmas never referenced by name (may still be used by hints or by users) --")
        print("  " + ", ".join(r["unreferenced"]))
        print()

    print("-- Tactics --")
    print("  " + ", ".join(f"{t} {c}" for t, c in r["tactics"]))


# --------------------------------------------------------------------------

def main():
    ap = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    ap.add_argument("--theory", action="append", metavar="DIR=NAME",
                    help="theory source directory and logical name (default src/theory=Fungi)")
    ap.add_argument("--json", action="store_true", help="print JSON instead of text")
    ap.add_argument("--timing", action="store_true", help="time each file's compilation")
    ap.add_argument("--check", action="store_true",
                    help="exit 1 on admits, global axioms, disabled checks, or declarations "
                         "that are not closed")
    ap.add_argument("--no-build", action="store_true", help="do not run `dune build` first")
    ap.add_argument("--no-dynamic", action="store_true", help="skip Print Assumptions")
    ap.add_argument("--no-cache", action="store_true",
                    help=f"ask Rocq about every declaration, not only those of changed modules "
                         f"(the cache is {CACHE_FILE})")
    args = ap.parse_args()

    rocq = os.environ.get("ROCQ", "rocq")
    pairs = [t.split("=", 1) for t in (args.theory or ["src/theory=Fungi"])]
    if not args.no_dynamic or args.timing:
        if shutil.which(rocq) is None:
            sys.exit(f"{rocq} not found on PATH (try: opam exec -- {sys.argv[0]})")
    if not args.no_build:
        if subprocess.run(["dune", "build"] + [f"./{d}" for d, _ in pairs]).returncode != 0:
            sys.exit("theory_stats: the theory does not build (see dune's errors above)")

    all_stats = []
    for d, logical in pairs:
        for dirpath, _, files in os.walk(d):
            for f in sorted(files):
                if f.endswith(".v"):
                    all_stats.append(scan_file(d, logical, os.path.join(dirpath, f)))
    all_stats.sort(key=lambda st: st.path)

    theories = {
        "roots": [(os.path.join("_build", "default", d), logical) for d, logical in pairs],
        "modules": [st.logical for st in all_stats],
    }

    queries, unchecked, hidden = assumption_queries(all_stats)
    if args.no_dynamic:
        assumptions, errors, queries = {}, {}, []
    else:
        assumptions, errors, cached = run_assumptions(queries, all_stats, theories, rocq,
                                                      use_cache=not args.no_cache)
        print(f"theory_stats: {cached} of {len(queries)} answers from the cache",
              file=sys.stderr)
    timing = time_files(theories, rocq) if args.timing else None

    report = build_report(all_stats, assumptions, errors, unchecked, hidden, queries, timing)
    if args.json:
        print(json.dumps(report, indent=2))
    else:
        print_report(report)

    if args.check:
        s = report["summary"]
        if (s["admitted"] or s["global_axioms"] or s["unsafe_commands"] or s["not_closed"]
                or s["errors"]):
            sys.exit(1)


if __name__ == "__main__":
    main()
