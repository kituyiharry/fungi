#!/usr/bin/env python3
"""Profiles a workload of bench/workloads.ml and draws its flame graphs.

    scripts/profile.py WORKLOAD [--size N] [--seconds S] [--out DIR] [--sampler | --trace]
    scripts/profile.py WORKLOAD,WORKLOAD,... --trace
    scripts/profile.py --list

By default the workload runs against a copy of the library in which every
function records its calls (landmarks; bench/landmarks). That gives the whole
call tree of the extracted code, and writes to DIR (default _profile/):

    WORKLOAD.time.svg    flame graph of the time spent in each function
    WORKLOAD.alloc.svg   flame graph of the bytes that each function allocated
    WORKLOAD.txt         the call tree as text, with call counts
    WORKLOAD.json        the same, for landmarks' own viewer
    WORKLOAD.*.folded    the stacks the graphs are drawn from

Recording each call has a cost, so small functions that are called very often
look slower than they are. --sampler measures the plain code instead, with a
sampling profiler (Instruments' Time Profiler, on macOS), which costs nothing
but sees only the function that is running and, often, its caller: the OCaml
switch has no frame pointers, so the profiler can't walk the rest of the
stack. It writes WORKLOAD.trace, which Instruments opens, and
WORKLOAD.sampled.svg and a table of the functions where the samples fell.

--trace runs the plain code and records a timeline, from OCaml's own runtime
events: each run of the workload, with its numbers, and each phase of the
garbage collector, with the memory allocated and the size of the heap. It
writes WORKLOAD.perfetto.json, which https://ui.perfetto.dev opens (the page
runs in the browser and keeps the file local), and prints a summary: how long
the runs took, and how long the collector's pauses took. It shows when the
collector runs and for how long, which the flame graphs, being totals, can't.

With several workloads, separated by commas, --trace runs each in a process of
its own and puts them side by side in one file, A-vs-B.perfetto.json, each
starting at 0, and prints a table to compare them.

Run it from the repository, with dune on the PATH (opam exec -- if needed).
"""

import argparse
import collections
import json
import os
import platform
import shutil
import subprocess
import sys
import xml.etree.ElementTree as ET

ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
FLAMEGRAPH = os.path.join(ROOT, "scripts", "flamegraph.py")


def show(path):
    """[path], from the repository if it is in it."""
    rel = os.path.relpath(path, ROOT)
    return path if rel.startswith("..") else rel


def run(cmd, **kw):
    print("+", " ".join(cmd), flush=True)
    return subprocess.run(cmd, cwd=ROOT, check=True, **kw)


def build(target):
    if not shutil.which("dune"):
        sys.exit("dune is not on the PATH: run this through `opam exec --`.")
    run(["dune", "build", target])
    exe = os.path.join(ROOT, "_build", "default", target)
    if not os.path.exists(exe):
        sys.exit(f"{target} was not built: is landmarks installed? (opam install landmarks landmarks-ppx)")
    return exe


def draw(folded, svg, title, unit):
    run([sys.executable, FLAMEGRAPH, folded, "-o", svg, "--title", title, "--unit", unit])
    print("  ->", show(svg))


def file_name(workload):
    return workload.replace("/", "-").replace(" ", "-")


def args_for(a):
    extra = ["-seconds", str(a.seconds)]
    if a.size:
        extra += ["-size", str(a.size)]
    return extra


def landmarks(a, out):
    exe = build("bench/landmarks/profile.exe")
    run([exe, a.workload, "-out", out] + args_for(a))
    base = os.path.join(out, file_name(a.workload))
    draw(base + ".time.folded", base + ".time.svg", f"{a.workload}: time (landmarks)", "cycles")
    draw(base + ".alloc.folded", base + ".alloc.svg", f"{a.workload}: allocation (landmarks)", "bytes")
    print("  call tree:", show(base + ".txt"))


# ---- the sampling profiler ----

def fold_xctrace(xml_path):
    """Folded stacks from the time-profile table that xctrace exports."""
    root = ET.parse(xml_path).getroot()
    ids = {e.get("id"): e for e in root.iter() if e.get("id")}

    def res(e):
        return ids.get(e.get("ref"), e) if e.get("ref") else e

    stacks, leaves = collections.Counter(), collections.Counter()
    for row in root.iter("row"):
        bt = next((res(c) for c in row if c.tag in ("backtrace", "tagged-backtrace")), None)
        if bt is None:
            continue
        frames = [res(f).get("name") or res(f).get("addr") or "?" for f in bt if f.tag == "frame"]
        if not frames:
            continue
        frames = [f.replace(";", ",") for f in frames]
        stacks[";".join(reversed(frames))] += 1
        leaves[frames[0]] += 1
    return stacks, leaves


def sampler(a, out):
    if platform.system() != "Darwin":
        sys.exit("--sampler uses Instruments, on macOS. On Linux, run bench/profile.exe under "
                 "`perf record --call-graph dwarf` and fold `perf script` with inferno-collapse-perf.")
    exe = build("bench/profile.exe")
    base = os.path.join(out, file_name(a.workload))
    trace = base + ".trace"
    shutil.rmtree(trace, ignore_errors=True)
    run(["xcrun", "xctrace", "record", "--template", "Time Profiler", "--output", trace,
         "--launch", "--", exe, a.workload, "-out", out] + args_for(a))
    xml_path = base + ".sampled.xml"
    with open(xml_path, "w") as f:
        run(["xcrun", "xctrace", "export", "--input", trace, "--xpath",
             '/trace-toc/run[@number="1"]/data/table[@schema="time-profile"]'], stdout=f)
    stacks, leaves = fold_xctrace(xml_path)
    os.remove(xml_path)
    folded = base + ".sampled.folded"
    with open(folded, "w") as f:
        for stack, n in stacks.items():
            f.write(f"{stack} {n}\n")
    draw(folded, base + ".sampled.svg", f"{a.workload}: samples (Instruments)", "samples")
    total = sum(leaves.values()) or 1
    print(f"\nWhere the {total} samples fell (self time):")
    for name, n in leaves.most_common(15):
        print(f"  {100.0 * n / total:5.1f}%  {name}")
    print("  trace (opens in Instruments):", show(trace))


def trace(a, out):
    exe = build("bench/profile.exe")
    workloads = a.workload.split(",")
    paths = []
    for w in workloads:
        path = os.path.join(out, file_name(w) + ".perfetto.json")
        # the runtime's ring buffer goes there too, and is removed at the end
        env = dict(os.environ, OCAML_RUNTIME_EVENTS_DIR=out)
        run([exe, w, "-out", out, "-trace", path] + args_for(a), env=env)
        paths.append(path)
    if len(paths) == 1:
        print("  ->", show(paths[0]), "(open at https://ui.perfetto.dev)")
        return
    merged = os.path.join(out, "-vs-".join(file_name(w) for w in workloads) + ".perfetto.json")
    compare_traces(workloads, paths, merged)
    print("  ->", show(merged), "(open at https://ui.perfetto.dev)")


def compare_traces(workloads, paths, merged):
    """Puts the traces side by side in [merged], one process each (they all
    start at 0), and prints a table of their runs."""
    events = []
    rows = []
    for i, path in enumerate(paths):
        with open(path) as f:
            trace = json.load(f)["traceEvents"]
        for e in trace:
            e["pid"] = i + 1
        events += trace
        runs = [e["args"] for e in trace if e.get("name") == "run" and e.get("ph") == "E"]
        if runs:
            ms = sorted(r["ms"] for r in runs)
            total = sum(ms) or 1
            rows.append((workloads[i], len(runs), ms[len(ms) // 2], ms[min(len(ms) - 1, int(0.95 * len(ms)))],
                         100 * sum(r["gc_ms"] for r in runs) / total,
                         sum(r["minor_gcs"] for r in runs) / len(runs),
                         sum(r["allocated_mb"] for r in runs) / len(runs),
                         sum(r["promoted_mb"] for r in runs) / len(runs)))
    with open(merged, "w") as f:
        json.dump({"displayTimeUnit": "ms", "traceEvents": events}, f, separators=(",", ":"))
    width = max(len(w) for w in workloads)
    print(f"\n{'':{width}}   runs   median ms     95% ms   in GC   minor GCs   MB alloc.   MB prom.")
    for w, n, med, p95, gc, minors, alloc, prom in rows:
        print(f"{w:{width}}  {n:5d}  {med:10.2f} {p95:10.2f}  {gc:5.1f}%  {minors:10.1f}  {alloc:10.1f}  {prom:9.1f}")


def main():
    p = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    p.add_argument("workload", nargs="?")
    p.add_argument("--size", type=int, help="the size of the input (default: the workload's)")
    p.add_argument("--seconds", type=float, default=5.0, help="how long to run (CPU seconds, default 5)")
    p.add_argument("--out", default=os.path.join(ROOT, "_profile"), help="where to write (default _profile/)")
    mode = p.add_mutually_exclusive_group()
    mode.add_argument("--sampler", action="store_true", help="sample the plain code with Instruments")
    mode.add_argument("--trace", action="store_true", help="a Perfetto timeline of the runs and the GC")
    p.add_argument("--list", action="store_true", help="list the workloads")
    a = p.parse_args()
    if a.list or not a.workload:
        exe = build("bench/profile.exe")
        run([exe, "-list"])
        return
    if "," in a.workload and not a.trace:
        sys.exit("Several workloads go together only with --trace.")
    out = os.path.abspath(a.out)
    os.makedirs(out, exist_ok=True)
    (sampler if a.sampler else trace if a.trace else landmarks)(a, out)


if __name__ == "__main__":
    main()
