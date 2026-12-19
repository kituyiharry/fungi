#!/usr/bin/env python3
"""Draws folded stacks as a flame graph: one self-contained SVG file.

    scripts/flamegraph.py STACKS.folded -o OUT.svg [--title T] [--unit U]

A folded file has one line per call path, "root;caller;...;callee value",
where the value is what the callee spent itself (time, bytes, samples). Each
box is a function on a call path, as wide as what it and everything it called
spent; the root is at the top. Open the SVG in a browser: hover over a box for
its numbers, click it to zoom in, click the top bar to zoom out, and press
Ctrl-F or "/" to search.

scripts/profile.py writes the folded files and calls this. The same files open
in speedscope (https://www.speedscope.app, which runs in the browser and keeps
the file local), inferno or flamegraph.pl.
"""

import argparse
import hashlib
import html
import sys

WIDTH, ROW, PAD, TOP = 1200, 17, 10, 56


class Node:
    __slots__ = ("name", "total", "children")

    def __init__(self, name):
        self.name, self.total, self.children = name, 0.0, {}


def load(path):
    root = Node("all")
    with open(path) as f:
        for line in f:
            line = line.rstrip("\n")
            if not line.strip():
                continue
            stack, _, value = line.rpartition(" ")
            try:
                v = float(value)
            except ValueError:
                continue
            node = root
            node.total += v
            for frame in stack.split(";"):
                node = node.children.setdefault(frame, Node(frame))
                node.total += v
    return root


def color(name):
    # one hue per module: the part before the last '.', so that the functions
    # of a module look alike
    module = name.rsplit(".", 1)[0] if "." in name else name
    h = int(hashlib.md5(module.encode()).hexdigest()[:6], 16)
    r = 205 + h % 50
    g = 90 + (h >> 8) % 120
    b = 40 + (h >> 16) % 50
    return f"rgb({r},{g},{b})"


def human(v, unit):
    for div, suffix in ((1e9, "G"), (1e6, "M"), (1e3, "K")):
        if v >= div:
            return f"{v / div:.2f}{suffix} {unit}"
    return f"{v:.0f} {unit}"


def fit(name, w):
    """The label that fits in a box [w] wide, as the script in the SVG cuts it."""
    room = int((w - 6) // 7)
    return "" if room < 3 else name if len(name) <= room else name[: room - 2] + ".."


def render(root, title, unit):
    boxes = []
    depth = [0]

    def walk(node, x, level):
        depth[0] = max(depth[0], level)
        boxes.append((node, x, level))
        for child in sorted(node.children.values(), key=lambda n: n.name):
            walk(child, x, level + 1)
            x += child.total

    walk(root, 0.0, 0)
    total = root.total or 1.0
    height = TOP + (depth[0] + 1) * ROW + PAD + 20
    scale = (WIDTH - 2 * PAD) / total
    out = [
        f'<svg xmlns="http://www.w3.org/2000/svg" width="{WIDTH}" height="{height}" '
        f'viewBox="0 0 {WIDTH} {height}" font-family="Verdana, sans-serif" font-size="12">',
        "<style>g.f:hover rect{stroke:#000;stroke-width:0.7} text{pointer-events:none}"
        " #details{font-size:12px} .hit rect{fill:rgb(230,0,230)!important}</style>",
        f'<rect width="100%" height="100%" fill="#fafafa"/>',
        f'<text x="{WIDTH / 2}" y="22" text-anchor="middle" font-size="16">{html.escape(title)}</text>',
        f'<text x="{PAD}" y="42" fill="#555">total {html.escape(human(total, unit))}. '
        "Click a box to zoom, the top bar to zoom out; / or Ctrl-F to search.</text>",
        f'<text id="details" x="{PAD}" y="{height - 8}"> </text>',
    ]
    for node, x, level in boxes:
        w = node.total * scale
        if w < 0.3 and level > 0:
            continue
        pct = 100.0 * node.total / total
        label = f"{node.name} ({human(node.total, unit)}, {pct:.2f}%)"
        y = TOP + level * ROW
        out.append(
            f'<g class="f" data-x="{x * scale + PAD:.3f}" data-w="{w:.3f}">'
            f"<title>{html.escape(label)}</title>"
            f'<rect x="{x * scale + PAD:.3f}" y="{y}" width="{max(w, 0.3):.3f}" height="{ROW - 1}" '
            f'fill="{"rgb(240,240,240)" if level == 0 else color(node.name)}" rx="2"/>'
            f'<text x="{x * scale + PAD + 3:.3f}" y="{y + ROW - 5}">{html.escape(fit(node.name, w))}</text></g>'
        )
    out.append(SCRIPT.replace("@PAD@", str(PAD)).replace("@WIDTH@", str(WIDTH)))
    out.append("</svg>")
    return "\n".join(out)


# Zoom: a clicked box fills the width, and so do the boxes inside it; the
# others are hidden. Labels are cut to fit their box.
SCRIPT = """<script><![CDATA[
(function () {
  var PAD = @PAD@, W = @WIDTH@ - 2 * PAD;
  var gs = Array.prototype.slice.call(document.querySelectorAll("g.f"));
  var details = document.getElementById("details");
  function fit(g, x, w) {
    var r = g.querySelector("rect"), t = g.querySelector("text");
    r.setAttribute("x", x); r.setAttribute("width", Math.max(w, 0.3));
    t.setAttribute("x", x + 3);
    var name = g.querySelector("title").textContent.replace(/ \\(.*$/, "");
    var room = Math.floor((w - 6) / 7);
    t.textContent = room < 3 ? "" : (name.length <= room ? name : name.slice(0, room - 2) + "..");
  }
  function zoom(x0, w0) {
    gs.forEach(function (g) {
      var x = +g.dataset.x, w = +g.dataset.w;
      var inside = x >= x0 - 1e-6 && x + w <= x0 + w0 + 1e-6;
      var above = x <= x0 + 1e-6 && x + w >= x0 + w0 - 1e-6;
      if (inside) { g.style.display = ""; fit(g, PAD + (x - x0) * W / w0, w * W / w0); }
      else if (above) { g.style.display = ""; fit(g, PAD, W); }
      else g.style.display = "none";
    });
  }
  gs.forEach(function (g) {
    g.addEventListener("click", function () { zoom(+g.dataset.x, +g.dataset.w); });
    g.addEventListener("mouseover", function () {
      details.textContent = g.querySelector("title").textContent; });
  });
  zoom(PAD, W);
  document.addEventListener("keydown", function (e) {
    if (e.key === "/" || ((e.ctrlKey || e.metaKey) && e.key === "f")) {
      e.preventDefault();
      var term = prompt("Search for (a part of) a name; empty clears:");
      gs.forEach(function (g) {
        var name = g.querySelector("title").textContent;
        g.classList.toggle("hit", !!term && name.indexOf(term) >= 0);
      });
    }
  });
})();
]]></script>"""


def main():
    p = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    p.add_argument("folded")
    p.add_argument("-o", "--output", required=True)
    p.add_argument("--title", default="Flame graph")
    p.add_argument("--unit", default="")
    a = p.parse_args()
    root = load(a.folded)
    if not root.children:
        sys.exit(f"{a.folded}: no stacks")
    with open(a.output, "w") as f:
        f.write(render(root, a.title, a.unit))


if __name__ == "__main__":
    main()
