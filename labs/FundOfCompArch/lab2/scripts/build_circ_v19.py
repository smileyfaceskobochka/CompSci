#!/usr/bin/env python3
"""Build lab2.circ for MU variant 19 (Table 4.2): MO24 + MO11, condition Z.

LS0 (v0): count of overlapping "00" pairs in low four bits x3..x0 of X.
LS1 (v1): cyclic shift left of Y by one.
LS2:      W = A OR B per bit; Z = NOR of all W bits (OR tree + NOT).

Usage:
    /tmp/opencode/venv2/bin/python3 scripts/build_circ_v19.py [--verify]
Writes ../lab2.circ (overwrites the old multiply-by-7 model).
With --verify, parses the generated file back and simulates all
16384 input combinations against the specification.
"""

from __future__ import annotations

import sys
import xml.etree.ElementTree as ET
from pathlib import Path

HERE = Path(__file__).resolve().parent
LAB = HERE.parent
OUT = LAB / "lab2.circ"
OLD = LAB / "lab2.circ"  # templates are read before overwriting

# --------------------------------------------------------------------------
# gate templates: attribute dicts copied from the old circuit components
# --------------------------------------------------------------------------

def load_templates():
    src = HERE / "lab2_templates.circ"
    tree = ET.parse(src if src.exists() else OLD)
    circ = [c for c in tree.getroot().iter("circuit")][0]
    comps = {}
    for c in circ.iter("comp"):
        attrs = {a.get("name"): a.get("val") for a in c.findall("a")}
        key = (c.get("name"), attrs.get("inputs"), attrs.get("size"))
        comps.setdefault(key, (c.get("lib"), attrs))
    def pick(name, inputs=None, size=None):
        for (n, i, s), v in comps.items():
            if n == name and (inputs is None or i == inputs) and (size is None or s == size):
                return v
        raise KeyError((name, inputs, size))
    t = {}
    t["AND2"] = ("AND Gate",) + pick("AND Gate", None, "30")
    t["AND3"] = ("AND Gate",) + pick("AND Gate", "3", "30")
    t["OR2"] = ("OR Gate",) + pick("OR Gate", None, "30")
    t["OR3"] = ("OR Gate",) + pick("OR Gate", "3", "30")
    t["XOR2"] = ("XOR Gate",) + pick("OR Gate", None, "30")
    t["NOT"] = ("NOT Gate",) + pick("NOT Gate", None, "20")
    # input pins use the NewPins appearance (as on the x3 pin in the circuit)
    t["PIN_IN"] = ("Pin", "0", {"appearance": "NewPins"})
    # output pin (west facing) also uses the NewPins appearance
    t["PIN_OUT"] = ("Pin", "0", {"appearance": "NewPins", "type": "output", "facing": "west"})
    t["TUNNEL"] = ("Tunnel",) + pick("Tunnel", None, None)
    # project header (libs/options/mappings/toolbar) verbatim from old file
    root = tree.getroot()
    header = [el for el in root if el.tag != "circuit"]
    return t, header

# gate input-pin offsets (dx, dy) relative to the component loc (output pin),
# measured from the old circuit's wiring.
OFFSETS = {
    "AND2": [(-30, -10), (-30, 10)],
    "AND3": [(-30, -20), (-30, 0), (-30, 20)],
    "OR2": [(-30, -10), (-30, 10)],
    "OR3": [(-30, -10), (-30, 0), (-30, 10)],
    "XOR2": [(-30, -10), (-30, 10)],
}

# --------------------------------------------------------------------------
# netlist builder
# --------------------------------------------------------------------------

class Builder:
    def __init__(self, templates):
        self.t = templates
        self.comps = []   # (lib, name, loc, attrs)
        self.wires = []   # ((x1,y1),(x2,y2))
        self._tun = {}

    def comp(self, kind, loc, **attrs_override):
        name, lib, attrs = self.t[kind]
        attrs = dict(attrs)
        attrs.update(attrs_override)
        self.comps.append((lib, name, loc, attrs))
        return loc

    def pin_in(self, label, loc):
        return self.comp("PIN_IN", loc, label=label)

    def pin_out(self, label, loc):
        return self.comp("PIN_OUT", loc, label=label, type="output", facing="west")

    def tunnel(self, label, loc):
        return self.comp("TUNNEL", loc, label=label, facing="east")

    def wire(self, a, b):
        assert a[0] == b[0] or a[1] == b[1], f"diagonal wire {a}->{b}"
        if a != b:
            self.wires.append((a, b))

    def gate(self, kind, loc, input_nets):
        """Place a gate; connect each input from a tunnel stub to its left.
        input_nets: list of net names (or None for a floating input)."""
        self.comp(kind, loc)
        offs = OFFSETS[kind]
        assert len(input_nets) == len(offs)
        for (dx, dy), net in zip(offs, input_nets):
            pin = (loc[0] + dx, loc[1] + dy)
            if net is None:
                self.wire((pin[0] - 30, pin[1]), pin)
            else:
                tloc = (pin[0] - 30, pin[1])
                self.tunnel(net, tloc)
                self.wire(tloc, pin)
        return loc

    def source(self, label, from_point, to_x=150):
        """Wire from a pin/output point eastwards to a source tunnel."""
        tloc = (to_x, from_point[1])
        self.tunnel(label, tloc)
        self.wire(from_point, tloc)
        return tloc

    def output_tunnel(self, label, from_point, to_x):
        tloc = (to_x, from_point[1])
        self.tunnel(label, tloc)
        self.wire(from_point, tloc)
        return tloc

def build():
    templates, header = load_templates()
    b = Builder(templates)

    # ---- input pins: x3..x0 (LS0), v0, y7..y0 (LS1), v1 ----
    pin = {}
    for i, name in enumerate(("x3", "x2", "x1", "x0")):
        pin[name] = (120, 90 + i * 30)
        b.pin_in(name, pin[name])
    pin["v0"] = (120, 210); b.pin_in("v0", pin["v0"])
    for i in range(8):
        pin[f"y{7-i}"] = (120, 560 + i * 30)
        b.pin_in(f"y{7-i}", pin[f"y{7-i}"])
    pin["v1"] = (120, 830); b.pin_in("v1", pin["v1"])

    # NOT gates for inverted x bits; direct tunnels tapped on input wires
    for i, name in enumerate(("x3", "x2", "x1", "x0")):
        y = pin[name][1]
        b.comp("NOT", (180, y))
        b.wire(pin[name], (140, y)); b.tunnel(name, (140, y))
        b.wire((140, y), (160, y))
        b.wire((180, y), (210, y)); b.tunnel("N" + name, (210, y))

    # ---- LS0: p2 = ~x3&~x2, p1 = ~x2&~x1, p0 = ~x1&~x0 ----
    b.gate("AND2", (320, 240), ["Nx3", "Nx2"]); b.output_tunnel("p2", (320, 240), 350)
    b.gate("AND2", (320, 304), ["Nx2", "Nx1"]); b.output_tunnel("p1", (320, 304), 350)
    b.gate("AND2", (320, 368), ["Nx1", "Nx0"]); b.output_tunnel("p0", (320, 368), 350)
    # majority ANDs
    b.gate("AND2", (470, 272), ["p2", "p1"]); b.output_tunnel("m21", (470, 272), 500)
    b.gate("AND2", (470, 336), ["p2", "p0"]); b.output_tunnel("m20", (470, 336), 500)
    b.gate("AND2", (470, 400), ["p1", "p0"]); b.output_tunnel("m10", (470, 400), 500)
    # c1 = OR3 of majority ANDs
    b.gate("OR3", (600, 336), ["m21", "m20", "m10"]); b.output_tunnel("c1", (600, 336), 620)
    # c0 = XOR3 via two XOR2
    b.gate("XOR2", (470, 470), ["p2", "p1"]); b.output_tunnel("t01", (470, 470), 500)
    b.gate("XOR2", (580, 470), ["t01", "p0"]); b.output_tunnel("c0", (580, 470), 610)
    # A strobes
    b.gate("AND2", (700, 336), ["c1", "v0"]); b.output_tunnel("a1", (700, 336), 720)
    b.gate("AND2", (700, 470), ["c0", "v0"]); b.output_tunnel("a0", (700, 470), 720)
    b.source("v0", pin["v0"])

    # ---- LS1: b_i = v1 & y_{i-1} (cyclic left: b0 = v1 & y7) ----
    b.source("v1", pin["v1"])
    for i, name in enumerate(("y6", "y5", "y4", "y3", "y2", "y1", "y0", "y7")):
        y = 300 + i * 30 + (15 if i == 0 else 15)  # gate centres below
        gy = 560 + i * 44
        b.source(name, pin[name])
        b.gate("AND2", (320, gy), [name, "v1"])
        b.output_tunnel(f"b{7-i}", (320, gy), 350)

    # ---- LS2: w_i = a_i OR b_i ----
    for i in range(8):
        bit = 7 - i
        gy = 560 + i * 44
        a_net = {1: "a1", 0: "a0"}.get(bit)
        b.gate("OR2", (760, gy), [f"b{bit}", a_net])
        b.output_tunnel(f"w{bit}", (760, gy), 790)

    # ---- Z: OR tree over w7..w0 + NOT ----
    b.gate("OR2", (880, 582), ["w7", "w6"]); b.output_tunnel("o1", (880, 582), 910)
    b.gate("OR2", (880, 670), ["w5", "w4"]); b.output_tunnel("o2", (880, 670), 910)
    b.gate("OR2", (880, 758), ["w3", "w2"]); b.output_tunnel("o3", (880, 758), 910)
    b.gate("OR2", (880, 846), ["w1", "w0"]); b.output_tunnel("o4", (880, 846), 910)
    b.gate("OR2", (980, 626), ["o1", "o2"]); b.output_tunnel("o5", (980, 626), 1010)
    b.gate("OR2", (980, 802), ["o3", "o4"]); b.output_tunnel("o6", (980, 802), 1010)
    b.gate("OR2", (1080, 714), ["o5", "o6"]); b.output_tunnel("o7", (1080, 714), 1110)
    b.comp("NOT", (1160, 714))
    b.wire((1110, 714), (1140, 714))
    b.pin_out("Z", (1220, 714))
    b.wire((1160, 714), (1220, 714))

    return b, header

def write_circ(b, header):
    project = ET.Element("project", {
        "source": "5.2.0dev", "version": "1.0",
        "xmlns:xsi": "http://www.w3.org/2001/XMLSchema-instance"})
    for el in header:
        project.append(el)
    circ = ET.SubElement(project, "circuit", {"name": "main"})
    for k, v in (("appearance", "logisim_evolution"), ("circuit", "main")):
        ET.SubElement(circ, "a", {"name": k, "val": v})
    for lib, name, loc, attrs in b.comps:
        c = ET.SubElement(circ, "comp", {
            "lib": lib, "loc": f"({loc[0]},{loc[1]})", "name": name})
        for k, v in attrs.items():
            ET.SubElement(c, "a", {"name": k, "val": str(v)})
    for (x1, y1), (x2, y2) in b.wires:
        ET.SubElement(circ, "wire", {
            "from": f"({x1},{y1})", "to": f"({x2},{y2})"})
    ET.indent(project, "  ")
    ET.ElementTree(project).write(OUT, encoding="UTF-8", xml_declaration=True)
    print(f"wrote {OUT}: {len(b.comps)} comps, {len(b.wires)} wires")

# --------------------------------------------------------------------------
# simulator: parse the generated file back and evaluate all combinations
# --------------------------------------------------------------------------

def simulate(path):
    tree = ET.parse(path)
    circ = [c for c in tree.getroot().iter("circuit")][0]
    wires = []
    for w in circ.iter("wire"):
        def pts(s):
            a, b2 = s.strip("()").split(",")
            return (int(a), int(b2))
        wires.append((pts(w.get("from")), pts(w.get("to"))))
    gates = []   # (kind, out_point, [in_points])
    pins_in = {} # label -> point
    pin_out = None
    tunnels = {} # label -> [points]
    for c in circ.iter("comp"):
        name = c.get("name")
        loc_s = c.get("loc").strip("()").split(",")
        loc = (int(loc_s[0]), int(loc_s[1]))
        attrs = {a.get("name"): a.get("val") for a in c.findall("a")}
        if name == "Pin":
            if attrs.get("type") == "output":
                pin_out = loc
            else:
                pins_in[attrs["label"]] = loc
        elif name == "Tunnel":
            tunnels.setdefault(attrs["label"], []).append(loc)
        elif name in ("AND Gate", "OR Gate", "XOR Gate", "NOT Gate", "NOR Gate"):
            kind = {"AND Gate": "AND", "OR Gate": "OR", "XOR Gate": "XOR",
                    "NOT Gate": "NOT", "NOR Gate": "NOR"}[name]
            nin = int(attrs["inputs"]) if "inputs" in attrs else (1 if kind == "NOT" else 2)
            if kind == "NOT":
                ins = [(loc[0] - 20, loc[1])]
            else:
                offs = OFFSETS[{"AND": "AND", "OR": "OR", "XOR": "XOR"}[kind] + str(nin)]
                ins = [(loc[0] + dx, loc[1] + dy) for dx, dy in offs]
            gates.append((kind, loc, ins))
    # union-find over points; junctions: shared endpoints + endpoint-on-segment
    parent = {}
    def find(x):
        parent.setdefault(x, x)
        while parent[x] != x:
            parent[x] = parent[parent[x]]; x = parent[x]
        return x
    def union(a, b):
        ra, rb = find(a), find(b)
        if ra != rb: parent[ra] = rb
    segs = wires[:]
    pts_all = set()
    for a, b in segs: pts_all.add(a); pts_all.add(b)
    for a, b in segs:
        union(a, b)
    for p in pts_all:
        for a, b in segs:
            if a[0] == b[0] == p[0] and min(a[1], b[1]) <= p[1] <= max(a[1], b[1]): union(p, a)
            if a[1] == b[1] == p[1] and min(a[0], b[0]) <= p[0] <= max(a[0], b[0]): union(p, a)
    for label, locs in tunnels.items():
        for loc in locs[1:]:
            union(locs[0], loc)
    net_of = {}
    def net(p): return find(p)
    # spec
    def spec(x0, x1, x2, x3, yv, v0, v1):
        cnt = sum(1 for a, b in ((x3, x2), (x2, x1), (x1, x0)) if a == 0 and b == 0)
        A = cnt if v0 else 0
        B = ((yv << 1) & 0xFF) | (yv >> 7) if v1 else 0
        W = A | B
        return W, 1 if W == 0 else 0
    checked = 0
    for xlow in range(16):
        x3, x2, x1, x0 = (xlow >> 3) & 1, (xlow >> 2) & 1, (xlow >> 1) & 1, xlow & 1
        for yv in range(256):
            for v0 in (0, 1):
                for v1 in (0, 1):
                    vals = {}
                    def setnet(p, v):
                        vals[net(p)] = v
                    inp = {"x3": x3, "x2": x2, "x1": x1, "x0": x0, "v0": v0, "v1": v1}
                    for i in range(8): inp[f"y{7-i}"] = (yv >> (7 - i)) & 1
                    for lab, p in pins_in.items(): setnet(p, inp[lab])
                    for _ in range(100):
                        progress = False
                        for kind, out, ins in gates:
                            ivals = [vals.get(net(p)) for p in ins]
                            if any(v is None for v in ivals):
                                ivals = [0 if v is None else v for v in ivals]  # gateUndefined=ignore
                                # only fire when at least the known-input rule decides;
                                # with ignore semantics floating counts as 0
                            if kind == "AND": r = int(all(ivals))
                            elif kind == "OR": r = int(any(ivals))
                            elif kind == "XOR": r = sum(ivals) % 2
                            elif kind == "NOR": r = int(not any(ivals))
                            elif kind == "NOT": r = 1 - ivals[0]
                            if net(out) not in vals or vals[net(out)] != r:
                                setnet(out, r); progress = True
                        if not progress: break
                    Wexp, Zexp = spec(x0, x1, x2, x3, yv, v0, v1)
                    for i in range(8):
                        bit = 7 - i
                        got = vals.get(net(tunnels[f"w{bit}"][0]))
                        if got != ((Wexp >> bit) & 1):
                            raise AssertionError(
                                f"W bit {bit}: xlow={xlow:04b} y={yv:08b} v0={v0} v1={v1} got {got}")
                    zgot = vals.get(net(pin_out))
                    if zgot != Zexp:
                        raise AssertionError(f"Z: xlow={xlow:04b} y={yv:08b} v0={v0} v1={v1} got {zgot} exp {Zexp}")
                    checked += 1
    print(f"SIM OK: {checked} combinations")

if __name__ == "__main__":
    b, header = build()
    write_circ(b, header)
    if "--verify" in sys.argv:
        simulate(OUT)
