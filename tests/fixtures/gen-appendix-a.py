# Generator for appendix-a.sexp: RFC 8949 appendix A vectors as Lisp data.
# Input: appendix_a.json from https://github.com/cbor/test-vectors (frozen here).
# Run: uv run python -I tests/fixtures/gen-appendix-a.py > tests/fixtures/appendix-a.sexp
# Each line: ("hex" expected) where expected is
#   integer, double (d0), string, #(...) array, t / nil / :null / :undefined,
#   :inf / :-inf / :nan, (:map (k . v) ...), (:bytes o ...), (:tag n x),
#   or (:skip "why").
import json, math, os, sys

here = os.path.dirname(os.path.abspath(__file__))
rows = json.load(open(os.path.join(here, "appendix_a.json")))

def lstr(s):
    return '"' + s.replace("\\", "\\\\").replace('"', '\\"') + '"'

def lisp(v):
    if v is True: return "t"
    if v is False: return "nil"
    if v is None: return ":null"
    if isinstance(v, int): return str(v)
    if isinstance(v, float):
        if math.isinf(v): return ":inf" if v > 0 else ":-inf"
        if math.isnan(v): return ":nan"
        r = repr(v)
        return r.replace("e", "d") if "e" in r else r + "d0"
    if isinstance(v, str): return lstr(v)
    if isinstance(v, list): return "#(" + " ".join(lisp(x) for x in v) + ")"
    if isinstance(v, dict):
        return "(:map " + " ".join("(%s . %s)" % (lisp(k), lisp(x)) for k, x in v.items()) + ")"
    raise ValueError(v)

def octets(h): return "(:bytes " + " ".join(str(b) for b in bytes.fromhex(h)) + ")"

diagnostic = {
    "Infinity": ":inf", "-Infinity": ":-inf", "NaN": ":nan", "undefined": ":undefined",
    "simple(16)": '(:skip "unassigned simple value: no Lisp mapping")',
    "simple(24)": '(:skip "unassigned simple value: no Lisp mapping")',
    "simple(255)": '(:skip "unassigned simple value: no Lisp mapping")',
    '0("2013-03-21T20:04:00Z")': '(:tag 0 "2013-03-21T20:04:00Z")',
    "1(1363896240)": "(:tag 1 1363896240)",
    "1(1363896240.5)": "(:tag 1 1363896240.5d0)",
    "23(h'01020304')": "(:tag 23 %s)" % octets("01020304"),
    "24(h'6449455446')": "(:tag 24 %s)" % octets("6449455446"),
    '32("http://www.example.com")': '(:tag 32 "http://www.example.com")',
    "h''": octets(""),
    "h'01020304'": octets("01020304"),
    "{1: 2, 3: 4}": "(:map (1 . 2) (3 . 4))",
    "(_ h'0102', h'030405')": octets("0102030405"),
}

print(";;; RFC 8949 appendix A (cbor/test-vectors appendix_a.json), from gen-appendix-a.py")
for r in rows:
    expected = lisp(r["decoded"]) if "decoded" in r else diagnostic[r["diagnostic"]]
    print('("%s" %s)' % (r["hex"], expected))
