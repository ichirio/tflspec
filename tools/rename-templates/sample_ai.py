#!/usr/bin/env python3
"""Put `ai: false` (tflspec 1-5-8, SR1198) on every copy of tflspec_v1's
sample_* templates in a worktree, after its label: line (its own line
ending kept), and recompute a copied.yml md5 that was the copy's."""
import glob, hashlib, os, re, sys
wt = sys.argv[1]
md5 = lambda p: hashlib.md5(open(p, "rb").read()).hexdigest()
files = [f for f in glob.glob(os.path.join(wt, "**/tflspec_v1/templates/sample_*.yml"), recursive=True)]
pre = {f: md5(f) for f in files}
for f in files:
    b = open(f, "rb").read()
    if re.search(rb"^ai:", b, re.M):
        continue
    nl = b"\r\n" if b"\r\n" in b else b"\n"
    b2, n = re.subn(rb"^(label:[^\r\n]*)" + re.escape(nl), rb"\1" + nl + b"ai: false" + nl, b, count=1, flags=re.M)
    assert n == 1, f
    open(f, "wb").write(b2)
    print("ai: false ->", os.path.relpath(f, wt))
for c in glob.glob(os.path.join(wt, "**/tflspec_v1/copied.yml"), recursive=True):
    t = open(c, encoding="utf-8").read(); d = os.path.dirname(c)
    def fix(m):
        key, body = m.group(1), m.group(2)
        p = os.path.join(d, key)
        if p in pre and pre[p] in body:
            print("md5 ->", os.path.relpath(c, wt), key)
            return m.group(1) + ":" + body.replace(pre[p], md5(p))
        return m.group(0)
    t2 = re.sub(r"^(templates/sample_[^:\n]+\.yml):((?:\n  .*)+)", fix, t, flags=re.M)
    if t2 != t:
        open(c, "w", encoding="utf-8").write(t2)
