#!/usr/bin/env python3
"""Mechanical rename of the bundled tflspec_v1 template names (canon 12-14).

Usage: rename.py <worktree> <map.tsv> [--extra extra.tsv] [--report report.md]
                 [--rscript-wrap "cmd ..."] [--no-rds]

map.tsv:   old<TAB>new   ("-" as new: the template is removed)
extra.tsv: path-glob<TAB>old literal<TAB>new literal[<TAB>note]
           decisions the generic rules cannot make (applied first, literal,
           each line at most once per occurrence; idempotent when `new` does
           not contain `old`).  "\\n" in new is a newline; an empty new with
           old == a whole line (no trailing newline) deletes that line.

Re-runnable: a second run on the same tree changes nothing.
"""
import argparse, fnmatch, hashlib, os, re, subprocess, sys
from collections import Counter, defaultdict

W = r"A-Za-z0-9_"
# Names that are ALSO something other than a tflspec_v1 template: an R
# function / figure content (`forest_hr()`, `figure: forest_hr`), the R
# registry template (`.tfl_template("forest_hr")`, tfl_template_expand()),
# the figure-designer preset (tfl_fig_template("km_simple")).  Only their
# series forms are rewritten; every other hit is listed as ambiguous.
COLLIDE = {"forest_hr", "km_simple"}
SERIES_PREFIX = r"(?:tflspec_v1|tflspec_test|<series>|\{series\})/"
# where a removed page style's references go (reported as a4 cases)
REMOVED_TARGET = {"standard_a4": "standard_letter", "small_a4": "small_letter"}

PROTECTED_FILES = {"DESCRIPTION", "NEWS.md"}
# files that hold the old -> new map on purpose (R2, the migration: tfl_spec_rename_templates())
EXCLUDED_PATHS = {"R/spec_rename.R", "tests/testthat/test-spec-rename.R", "man/tfl_spec_rename_templates.Rd"}
# this tool's own folder (its map and rules name the old names on purpose)
EXCLUDED_PREFIXES = ("tools/rename-templates/",)
PROTECTED_LINE = [("inst/ai/tflspec-ai-user-manual.md", re.compile(r"manual documents tflspec|packageVersion"))]
# spec-owned text (synced from tfl_dev spec rows): only file paths rewritten
SPEC_OWNED = ["inst/validation/requirements.csv", "inst/validation/deviations.csv",
              "inst/validation/traceability_review.csv"]


def bnd(name):
    return re.compile(r"(?<![%s])%s(?![%s])" % (W, re.escape(name), W))


def git(wt, *a, check=True):
    return subprocess.run(["git", "-C", wt] + list(a), check=check, capture_output=True, text=True).stdout


def md5(p):
    with open(p, "rb") as f:
        return hashlib.md5(f.read()).hexdigest()


def load_map(p):
    m = {}
    for ln in open(p, encoding="utf-8"):
        ln = ln.rstrip("\n")
        if not ln.strip() or ln.startswith("#"):
            continue
        old, new = ln.split("\t")[:2]
        new = new.strip().rstrip("?")
        if not new or new == "?":
            sys.exit("map row without a final name: %r" % ln)
        m[old.strip()] = new
    return m


def load_extra(p):
    rows = []
    if p and os.path.exists(p):
        for ln in open(p, encoding="utf-8"):
            ln = ln.rstrip("\n")
            if not ln.strip() or ln.startswith("#"):
                continue
            f = ln.split("\t")
            rows.append((f[0], f[1].replace("\\n", "\n"), f[2].replace("\\n", "\n"), f[3] if len(f) > 3 else ""))
    return rows


def is_series_tpl(path):
    return re.search(r"(^|/)(tflspec_v1|tflspec_test)/templates/[^/]+\.ya?ml$", path) is not None


class Renamer:
    def __init__(self, wt, mp, extra):
        self.wt, self.mp, self.extra = wt, mp, extra
        self.order = sorted(mp, key=len, reverse=True)
        self.rx = {o: bnd(o) for o in mp}
        self.icase = {o: re.compile(r"(?<![%s])%s(?![%s])" % (W, re.escape(o), W), re.I) for o in mp}
        self.removed = [o for o in self.order if mp[o] == "-"]
        self.unique = [o for o in self.order if mp[o] != "-" and o not in COLLIDE]
        self.collide = [o for o in self.order if o in COLLIDE and mp[o] != "-"]
        quoted = "|".join(re.escape(o) for o in self.unique + [mp[o] for o in self.unique])
        self.colist = re.compile(r"[\"'](?:%s)[\"']" % quoted)
        self.count = Counter()          # name -> references rewritten
        self.files_changed = set()
        self.moved, self.deleted = [], []
        self.ambiguous = []             # (path, lineno, name, text)
        self.a4 = []                    # (path, lineno, what, text)
        self.protected = []             # (path, lineno, name, text)
        self.extra_used = Counter()

    # ---- files ----------------------------------------------------------------
    def move_templates(self):
        files = git(self.wt, "ls-files").splitlines()
        for f in files:
            if f.startswith(EXCLUDED_PREFIXES):
                continue
            m = re.search(r"(^|/)tflspec_v1/templates/([^/]+)\.yml$", f)
            if not m or m.group(2) not in self.mp:
                continue
            old = m.group(2); new = self.mp[old]
            if new == "-":
                git(self.wt, "rm", "-q", f); self.deleted.append(f)
            else:
                to = f[: m.start(2)] + new + ".yml"
                git(self.wt, "mv", f, to); self.moved.append((f, to))

    # ---- one line --------------------------------------------------------------
    def line(self, path, n, s):
        base = os.path.basename(path)
        for pf, rx in PROTECTED_LINE:
            if path == pf and rx.search(s):
                for o in self.order:
                    if self.rx[o].search(s):
                        self.protected.append((path, n, o, s))
                return s
        spec_owned = path in SPEC_OWNED
        orig = s
        # removed page styles
        for o in self.removed:
            if not self.rx[o].search(s):
                continue
            tgt = self.mp.get(REMOVED_TARGET.get(o, ""), "")
            k = 0
            # an element of a quoted list: dropped
            s, a = re.subn(r"[\"']%s[\"'],[ \t]*" % re.escape(o), "", s); k += a
            s, a = re.subn(r",[ \t]*[\"']%s[\"']" % re.escape(o), "", s); k += a
            # a file of the series (paths) or a reference: the letter page
            if tgt:
                s, a = re.subn(r"(%s)%s(?![%s])" % (SERIES_PREFIX, re.escape(o), W), r"\g<1>" + tgt, s); k += a
                s, a = re.subn(r"^(\s*(?:extends|template):\s*)%s\s*$" % re.escape(o), r"\g<1>" + tgt, s); k += a
            if k:
                s = re.sub(r"[ \t]+(\r?)$", r"\1", s)  # (a dropped list element's space)
                self.count[o] += k
                self.a4.append((path, n, "rewritten (%d): %s" % (k, o), orig.strip()))
            if self.rx[o].search(s) and base != "copied.yml":  # (its entry: dropped below)
                self.a4.append((path, n, "left, needs a decision: %s" % o, s.strip()))
        # names only a series template has
        for o in self.unique:
            if spec_owned:
                s, a = re.subn(r"(?<=templates/)%s(?=\.yml)" % re.escape(o), self.mp[o], s)
                self.count[o] += a
                if self.rx[o].search(s):
                    self.protected.append((path, n, o, s.strip()))
                continue
            s, a = self.rx[o].subn(self.mp[o], s)
            self.count[o] += a
            # an id made from <series>/<name> ("/" -> "_": tflplanner's input ids, mtpl_tflspec_v1_<name>__arg)
            s, a = re.subn(r"(?<=tflspec_v1_)%s(?![A-Za-z0-9])" % re.escape(o), self.mp[o], s)
            self.count[o] += a
            # a setup object named after its page style (header_<style>, footer_<style>)
            s, a = re.subn(r"(?<![%s])((?:header|footer)_)%s(?![%s])" % (W, re.escape(o), W), r"\g<1>" + self.mp[o], s)
            self.count[o] += a
        # names that are something else too
        for o in self.collide:
            if not self.rx[o].search(s):
                continue
            new = self.mp[o]; e = re.escape(o); k = 0
            s, a = re.subn(r"(%s|templates/)%s(?![%s])" % (SERIES_PREFIX, e, W), r"\g<1>" + new, s); k += a
            s, a = re.subn(r"(?<![%s/])%s(?=\.yml)" % (W, e), new, s); k += a
            s, a = re.subn(r"(?<=tflspec_v1_)%s(?![A-Za-z0-9])" % e, new, s); k += a
            if not spec_owned:
                if is_series_tpl(path) and re.match(r"^\s*(name|extends):", s):
                    s, a = self.rx[o].subn(new, s); k += a
                # `extends:` only ever names a series template (a YAML line, or one in an R string)
                before = len(self.rx[o].findall(s))
                s = re.sub(r"(extends:[ \t]*(?:\[[^\]]*\]|[A-Za-z0-9_/]+))",
                           lambda m: self.rx[o].sub(new, m.group(1)), s)
                k += before - len(self.rx[o].findall(s))
                if base == "copied.yml" and re.match(r"^\s*template:\s*%s\s*$" % e, s):
                    s, a = self.rx[o].subn(new, s); k += a
                if re.search(r"[\"']%s[\"']" % e, s) and self.colist.search(s):
                    s, a = re.subn(r"([\"'])%s([\"'])" % e, r"\g<1>%s\g<2>" % new, s); k += a
            self.count[o] += k
            if self.rx[o].search(s):
                self.ambiguous.append((path, n, o, s.strip()))
        # a near miss: another letter case
        for o in self.order:
            if self.icase[o].search(s) and not self.rx[o].search(s):
                self.ambiguous.append((path, n, o + " (letter case)", s.strip()))
        return s

    # ---- one file --------------------------------------------------------------
    def file(self, path):
        full = os.path.join(self.wt, path)
        try:
            with open(full, "rb") as f:
                raw = f.read()
        except (IsADirectoryError, FileNotFoundError):
            return
        if b"\0" in raw[:8192]:
            return
        try:
            txt = raw.decode("utf-8")
        except UnicodeDecodeError:
            return
        # extra decisions, literal, before the generic rules
        crlf = "\r\n" in txt
        for g, old, new, _ in self.extra:
            if crlf:
                old, new = old.replace("\n", "\r\n"), new.replace("\n", "\r\n")
            if fnmatch.fnmatch(path, g) and old in txt and (not new or old not in new or txt.count(new) == 0):
                if new == "" and "\n" not in old:
                    lines = txt.split("\n")
                    keep = [l for l in lines if l != old]
                    if len(keep) != len(lines):
                        self.extra_used[(g, old)] += len(lines) - len(keep)
                        txt = "\n".join(keep)
                    continue
                self.extra_used[(g, old)] += txt.count(old)
                txt = txt.replace(old, new)
        # a removed page style's setup objects (header_<style>, footer_<style>) in a setup program
        for o in self.removed:
            rx = re.compile(r"^header_%s <- rtf_header\(\r?\n.*?^\)\r?\nfooter_%s <- rtf_footer\((?:[^\n]*\)\r?\n|\r?\n.*?^\)\r?\n)" % (o, o), re.M | re.S)
            txt, a = rx.subn("", txt)
            if a:
                self.count[o] += a
                self.a4.append((path, 0, "setup objects header_/footer_%s dropped (%d)" % (o, a), ""))
        low = txt.lower()
        if not any(o in low for o in self.order):
            out = txt
        else:
            parts = txt.split("\n")
            out = "\n".join(self.line(path, i + 1, l) for i, l in enumerate(parts))
        if out.encode("utf-8") != raw:
            with open(full, "wb") as f:
                f.write(out.encode("utf-8"))
            self.files_changed.add(path)

    def text(self):
        for f in git(self.wt, "ls-files").splitlines():
            if os.path.basename(f) in PROTECTED_FILES and "/" not in f:
                full = os.path.join(self.wt, f)
                if os.path.exists(full):
                    for i, l in enumerate(open(full, encoding="utf-8", errors="replace")):
                        for o in self.order:
                            if self.rx[o].search(l):
                                self.protected.append((f, i + 1, o, l.strip()))
                continue
            if f in EXCLUDED_PATHS or f.startswith(EXCLUDED_PREFIXES):
                continue
            if f.endswith((".rds", ".rda", ".RData", ".png", ".xlsx", ".pdf", ".docx")):
                continue
            self.file(f)

    # ---- copied.yml ------------------------------------------------------------
    def copied_pre(self):
        """md5 of every file a copied.yml names, before any change"""
        self.pre = {}
        for f in git(self.wt, "ls-files").splitlines():
            if os.path.basename(f) != "copied.yml":
                continue
            d = os.path.dirname(f)
            for key in re.findall(r"^([^\s#][^:]*):\s*$", open(os.path.join(self.wt, f), encoding="utf-8").read(), re.M):
                p = os.path.join(self.wt, d, key)
                if os.path.exists(p):
                    self.pre[(f, key)] = md5(p)

    def copied_post(self):
        self.md5_fixed = []
        for f in git(self.wt, "ls-files").splitlines():
            if os.path.basename(f) != "copied.yml":
                continue
            full = os.path.join(self.wt, f); d = os.path.dirname(f)
            lines = open(full, encoding="utf-8").read().split("\n")
            head, blocks, cur = [], [], None
            for l in lines:
                if re.match(r"^[^\s#][^:]*:\s*$", l):
                    cur = [l]; blocks.append(cur)
                elif cur is None:
                    head.append(l)
                else:
                    cur.append(l)
            tail = []
            if blocks and blocks[-1] and blocks[-1][-1] == "":
                blocks[-1].pop(); tail = [""]
            keep = []
            for b in blocks:
                key = b[0].rstrip()[:-1]
                m = re.match(r"templates/(.+)\.yml$", key)
                if m and self.mp.get(m.group(1)) == "-":
                    self.deleted.append("%s: entry %s" % (f, key)); continue
                if m and m.group(1) in self.mp:  # a key the text pass did not reach
                    key = "templates/%s.yml" % self.mp[m.group(1)]; b[0] = key + ":"
                p = os.path.join(self.wt, d, key)
                old_key = next((k for (cf, k) in self.pre if cf == f and (k == key or
                               re.sub(r"templates/(.+)\.yml$", lambda x: "templates/%s.yml" % self.mp.get(x.group(1), x.group(1)), k) == key)), None)
                for i, l in enumerate(b):
                    mm = re.match(r"^(\s*md5:\s*)([0-9a-f]{32})\s*$", l)
                    if mm and os.path.exists(p) and old_key is not None:
                        now = md5(p)
                        if mm.group(2) == self.pre[(f, old_key)] and mm.group(2) != now:
                            b[i] = mm.group(1) + now; self.md5_fixed.append("%s: %s" % (f, key))
                        elif mm.group(2) != now and now != self.pre[(f, old_key)]:
                            self.ambiguous.append((f, 0, key, "md5 was not the copy's before the rename (edited copy): left"))
                keep.append((key, b))
            keep.sort(key=lambda kb: kb[0])  # R order(): C-like for these ASCII keys
            out = "\n".join(head + [l for _, b in keep for l in b] + tail)
            if out != "\n".join(lines):
                open(full, "w", encoding="utf-8").write(out)
                self.files_changed.add(f)

    # ---- rds fixtures (strings inside R objects) ----------------------------------
    def rds(self, wrap):
        files = [f for f in git(self.wt, "ls-files").splitlines() if f.endswith(".rds") and not f.startswith(EXCLUDED_PREFIXES)]
        hit = []
        names = self.unique + self.collide + self.removed
        rx = re.compile("|".join(r"(?<![%s])%s(?![%s])" % (W, re.escape(o), W) for o in names).encode())
        import gzip
        for f in files:
            full = os.path.join(self.wt, f)
            try:
                data = gzip.open(full).read()
            except OSError:
                data = open(full, "rb").read()
            if rx.search(data):
                hit.append(f)
        if not hit:
            self.rds_log = "no rds fixture holds an old name"
            return
        here = os.path.dirname(os.path.abspath(__file__))
        import tempfile
        mapf = os.path.join(tempfile.mkdtemp(prefix="rename-templates-"), "map-now.tsv")
        with open(mapf, "w") as m:
            for o in self.order:
                kind = "removed" if self.mp[o] == "-" else ("collide" if o in COLLIDE else "unique")
                m.write("%s\t%s\t%s\n" % (o, self.mp[o], kind))
        cmd = (wrap.split() if wrap else []) + ["Rscript", "--vanilla", os.path.join(here, "rds_rename.R"), mapf] + [os.path.join(self.wt, f) for f in hit]
        r = subprocess.run(cmd, capture_output=True, text=True)
        self.rds_log = r.stdout + r.stderr
        if r.returncode != 0:
            sys.exit("rds step failed:\n" + self.rds_log)
        for ln in r.stdout.splitlines():
            m = re.match(r"^CHANGED (\S+)", ln)
            if m:
                self.files_changed.add(os.path.relpath(m.group(1), self.wt))
            m = re.match(r"^COUNT (\S+) (\d+)", ln)
            if m:
                self.count[m.group(1)] += int(m.group(2))
            m = re.match(r"^AMBIG (\S+) (\S+) (.*)", ln)
            if m:
                self.ambiguous.append((os.path.relpath(m.group(1), self.wt), 0, m.group(2), "rds: " + m.group(3)))

    # ---- report ----------------------------------------------------------------
    def report(self, p):
        L = ["# rename report: %s" % self.wt, ""]
        L += ["## files moved (%d)" % len(self.moved)] + ["- %s -> %s" % m for m in self.moved] + [""]
        L += ["## removed (%d)" % len(self.deleted)] + ["- %s" % d for d in self.deleted] + [""]
        L += ["## references rewritten per name"] + ["| old | new | count |", "|---|---|---|"]
        L += ["| %s | %s | %d |" % (o, self.mp[o], self.count[o]) for o in self.order] + [""]
        L += ["## files changed: %d" % len(self.files_changed), ""]
        L += ["## copied.yml md5 recomputed (%d)" % len(getattr(self, "md5_fixed", []))] + ["- " + x for x in getattr(self, "md5_fixed", [])] + [""]
        L += ["## extra rules applied"] + ["- %s `%s`: %d" % (g, o.replace("\n", "\\n")[:80], n) for (g, o), n in self.extra_used.items()] + [""]
        L += ["## a4 cases (%d)" % len(self.a4)] + ["- %s:%d %s | %s" % (a, b, c, d[:220]) for a, b, c, d in self.a4] + [""]
        L += ["## ambiguous, left unchanged (%d)" % len(self.ambiguous)]
        L += ["- %s:%d [%s] %s" % (a, b, c, d[:220]) for a, b, c, d in self.ambiguous] + [""]
        L += ["## protected, left unchanged (%d)" % len(self.protected)]
        L += ["- %s:%d [%s] %s" % (a, b, c, d[:220]) for a, b, c, d in self.protected] + [""]
        L += ["## rds", getattr(self, "rds_log", "(skipped)")]
        open(p, "w", encoding="utf-8").write("\n".join(L) + "\n")


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("worktree"); ap.add_argument("map")
    ap.add_argument("--extra"); ap.add_argument("--report")
    ap.add_argument("--rscript-wrap", default=""); ap.add_argument("--no-rds", action="store_true")
    a = ap.parse_args()
    wt = os.path.abspath(a.worktree)
    mp = load_map(a.map)
    r = Renamer(wt, mp, load_extra(a.extra))
    r.copied_pre()
    r.move_templates()
    r.text()
    r.copied_post()
    if not a.no_rds:
        r.rds(a.rscript_wrap)
    # (never into the worktree: the report is no file of the change)
    import tempfile
    rep = a.report or os.path.join(tempfile.gettempdir(), "rename-report-%s.md" % os.path.basename(wt))
    r.report(rep)
    print("moved %d, removed %d, files changed %d, refs %d, ambiguous %d, a4 %d -> %s" % (
        len(r.moved), len(r.deleted), len(r.files_changed), sum(r.count.values()), len(r.ambiguous), len(r.a4), rep))


if __name__ == "__main__":
    main()
