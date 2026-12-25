#!/usr/bin/env python3
"""name-branches-allowed.csv: R2's spec_rename.R holds the old -> new map,
whose new style names the style-name detector counts (4): one row, after
spec_old_forms.R's of the same pattern."""
import sys
p = sys.argv[1] + "/tests/testthat/name-branches-allowed.csv"
L = open(p, encoding="utf-8").read().split("\n")
row = '"spec_rename.R","a style name ""standard_<kind>""",4,"stays: the old names\' map of tfl_spec_rename_templates() (data read by one lookup, not a branch; SR1191)"'
if row not in L:
    i = next(i for i, l in enumerate(L) if l.startswith('"spec_old_forms.R","a style name'))
    L.insert(i + 1, row)
    open(p, "w", encoding="utf-8").write("\n".join(L))
    print("added")
