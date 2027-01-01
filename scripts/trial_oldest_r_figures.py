"""Not for main. Reads gcov's reports of the trial (gcov-<run>.txt.gz) and prints lines counted and run.

trial_oldest_r_figures.py <out folder> <file with the names in R's source archive> <version> <image>

As covr::base_r_compiled_coverage(): every object counts, run or not; the counts of one line of one file are added up
over the objects; only files of R's source count, and none under tests/. The package is found as base_r_owner() does.
"""
import collections, gzip, os, re, sys

out, listing, version, image = sys.argv[1:5]
# R 0.49 to 0.62 or so have src/math, src/applc and src/graphics for what is later in src/nmath, src/appl and src/main, and src-c in a package for src.
CORE = ("src/main/", "src/nmath/", "src/appl/", "src/unix/", "src/math/", "src/applc/", "src/graphics/")
LINE = re.compile(r"\s*([0-9]+|#####|=====|-)\*?:\s*(\d+):")
shipped = {re.sub(r"^(\./)?[^/]+/", "", n.rstrip("\n")) for n in open(listing, errors="replace")}

copies = {}


def owner(f):
    m = re.match(r"src/library/([^/]+)/src(?:-c)?/", f)
    return m.group(1) if m else "base" if f.startswith(CORE) else "(none)"


def read(name):
    lines, dropped = collections.defaultdict(dict), collections.Counter()
    path = os.path.join(out, f"gcov-{name}.txt.gz")
    if not os.path.exists(path):
        return None
    folder, file, keep = "", "", False
    with gzip.open(path, "rt", errors="replace") as text:
        for row in text:
            if row.startswith("@@OBJ "):
                folder = row[6:].strip()
                continue
            m = LINE.match(row)
            if not m:
                continue
            count, number = m.group(1), int(m.group(2))
            if number == 0:
                if ":Source:" in row:
                    file = row.split(":Source:", 1)[1].strip()
                    file = os.path.normpath(os.path.join("/w/src", folder, file))
                    if not file.startswith("/usr/"):
                        # a parser's #line can name a folder of the one who made it, such as ../../../R/src/main/gram.y
                        parts = file.split("/")
                        file = next((p for i in range(len(parts) - 1) if (p := "/".join(parts[i:])) in shipped), file)
                    # R 0.50 to 0.61 has its Fortran as C too, in a folder of its own, and copies it where it is compiled.
                    if file.startswith("/w/src/src/") and file not in copies:
                        same = [n for n in shipped if n.startswith("src/") and n.endswith("/" + os.path.basename(file))]
                        copies[file] = file[len("/w/src/"):] if len(same) == 1 else ""
                        if copies[file]:
                            print(f"COPY|{version}|{image}|{copies[file]}|of {same[0]}")
                    copied = bool(copies.get(file))
                    file = copies.get(file) or file
                    keep = (copied or file in shipped) and not file.startswith("tests/")
                continue
            if count == "-":
                continue
            if not keep:
                dropped[file] += 1
                continue
            lines[file][number] = lines[file].get(number, 0) + (int(count) if count.isdigit() else 0)
    for f, n in dropped.most_common(12):
        if not f.startswith("/usr/"):
            print(f"DROPPED|{version}|{image}|{name}|{f}|{n}")
    return lines


runs = {n: read(n) for n in ("E", "E2", "T", "T2")}
runs = {n: r for n, r in runs.items() if r}


def union(*names):
    both = collections.defaultdict(dict)
    for n in names:
        for f, x in runs.get(n, {}).items():
            for i, c in x.items():
                both[f][i] = both[f].get(i, 0) + c
    return both


if not runs:
    sys.exit(f"STOP|{version}|{image}|no gcov reports")
runs["both"], runs["both2"] = union("E", "T"), union("E2", "T2")
for key, name in (("FIG", owner), ("DIR", os.path.dirname)):
    for n, r in runs.items():
        total, hit = collections.Counter(), collections.Counter()
        for f, x in r.items():
            groups = [name(f)] + (["(all owned)"] if key == "FIG" and owner(f) != "(none)" else [])
            for g in groups:
                total[g] += len(x)
                hit[g] += sum(c > 0 for c in x.values())
        for g in sorted(total):
            print(f"{key}|{version}|{image}|{n}|{g}|{total[g]}|{hit[g]}|{100 * hit[g] / total[g]:.1f}%")
with open(os.path.join(out, "files.tsv"), "w") as table:
    names = list(runs)
    print("file", "owner", *(f"{n}_{w}" for n in names for w in ("lines", "run")), sep="\t", file=table)
    for f in sorted({f for r in runs.values() for f in r}):
        cells = [str(v) for n in names for v in (len(runs[n].get(f, {})), sum(c > 0 for c in runs[n].get(f, {}).values()))]
        print(f, owner(f), *cells, sep="\t", file=table)
