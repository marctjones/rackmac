"""python3 averages.py FOLDER...: each folder is one machine's, with the runs.txt of compare.sh. For each file and figure: the median of a machine's rounds, then the
average of the machines, with the lowest and the highest of them. After that how many times as much as 'now', compared within each machine and then averaged."""
import collections, json, pathlib, sys
from statistics import mean, median
apps = ["before", "now", "libreoffice", "emacs", "emacs-daemon"]
keys = ["content_ms", "cpu_to_open_ms", "opened_ms", "memory_open.pss", "memory_end.pss", "idle_cpu_percent", "key_ms.median", "key_ms.p90", "key_ms.worst", "key_missed", "cpu_per_key_ms", "save_ms",
        "wheel_ms.median", "wheel_ms.worst", "roll_pictures_per_s", "roll_longest_gap_ms", "roll_cpu_percent"]
def get(row, key):
    for part in key.split("."): row = row.get(part) if isinstance(row, dict) else None
    return row
machines, failed = [], collections.Counter()
for folder in sys.argv[1:]:
    seen = collections.defaultdict(list)
    for line in (pathlib.Path(folder) / "runs.txt").read_text().splitlines():
        if not line.startswith("{"): failed[line] += 1; continue
        row = json.loads(line); name = {"long.org": "note (.md, .org)", "long.md": "note (.md, .org)"}
        file = row["file"].replace(" while running", ""); file = name.get(file, file) + (" while running" if "while running" in row["file"] else "")
        for key in keys:
            if get(row, key) is not None: seen[file, key, row["app"]].append(get(row, key))
    machines.append(seen)
files = list(dict.fromkeys(f for m in machines for f, _, _ in m))
def short(x): return f"{x:.0f}" if abs(x) >= 100 else f"{x:.1f}" if abs(x) >= 1 else f"{x:.2f}"
print(f"{len(machines)} machines"); print(" " * 24 + "".join(f"{a:34}" for a in apps))
for file in files:
    print("\n" + file)
    for key in keys:
        cells = []
        for app in apps:
            each = [(median(m[file, key, app]), m) for m in machines if m.get((file, key, app))]
            if not each: cells.append("-"); continue
            v = [x for x, _ in each]; ratios = [x / median(m[file, key, "now"]) for x, m in each if m.get((file, key, "now")) and median(m[file, key, "now"])]
            cells.append(f"{short(mean(v))} ({short(min(v))}-{short(max(v))}, {sum(len(m[file, key, app]) for _, m in each)})" + (f" x{mean(ratios):.2f}" if ratios and app != "now" else ""))
        if any(c != "-" for c in cells): print(f"  {key:22}" + "".join(f"{c:34}" for c in cells))
for line, n in failed.items(): print(n, line)
