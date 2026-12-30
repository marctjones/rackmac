"""python3 averages.py FOLDER...: each folder is one machine's, with the runs.txt of compare.sh. For each file and figure: the median of a machine's rounds, then the
average of the machines, with the lowest and the highest of them. After that how many times as much as 'now', compared within each machine and then averaged."""
import collections, json, pathlib, sys
from statistics import mean, median
others = ["now", "libreoffice", "emacs", "emacs-daemon"]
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
rows = [json.loads(l) for f in sys.argv[1:] for l in (pathlib.Path(f) / "runs.txt").read_text().splitlines() if l.startswith("{")]
labels = {r["app"] for r in rows}
apps = sorted(labels - set(others)) + [a for a in others if a in labels]      # Rackmac's versions, the oldest first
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

# ---- how often a letter is late, from the runs that type many (the step "long") -----------------------------------------------------------------------
for file in dict.fromkeys(r["file"] for r in rows if "on_ms" in r):
    print(f"\n{file}, many letters\n  {'':14}{'runs':>5}{'letters':>9}{'median':>8}{'9 of 10':>9}{'99 of 100':>11}{'slowest':>9}{'':3}runs with a letter over 100, 250 and 500 ms; letters over 100 and 250 ms in 1,000; the slowest of each run")
    for app in apps:
        mine = [r for r in rows if r["app"] == app and r["file"] == file and "on_ms" in r]
        runs = [[x or 10000 for x in r["on_ms"] + r.get("rested_ms", [])] for r in mine if "error" not in r]
        if not runs: print(f"  {app:14}{len(mine):5}  {'no letter appeared' if mine else 'not measured'}"); continue
        all_ = sorted(x for r in runs for x in r); n = len(all_); worst = sorted(max(r) for r in runs)
        over = lambda ms: sum(w >= ms for w in worst); often = lambda ms: 1000 * sum(x >= ms for x in all_) / n
        print(f"  {app:14}{len(runs):5}{n:9}{all_[n // 2]:8.1f}{all_[int(n * .9)]:9.1f}{all_[int(n * .99)]:11.1f}{all_[-1]:9.0f}   {over(100)}, {over(250)}, {over(500)}; {often(100):.1f}, {often(250):.2f}; {' '.join(f'{w:.0f}' for w in worst)}")
