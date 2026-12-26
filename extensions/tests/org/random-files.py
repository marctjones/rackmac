#!/usr/bin/env python3
"""Writes files of random Org text, to compare with Emacs: random-files.py FOLDER COUNT SEED [changed].
Pieces of our own put together at random, or with `changed` the files beside this one, cut together and with characters changed."""
import glob, os, random, sys
folder, count, seed = sys.argv[1], int(sys.argv[2]), int(sys.argv[3])
r = random.Random(seed)
WORDS = ["a", "word", "x_1", "y^2", "*b*", "/i/", "_u_", "=v=", "~c~", "+s+", "*open", "close*", "/", "*", "_", "=", "\\alpha", "\\beta{}", "\\foo{x}", "\\\\",
         "$x$", "\\(z\\)", "[[a][b]]", "[[https://e.com]]", "https://e.com/q", "<https://e.com>", "[fn:1]", "[fn::in line]", "[fn:n: x]", "[cite:@k]",
         "<2026-01-02 Fri>", "[2026-01-02 Fri 10:00]", "<2026-01-02>--<2026-01-04>", "[1/2]", "[50%]", "{{{m(x)}}}", "@@html:b@@", "<<t>>",
         "src_sh{ls}", "call_f(1)", "(", ")", "[", "]", "{", "}", ",", ".", "::", "|", "é", "日本", "'q'", "\"q\"", "a_{b c}", "x^{y_1}", "TODO", ":tag:", "#", "-", "+"]
def words(n=6): return r.choice([" ", " ", " ", "", "  "]).join(r.choice(WORDS) for _ in range(r.randint(1, n)))
def indent(): return " " * r.choice([0, 0, 0, 1, 2, 2, 3, 4])
def line():
    i = indent()
    return r.choice([
        lambda: "", lambda: "", lambda: "", lambda: i + words(), lambda: i + words(), lambda: i + words(),
        lambda: "*" * r.randint(1, 4) + " " + r.choice(["", "TODO ", "DONE ", "[#A] ", "TODO [#B] ", "COMMENT "]) + words(4) + r.choice(["", " :t:", "  :a:b:"]),
        lambda: i + r.choice(["- ", "- ", "+ ", "1. ", "2) ", "-", " * "]) + r.choice(["", "", "[ ] ", "[X] ", "tag :: ", "[@3] "]) + words(),
        lambda: i + r.choice(["- ", "1. "]) + words(),
        lambda: i + "|" + "|".join(" " + words(2) + " " for _ in range(r.randint(1, 3))) + r.choice(["|", ""]), lambda: i + "|--+--|",
        lambda: i + "#+begin_" + r.choice(["src sh", "example", "quote", "quote", "center", "verse", "comment", "note"]),
        lambda: i + "#+end_" + r.choice(["src", "example", "quote", "quote", "center", "verse", "comment", "note"]),
        lambda: i + r.choice([":d:", ":PROPERTIES:", ":LOGBOOK:"]), lambda: i + ":END:", lambda: i + ":END:", lambda: i + ":k: v",
        lambda: i + r.choice(["#+name: n", "#+caption: c", "#+title: t", "#+results:", "#+attr_html: :x y", "#+call: f()", "#+tblfm: $1=2"]),
        lambda: i + r.choice(["# c", "#", ": f", ":", "-----", "%%(x)", "[fn:1] " + words(3), "[fn:z]"]),
        lambda: r.choice(["SCHEDULED: <2026-01-02 Fri>", "DEADLINE: <2026-01-02 Fri>", "CLOCK: [2026-01-02 Fri 10:00]", "CLOCK: => 1:00"]),
        lambda: i + r.choice(["#+begin: x", "#+end:", "\\begin{a}", "\\end{a}", "+--+", "+--+--+"]),
    ])()
def changed():
    files = sorted(glob.glob(os.path.join(os.path.dirname(os.path.abspath(__file__)), "files", "*.org")))
    text = ""
    for f in r.sample(files, r.randint(1, 3)):
        lines = open(f).read().split("\n")
        a = r.randrange(len(lines)); text += "\n".join(lines[a:a + r.randint(3, 25)]) + "\n"
    s = list(text)
    for _ in range(r.randint(1, 12)):
        if not s: break
        i = r.randrange(len(s)); c = r.choice("*/_=~+\\$@[]<>{}()|#:-,. \n\n  a1\"'^%!" + text)
        k = r.random()
        if k < .4: s[i] = c
        elif k < .7: s.insert(i, c)
        elif k < .9: del s[i]
        else: j = r.randrange(len(s)); s[i], s[j] = s[j], s[i]
    return "".join(s)
for n in range(count):
    if sys.argv[4:] == ["changed"]:
        with open(f"{folder}/c{seed}-{n}.org", "w") as f: f.write(changed())
        continue
    with open(f"{folder}/r{seed}-{n}.org", "w") as f:
        f.write("\n".join(line() for _ in range(r.randint(3, 40))) + r.choice(["\n", "\n", ""]))
