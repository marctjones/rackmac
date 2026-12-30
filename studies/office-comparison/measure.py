"""One run of one program with one file (or none), watched from outside. Prints one line of JSON.
   python3 measure.py rackmac|libreoffice|emacs FILE|- HOME-FOLDER [--shots DIR] [--steps openin,idle,type,scroll,save,long] [--second FILE, for openin] [--label NAME]
Needs DISPLAY with a window manager. The file is copied first, so that Save changes only the copy."""
import ctypes, json, os, shutil, signal, subprocess, sys, time
import numpy as np
from PIL import Image
app, file, home = sys.argv[1:4]; home = os.path.abspath(home)
shots = sys.argv[sys.argv.index("--shots")+1] if "--shots" in sys.argv else None
second = sys.argv[sys.argv.index("--second")+1] if "--second" in sys.argv else None
steps = (sys.argv[sys.argv.index("--steps")+1] if "--steps" in sys.argv else "idle,type,scroll,save").split(",")
L = ctypes.CDLL(os.path.join(os.path.dirname(os.path.abspath(__file__)), "libscreen.so"))
L.now.restype = L.wait_change.restype = ctypes.c_double
L.wait_change.argtypes = [ctypes.c_void_p, ctypes.c_int, ctypes.c_double, ctypes.c_void_p, ctypes.c_void_p]
w, h = ctypes.c_int(), ctypes.c_int(); assert L.start(ctypes.byref(w), ctypes.byref(h)); W, H = w.value, h.value
now = L.now
def grab(): a = np.empty((H, W), np.uint32); L.grab(a.ctypes.data_as(ctypes.c_void_p)); return a
def wait_change(a, min_width, ms):
    box = (ctypes.c_int*4)(); n = ctypes.c_int()
    t = L.wait_change(a.ctypes.data, min_width, now()+ms, box, ctypes.byref(n)); return t, list(box), n.value
def shot(name):
    if shots: os.makedirs(shots, exist_ok=True); Image.fromarray((grab() & 0xffffff).astype(np.uint32).view(np.uint8).reshape(H, W, 4)[:, :, 2::-1].copy()).save(f"{shots}/{label}-{name}.png")
def quiet(ms, limit, min_width=4):
    """The changes until the screen has kept still for ms: a list of (time, pixels)."""
    a = grab(); seen = []; end = now()+limit
    while now() < end:
        t, box, n = wait_change(a, min_width, ms)
        if t < 0: break
        seen.append((t, n))
    return seen
def family():
    kids, todo = {}, [proc.pid]; out = []
    for p in os.listdir("/proc"):
        if p.isdigit():
            try: kids.setdefault(int(open(f"/proc/{p}/stat").read().rsplit(")", 1)[1].split()[1]), []).append(int(p))
            except OSError: pass
    while todo: p = todo.pop(); out.append(p); todo += kids.get(p, [])
    return out
def cpu():
    t = 0
    for p in family():
        try: f = open(f"/proc/{p}/stat").read().rsplit(")", 1)[1].split(); t += int(f[11])+int(f[12])
        except OSError: pass
    return t*1000/os.sysconf("SC_CLK_TCK")
def memory():
    m = {"rss": 0, "pss": 0, "private": 0, "processes": 0}
    for p in family():
        try: r = dict((l.split(":")[0], int(l.split()[1])) for l in open(f"/proc/{p}/smaps_rollup").read().splitlines()[1:])
        except OSError: continue
        if r.get("Pss", 0) == 0: continue
        m["rss"] += r["Rss"]; m["pss"] += r["Pss"]; m["private"] += r["Private_Clean"]+r["Private_Dirty"]; m["processes"] += 1
    return {k: v if k == "processes" else round(v/1000) for k, v in m.items()}
def dist(xs): xs = sorted(xs); n = len(xs); return {"median": round(xs[n//2], 1), "p90": round(xs[int(n*.9)], 1), "worst": round(xs[-1], 1), "n": n} if n else None

commands = {"rackmac": os.environ.get("RACKMAC", "").split(), "libreoffice": ["soffice", "--norestore", "--nologo"],
            "emacs": os.environ.get("EMACS", "emacs").split()}
kind = "none" if file == "-" else os.path.basename(file)
command = list(commands[app])
if app == "libreoffice" and file == "-": command.append("--writer")
if app == "emacs" and file != "-": command.append("--no-splash")   # its page would take half the window beside the file
if file != "-":
    work = os.path.join(home, "work"); os.makedirs(work, exist_ok=True)
    mine = os.path.join(work, os.path.basename(file)); shutil.copy(file, mine); command.append(mine)
env = dict(os.environ, HOME=home, SAL_USE_VCLPLUGIN="gtk3", GDK_BACKEND="x11", LC_ALL="C.UTF-8")
for k in [k for k in env if k.startswith("XDG_") and k != "XDG_RUNTIME_DIR"]: del env[k]
label = sys.argv[sys.argv.index("--label")+1] if "--label" in sys.argv else app
result = {"app": label, "file": kind}
L.move(W-3, H-3); base = grab(); t0 = now()
proc = subprocess.Popen(command, env=env, stdout=subprocess.DEVNULL, stderr=open(os.path.join(home, "stderr.txt"), "a"), start_new_session=True)
try:
    # every change until the screen has been still for 6 s; the frames are kept small, to find when the page looked as it does at the end
    frames, a, end = [], base.copy(), now()+240000
    while now() < end:
        t, box, n = wait_change(a, 4, 45000 if not frames else 2500 if "long" in steps else 4500)
        if t < 0: break
        frames.append((t-t0, a[::2, ::2].copy()))
    if not frames: raise SystemExit(json.dumps(dict(result, error="no window")))
    last = frames[-1][1]; y0, y1, x0, x1 = H//2*25//100, H//2*88//100, W//2*25//100, W//2*85//100   # the middle, where the content is
    settled = None
    for t, f in reversed(frames):
        if (((f ^ last) & 0xffffff)[y0:y1, x0:x1] != 0).mean() > 0.005: break
        settled = t
    result["window_ms"] = round(frames[0][0]); result["content_ms"] = round(settled); result["last_change_ms"] = round(frames[-1][0])
    result["cpu_to_open_ms"] = round(cpu()); result["memory_open"] = memory(); shot(kind+"-1-open")
    if "idle" in steps:
        time.sleep(3); c, s = cpu(), now(); time.sleep(12); result["idle_cpu_percent"] = round(100*(cpu()-c)/(now()-s), 2)
    cx, cy = W//2, H//2
    if steps != [""]:   # each opens in a size of its own; from here on both fill the screen
        for a in (["windowmove", "--sync", "0", "0"], ["windowsize", str(W-4), str(H-24)]):
            try: i = subprocess.check_output(["xdotool", "getactivewindow"], timeout=5).decode().strip(); subprocess.run(["xdotool", a[0]]+([i] if a[1] != "--sync" else [i])+[x for x in a[1:] if x != "--sync"], timeout=5)
            except Exception as e: print("size:", e, file=sys.stderr)
        quiet(1500, 15000)
    if "openin" in steps:   # the program runs already: Ctrl+O, the file's path typed into the system's dialog, Return; from Return until the page is there
        other = os.path.join(home, "work", os.path.basename(second)); os.makedirs(os.path.dirname(other), exist_ok=True); shutil.copy(second, other)
        if app == "emacs": L.key(ord("x"), 1, 0); time.sleep(.1); L.key(ord("f"), 1, 0)
        else: L.key(ord("o"), 1, 0)
        quiet(1500, 8000)
        for ch in other: L.key(ord(ch), 0, 0); time.sleep(.02)
        quiet(1500, 8000); shot(os.path.basename(second)+"-0-dialog")
        if app == "rackmac": L.key(0xff0d, 0, 0); quiet(1500, 8000)   # GTK 4's dialog goes to the folder first, and opens with the next Return
        for _ in range(4):      # that dialog sometimes takes one Return more: a try that gave the program nothing to do does not count
            a = grab(); t = now(); c = cpu(); L.key(0xff0d, 0, 0); frames = []
            while True:
                u, _, _ = wait_change(a, 4, 60000 if not frames else 2500 if cpu()-c < 200 else 4500)
                if u < 0: break
                frames.append((u-t, a[::2, ::2].copy()))
            if app == "emacs" or cpu()-c >= 200: break
        last = frames[-1][1]
        for u, f in reversed(frames):
            if (((f ^ last) & 0xffffff)[y0:y1, x0:x1] != 0).mean() > 0.005: break
            settled = u
        result["file"] = os.path.basename(second)+" while running"; result["opened_ms"] = round(settled); result["opened_last_ms"] = round(frames[-1][0]); result["opened_cpu_ms"] = round(cpu()-c); shot(os.path.basename(second)+"-0-opened")
    def one(act, min_width=4, ms=4000):
        a = grab(); t = now(); act(); c, _, n = wait_change(a, min_width, ms); return c-t if c > 0 else None
    if "type" in steps and not (app == "rackmac" and kind == "none") and "pdf" not in kind:
        if "pptx" in kind : pass   # words of a slide are chosen first, below
        L.move(*((386, 530) if app == "libreoffice" else (448, 628)) if "pptx" in kind else (cx, cy)); L.button(1)
        if "pptx" in kind: time.sleep(.4); L.button(1); L.button(1); time.sleep(.5)
        time.sleep(1.0); L.move(W-3, H-3); time.sleep(1.0); letters = "the quick brown fox jumps over a lazy dog and then writes on "; times = []; missed = 0; c = cpu()
        for ch in letters:
            v = one(lambda: L.key(0x20 if ch == " " else ord(ch), 0, 0), 3, 1500)
            if ch != " ":
                if v is None: missed += 1
                else: times.append(v)
            time.sleep(.12)
        result["key_ms"] = dist(times); result["key_missed"] = missed; result["cpu_per_key_ms"] = round((cpu()-c)/len(letters), 1); shot(kind+"-2-typed")
        if "xlsx" in kind: L.key(0xff0d, 0, 0)
        if "pptx" in kind: L.key(0xff1b, 0, 0); time.sleep(.3); L.key(0xff1b, 0, 0)
        time.sleep(1)
    # many letters, to see how often one is late and by how much: without a pause for 50 s from as soon as the page is there, then ten after each of some pauses.
    # A space is typed together with the letter after it, whose picture can be told from the caret's. Every letter's time is kept, with when it was typed
    if "long" in steps:
        L.move(cx, cy); L.button(1); time.sleep(.3); L.move(W-3, H-3); time.sleep(.3)
        text = "the quick brown fox jumps over a lazy dog and then writes on "; i = 0; began = now(); result["late"] = []; c = cpu()
        def letter(times):
            global i
            keys = text[i % len(text)]; i += 1
            if keys == " ": keys += text[i % len(text)]; i += 1
            when = now()-began; v = one(lambda: [L.key(0x20 if k == " " else ord(k), 0, 0) for k in keys], 3, 10000)
            times.append(None if v is None else round(v, 1))
            if v is None or v >= 100: result["late"].append([round(when/1000, 1), v and round(v)])
            time.sleep(max(0, .11-(v or 0)/1000))
        on, rested = [], []
        while now()-began < 50000 and not (len(on) == 5 and not any(on)): letter(on)
        result["on_ms"] = on
        if any(on):
            result["cpu_per_letter_ms"] = round((cpu()-c)/len(on), 1)
            for pause in (1, 2, 3, 5, 8, 1.5, 2.5, 4): time.sleep(pause); [letter(rested) for _ in range(10)]
            result["rested_ms"] = rested
        else: result["error"] = "no letter appeared"
        shot(kind+"-5-long")
    if "save" in steps and kind != "none" and "pdf" not in kind:
        def state(): return {n: (s.st_ino, s.st_size, s.st_mtime_ns) for n in os.listdir(work) if not n.startswith(".#") for s in [os.stat(os.path.join(work, n))]}
        before = state(); t = now()
        if app == "emacs": L.key(ord("x"), 1, 0); t = now()   # Ctrl+X Ctrl+S, from the second of them
        L.key(ord("s"), 1, 0); last_t = None; seen = before
        while now()-t < 90000 and (last_t is None or now()-last_t < 2500):
            try: s = state()
            except FileNotFoundError: continue
            if s != seen: seen = s; last_t = now() if s.get(os.path.basename(mine)) != before[os.path.basename(mine)] else None
            time.sleep(.001)
        result["save_ms"] = round(last_t-t) if last_t else None; shot(kind+"-3-saved")
    if "scroll" in steps and kind != "none":
        L.move(cx, cy); time.sleep(.6); wheel = []
        for _ in range(25):
            v = one(lambda: L.button(5), 20, 1000)
            if v is not None: wheel.append(v)
            time.sleep(.3)
        result["wheel_ms"] = dist(wheel)
        # the wheel turned on for 5 s, 30 notches a second: how many different pictures came, the longest wait between two, and the work
        a, times, c, s = grab(), [], cpu(), now(); nxt = s
        while now()-s < 5000:
            if now() >= nxt: L.button(5); nxt += 33.3
            t, _, _ = wait_change(a, 20, max(0, nxt-now()))
            if t > 0: times.append(t)
        result["roll_pictures_per_s"] = round(len(times)/5, 1); result["roll_longest_gap_ms"] = round(max(np.diff(times))) if len(times) > 1 else None
        result["roll_cpu_percent"] = round(100*(cpu()-c)/(now()-s)); shot(kind+"-4-scrolled")
        after = quiet(1500, 15000); result["roll_goes_on_ms"] = round(after[-1][0]-s-5000) if after else 0
    if steps != [""]: time.sleep(2); result["memory_end"] = memory()
finally:
    try: os.killpg(proc.pid, signal.SIGTERM); time.sleep(1); os.killpg(proc.pid, signal.SIGKILL)
    except ProcessLookupError: pass
    for p in family()[1:]:
        try: os.kill(p, 9)
        except OSError: pass
print(json.dumps(result), flush=True)
