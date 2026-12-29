import json, sys, collections
rows = [json.loads(l) for l in open(sys.argv[1]) if l.startswith("{")]
keys = ["window_ms","content_ms","cpu_to_open_ms","opened_ms","opened_cpu_ms","memory_open.pss","memory_end.pss","idle_cpu_percent","key_ms.median","key_ms.p90","key_ms.worst","cpu_per_key_ms","save_ms","wheel_ms.median","wheel_ms.worst","roll_pictures_per_s","roll_longest_gap_ms","roll_cpu_percent"]
def get(r,k):
    for p in k.split("."): r = (r or {}).get(p) if isinstance(r,dict) else None
    return r
files = list(dict.fromkeys(r["file"] for r in rows))
for f in files:
    print(f"\n{f}")
    for k in keys:
        out=[]
        for a in ("rackmac","libreoffice"):
            v = sorted(x for r in rows if r["app"]==a and r["file"]==f and (x:=get(r,k)) is not None)
            out.append(f"{v[len(v)//2]} ({v[0]}-{v[-1]}, {len(v)})" if v else "-")
        if out!=["-","-"]: print(f"  {k:22} {out[0]:28} {out[1]}")
