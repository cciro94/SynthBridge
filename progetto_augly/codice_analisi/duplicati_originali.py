#codice per controllare se sono presenti duplicati di immagini in classi diverse
# duplicati_originali.py: cerca file identici (byte per byte) nei dataset
# originali (report: sezione 5.3).
# Uso:  python duplicati_originali.py <cartella1> [<cartella2> ...]
# Ignora le cartelle "masks", "__MACOSX" e "chest_xray". Per ogni cartella
# stampa immagini analizzate, gruppi identici, file in eccesso e gruppi con
# classi diverse.

import os, sys, hashlib, collections

def scan(root, skip=("masks", "__MACOSX", "chest_xray")):
    h = collections.defaultdict(list)
    n = 0
    for d, dirs, fs in os.walk(root):
        dirs[:] = [x for x in dirs if x not in skip]
        for f in fs:
            if f.lower().endswith((".jpg", ".jpeg", ".png")):
                p = os.path.join(d, f); n += 1
                with open(p, "rb") as fh:
                    h[hashlib.md5(fh.read()).hexdigest()].append(p)
    dup = {k: v for k, v in h.items() if len(v) > 1}
    cls = lambda p: os.path.basename(os.path.dirname(p))
    cross = sum(1 for v in dup.values() if len({cls(p) for p in v}) > 1)
    extra = sum(len(v) - 1 for v in dup.values())
    print(f"{root}\n  immagini: {n} | gruppi identici: {len(dup)} | "
          f"file in eccesso: {extra} | gruppi tra classi diverse: {cross}")
    for v in [v for v in dup.values() if len({cls(p) for p in v}) > 1][:3]:
        print("   ", v)

for r in sys.argv[1:]:
    scan(r)
