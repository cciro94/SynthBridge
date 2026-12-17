# prepara_dataset.py: seleziona, ridimensiona e divide in training/test un
# dataset con una cartella per classe (report: sezione 4.3).
# Uso:  python prepara_dataset.py <cartella_origine> <cartella_destinazione>
#         [--fraction 0.5] [--max-per-class N] [--max-side 256]
#         [--test-frac 0.2] [--seed 42]
# Richiede Pillow. Se in una classe c'è una sottocartella "images", usa solo
# quella (ignora "masks"). Stampa il numero di immagini per classe e il
# rapporto tra classe maggiore e minore.

import argparse, os, random
from collections import Counter
from PIL import Image

EXT = {".jpg", ".jpeg", ".png", ".bmp", ".webp", ".tif", ".tiff"}

def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("src", help="cartella con una sottocartella per classe")
    ap.add_argument("dst", help="cartella di output (verrà creata)")
    ap.add_argument("--max-per-class", type=int, default=1500)
    ap.add_argument("--fraction", type=float, default=1.0,
                    help="frazione di immagini da tenere per classe (mantiene i rapporti)")
    ap.add_argument("--max-side", type=int, default=256)
    ap.add_argument("--test-frac", type=float, default=0.2)
    ap.add_argument("--seed", type=int, default=42)
    a = ap.parse_args()
    rng = random.Random(a.seed)

    classes = sorted(d for d in os.listdir(a.src)
                     if os.path.isdir(os.path.join(a.src, d)))
    if not classes:
        raise SystemExit("Nessuna sottocartella di classe trovata in " + a.src)

    before, after_tr, after_te, bad = Counter(), Counter(), Counter(), 0
    for c in classes:
        base = os.path.join(a.src, c)
        # dataset con struttura classe/images + classe/masks: usa solo images
        if os.path.isdir(os.path.join(base, "images")):
            base = os.path.join(base, "images")
        files = []
        for root, _, names in os.walk(base):
            files += [os.path.join(root, n) for n in names
                      if os.path.splitext(n)[1].lower() in EXT]
        files.sort()
        before[c] = len(files)
        rng.shuffle(files)
        k = min(a.max_per_class, int(round(len(files) * a.fraction)))
        files = files[:max(k, 1)]
        n_test = int(round(len(files) * a.test_frac))
        split = {"test": files[:n_test], "train": files[n_test:]}
        for name, lst in split.items():
            out = os.path.join(a.dst, name, c)
            os.makedirs(out, exist_ok=True)
            for i, f in enumerate(lst):
                try:
                    with Image.open(f) as im:
                        im = im.convert("RGB")
                        im.thumbnail((a.max_side, a.max_side))
                        im.save(os.path.join(out, f"{c}_{i:05d}.jpg"), quality=90)
                    (after_tr if name == "train" else after_te)[c] += 1
                except Exception as e:
                    bad += 1
                    print("saltata:", f, e)

    print("\nclasse | originali | train | test")
    for c in classes:
        print(f"{c} | {before[c]} | {after_tr[c]} | {after_te[c]}")
    for label, cnt in (("originale", before), ("train", after_tr)):
        v = [x for x in cnt.values() if x > 0]
        if v:
            print(f"rapporto maggioranza/minoranza ({label}): {max(v)/min(v):.1f}")
    print("file illeggibili saltati:", bad)

main()
