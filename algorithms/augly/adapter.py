"""
Adapter SynthBridge (modalità immagini) per AugLy
(Papakipos & Bitton, 2022, arXiv:2201.06494).

Per ogni immagine da generare sceglie un'immagine reale della classe da
potenziare, applica trasformazioni AugLy con intensità
casuali e la salva in info["output_dir"]. Restituisce il manifest di output.
"""

import os
import numpy as np
import pandas as pd


def _allocate(counts, n_rows, balance):
    # quante immagini generare per ogni classe
    classes = list(counts.index)
    if balance:
        deficit = (counts.max() - counts).astype(float)
        if deficit.sum() == 0:
            weights = np.ones(len(classes)) / len(classes)
        else:
            weights = (deficit / deficit.sum()).to_numpy()
    else:
        weights = (counts / counts.sum()).to_numpy()
    raw = weights * n_rows
    alloc = np.floor(raw).astype(int)
    remainder = int(n_rows - alloc.sum())
    for i in np.argsort(-(raw - alloc))[:remainder]:
        alloc[i] += 1
    return dict(zip(classes, alloc))


def _make_ops(params, rng, imaugs):
    # Trasformazioni AugLy con intensità casuali, valide per UNA immagine
    ops = []
    if params["max_rotation"] > 0:
        deg = float(rng.uniform(-params["max_rotation"], params["max_rotation"]))
        ops.append((f"rotate({deg:.1f})", lambda im, d=deg: imaugs.rotate(im, degrees=d)))
    if params["brightness_range"] > 0:
        r = params["brightness_range"]
        f = float(rng.uniform(1 - r, 1 + r))
        ops.append((f"brightness({f:.2f})", lambda im, f=f: imaugs.brightness(im, factor=f)))
    if params["contrast_range"] > 0:
        r = params["contrast_range"]
        f = float(rng.uniform(1 - r, 1 + r))
        ops.append((f"contrast({f:.2f})", lambda im, f=f: imaugs.contrast(im, factor=f)))
    if params["max_blur"] > 0:
        rad = float(rng.uniform(0.1, params["max_blur"]))
        ops.append((f"blur({rad:.2f})", lambda im, r=rad: imaugs.blur(im, radius=r)))
    if params["noise_var"] > 0:
        v = float(rng.uniform(0, params["noise_var"]))
        s = int(rng.randint(0, 2**31 - 1))
        ops.append((f"noise({v:.4f})", lambda im, v=v, s=s: imaugs.random_noise(im, var=v, seed=s)))
    return ops


def generate(data: pd.DataFrame, n_rows: int, params: dict, info: dict) -> pd.DataFrame:
    # 1. Import (messo dentro la funzione per errori più chiari)
    from PIL import Image
    import augly.image as imaugs

    rng = np.random.RandomState(info["seed"])
    input_dir = info["input_dir"]
    output_dir = info["output_dir"]
    os.makedirs(output_dir, exist_ok=True)

    data = data.reset_index(drop=True)
    if len(data) == 0:
        raise ValueError("Il manifest di input non contiene immagini.")
    if params["p_hflip"] <= 0 and not any(
        params[k] > 0 for k in ("max_rotation", "brightness_range", "contrast_range", "max_blur", "noise_var")
    ):
        raise ValueError("Attiva almeno una trasformazione.")

    # 2. Classi e quante immagini per classe
    has_labels = "label" in data.columns and data["label"].notna().any()
    if has_labels:
        labels = data["label"].astype(str)
    else:
        labels = pd.Series("all", index=data.index)
        if params["balance"]:
            print("[avviso] nessuna colonna 'label': il bilanciamento non è possibile, campiono tra tutte le immagini")

    counts = labels.value_counts()
    print("Immagini per classe:", dict(counts))
    print("Immagini necessarie per bilanciare del tutto:", int((counts.max() - counts).sum()))
    alloc = _allocate(counts, n_rows, params["balance"] and has_labels)
    class_idx = {c: np.where(labels.to_numpy() == c)[0] for c in counts.index}

    # 3. Generazione
    rows = []
    done = 0
    identical = 0
    step = max(1, n_rows // 10)

    for cls, k in alloc.items():
        pool = class_idx[cls]
        for _ in range(int(k)):
            # scelta della sorgente (salta file illeggibili)
            for _attempt in range(10):
                j = int(pool[rng.randint(len(pool))])
                rel_in = str(data.loc[j, "file"])
                try:
                    img = Image.open(os.path.join(input_dir, rel_in))
                    img.load()
                    break
                except Exception as e:
                    print(f"[avviso] immagine non leggibile {rel_in}: {e}")
            else:
                raise RuntimeError("Troppe immagini non leggibili nella classe " + str(cls))

            orig_mode = img.mode
            base = img.convert("RGB")
            if params["max_side"] > 0 and max(base.size) > params["max_side"]:
                scale = params["max_side"] / max(base.size)
                base = base.resize((max(1, int(base.width * scale)), max(1, int(base.height * scale))))
            size = base.size

            ops = _make_ops(params, rng, imaugs)
            chosen = [op for op in ops if rng.rand() < params["p_apply"]]
            if ops and not chosen:
                chosen = [ops[rng.randint(len(ops))]]

            aug = base
            names = []
            for name, fn in chosen:
                aug = fn(aug)
                names.append(name)
            if params["p_hflip"] > 0 and rng.rand() < params["p_hflip"]:
                aug = imaugs.hflip(aug)
                names.append("hflip")

            if aug.size != size:
                aug = aug.resize(size)
            aug = aug.convert("L") if orig_mode == "L" else aug.convert("RGB")
            if np.array_equal(np.asarray(aug), np.asarray(base.convert(aug.mode))):
                identical += 1

            stem = os.path.splitext(os.path.basename(rel_in))[0]
            out_name = f"aug_{done + 1:05d}_{stem}.png"
            aug.save(os.path.join(output_dir, out_name))

            row = {"file": out_name, "source_files": rel_in, "transforms": ";".join(names)}
            if has_labels:
                row["label"] = cls
            rows.append(row)

            done += 1
            if done % step == 0 or done == n_rows:
                info["progress"](done / n_rows, f"{done}/{n_rows}")

    print(f"Immagini generate: {done}. Identiche alla sorgente: {identical}")
    return pd.DataFrame(rows)
