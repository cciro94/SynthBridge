"""
Adapter Python per algoritmi di augmentation di IMMAGINI in SynthBridge.

L'app chiama:   generate(data, n_rows, params, info)

  data    pandas.DataFrame con il manifest di input (colonne principali:
          `file` relativo a info["input_dir"], ed eventualmente `label`, `caption`, ...).
  n_rows  numero di immagini augmentate/sintetiche da produrre (int).
  params  dict con i parametri definiti in algorithm.yaml.
  info    dict con:
            info["modality"]      "image"
            info["input_dir"]     cartella con le immagini reali caricate
            info["output_dir"]    cartella in cui salvare le immagini generate
            info["input_files"]   lista dei percorsi assoluti delle immagini di input
            info["seed"]          seed già impostato per random, numpy, torch
            info["run_dir"]       cartella del run
            info["progress"](f, msg)

Deve salvare i file in info["output_dir"] e restituire un pandas.DataFrame
(output manifest) con almeno la colonna `file` (percorso relativo a info["output_dir"]).
Colonne consigliate: `file`, `label` (o `soft_labels`), `source_files`.
"""

import os
import pandas as pd


def generate(data: pd.DataFrame, n_rows: int, params: dict, info: dict) -> pd.DataFrame:
    from PIL import Image, ImageOps

    input_dir = info["input_dir"]
    output_dir = info["output_dir"]
    os.makedirs(output_dir, exist_ok=True)

    rows = []
    n_in = len(data)
    if n_in == 0:
        raise ValueError("Il manifest di input non contiene immagini.")

    for i in range(n_rows):
        src_row = data.iloc[i % n_in]
        rel_in = str(src_row["file"])
        src_path = os.path.join(input_dir, rel_in)

        out_name = f"aug_{i + 1:04d}_{os.path.basename(rel_in)}"
        out_path = os.path.join(output_dir, out_name)

        # Segnaposto: esegue un flip orizzontale. SOSTITUIRE con l'algoritmo vero!
        with Image.open(src_path) as img:
            aug = ImageOps.mirror(img) if i % 2 == 0 else img.copy()
            aug.save(out_path)

        out_row = {"file": out_name}
        if "label" in data.columns and pd.notna(src_row.get("label")) and params.get("preserve_labels", True):
            out_row["label"] = src_row["label"]
        out_row["source_files"] = rel_in
        rows.append(out_row)

        if (i + 1) % max(1, n_rows // 10) == 0 or i + 1 == n_rows:
            info["progress"]((i + 1) / n_rows, f"{i + 1}/{n_rows}")

    return pd.DataFrame(rows)
