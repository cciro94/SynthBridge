"""
Adapter Python per algoritmi di augmentation AUDIO in SynthBridge.

L'app chiama:   generate(data, n_rows, params, info)

  data    pandas.DataFrame con il manifest di input (colonne principali:
          `file` relativo a info["input_dir"], ed eventualmente `label`, `caption`, ...).
  n_rows  numero di file audio augmentati/sintetici da produrre (int).
  params  dict con i parametri definiti in algorithm.yaml.
  info    dict con:
            info["modality"]      "audio"
            info["input_dir"]     cartella con i file audio reali caricati
            info["output_dir"]    cartella in cui salvare i file audio (o spettrogrammi) generati
            info["input_files"]   lista dei percorsi assoluti dei file audio di input
            info["seed"]          seed già impostato per random, numpy, torch
            info["run_dir"]       cartella del run
            info["progress"](f, msg)

Deve salvare i file in info["output_dir"] e restituire un pandas.DataFrame
(output manifest) con almeno la colonna `file` (percorso relativo a info["output_dir"]).
Colonne consigliate: `file`, `label`, `caption`, `source_files`.
"""

import os
import shutil
import wave
import numpy as np
import pandas as pd


def generate(data: pd.DataFrame, n_rows: int, params: dict, info: dict) -> pd.DataFrame:
    input_dir = info["input_dir"]
    output_dir = info["output_dir"]
    os.makedirs(output_dir, exist_ok=True)

    rows = []
    n_in = len(data)
    if n_in == 0:
        raise ValueError("Il manifest di input non contiene file audio.")

    noise_level = float(params.get("noise_level", 0.005))

    for i in range(n_rows):
        src_row = data.iloc[i % n_in]
        rel_in = str(src_row["file"])
        src_path = os.path.join(input_dir, rel_in)

        out_name = f"aug_{i + 1:04d}_{os.path.basename(rel_in)}"
        out_path = os.path.join(output_dir, out_name)

        # Segnaposto: per WAV aggiunge lieve rumore gaussiano, altrimenti copia. SOSTITUIRE!
        if src_path.lower().endswith(".wav"):
            with wave.open(src_path, "rb") as wf:
                wf_params = wf.getparams()
                frames = wf.readframes(wf.getnframes())
            if wf_params.sampwidth == 2:
                samples = np.frombuffer(frames, dtype=np.int16).astype(np.float32) / 32768.0
                noisy = np.clip(samples + np.random.normal(0.0, noise_level, size=samples.shape), -1.0, 1.0)
                out_pcm = (noisy * 32767.0).astype(np.int16).tobytes()
                with wave.open(out_path, "wb") as wf_out:
                    wf_out.setparams(wf_params)
                    wf_out.writeframes(out_pcm)
            else:
                shutil.copy2(src_path, out_path)
        else:
            shutil.copy2(src_path, out_path)

        out_row = {"file": out_name}
        if params.get("preserve_labels", True):
            for col in ("label", "caption"):
                if col in data.columns and pd.notna(src_row.get(col)):
                    out_row[col] = src_row[col]
        out_row["source_files"] = rel_in
        rows.append(out_row)

        if (i + 1) % max(1, n_rows // 10) == 0 or i + 1 == n_rows:
            info["progress"]((i + 1) / n_rows, f"{i + 1}/{n_rows}")

    return pd.DataFrame(rows)
