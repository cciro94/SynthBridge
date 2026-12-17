#  Tabella riassuntiva dei cinque dataset (report: 7.4)
#
#  Non analizza immagini: legge i CSV (gia salvati in analisi)prodotti dagli 
# altri script, quindi va lanciato DOPO analisi_immagini.R e leakage.R.
#
#  PRIMA DI USARLO: cambia BASE e controlla il vettore DS (nome nel report =
#  cartella in analisi/).  Output: analisi/tabella_riassuntiva.csv


BASE <- "/Users/fefy/Desktop/dataset_progetto"

# nome nel report = nome della cartella in dataset_progetto/analisi
DS <- c(TrashNet = "trash", Vehicle = "vehicle", Food11 = "food",
        ChestXRay = "chest", COVID19 = "covid")

leggi <- function(ds, f) {
  p <- file.path(BASE, "analisi", ds, f)
  if (!file.exists(p)) stop("Manca il file: ", p)
  read.csv(p, stringsAsFactors = FALSE)
}

riga <- function(ds) {
  r  <- leggi(ds, "riassunto.csv")
  pc <- leggi(ds, "per_classe.csv")
  ks <- leggi(ds, "fedelta_ks.csv")
  lk <- leggi(ds, "leakage_riassunto.csv")
  i  <- which.max(pc$generate_per_sorgente)
  ml <- ks[ks$feature == "mean_gray", ]
  sg <- ks[ks$feature == "sd_gray", ]
  data.frame(
    n_reali_train         = r$n_reali_train,
    n_generate            = r$n_generate,
    copie_esatte_sorgente = r$copie_esatte_della_sorgente,
    mediana_dist_sorgente = r$mediana_dist_sorgente,
    pct_sorgente_entro10  = round(r$pct_sorgente_dist_le10, 1),
    mae_medio             = round(r$mae_medio, 3),
    ssim_globale          = round(r$ssim_globale_medio, 2),
    max_gen_per_sorgente  = round(max(pc$generate_per_sorgente), 1),
    classe_max_riuso      = pc$classe[i],
    D_luminosita          = sprintf("%.2f-%.2f", min(ml$D), max(ml$D)),
    D_contrasto           = sprintf("%.2f-%.2f", min(sg$D), max(sg$D)),
    sd_contrasto_reali    = sprintf("%.1f-%.1f", min(sg$sd_reale), max(sg$sd_reale)),
    leakage_confermato    = round(lk$pct_test_le5_e_mae32_le005, 1),
    check.names = FALSE
  )
}

tab <- do.call(rbind, lapply(DS, riga))
rownames(tab) <- names(DS)

out <- file.path(BASE, "analisi", "tabella_riassuntiva.csv")
write.csv(tab, out)
message("Salvata in ", out)
print(t(tab))