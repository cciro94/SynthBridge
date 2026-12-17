#  Immagini anomale per luminosità e contrasto, regola dell'IQR (report: 5.2)
#
#  ATTENZIONE: usa le feature salvate da classificatore.R, quindi va lanciato
#  DOPO classificatore.R (legge analisi/cache_feature/<dataset>_train.rds).
#
#  PRIMA DI USARLO: cambia BASE e controlla il vettore DS (nome nel report =
#  cartella in ridotti/).  Output: analisi/outlier_riepilogo.csv

BASE <- "/Users/fefy/Desktop/dataset_progetto"
# nome nel report = cartella in ridotti
DS <- c(TrashNet = "trash", Vehicle = "vehicle", Food11 = "food",
        ChestXRay = "chest", COVID19 = "covid")

out <- do.call(rbind, lapply(names(DS), function(n) {
  X   <- readRDS(file.path(BASE, "analisi", "cache_feature", paste0(n, "_train.rds")))
  p   <- list.files(file.path(BASE, "ridotti", DS[[n]], "train"),
                    pattern = "\\.(jpg|jpeg|png)$", recursive = TRUE,
                    full.names = TRUE, ignore.case = TRUE)
  stopifnot(nrow(X) == length(p))
  cl  <- basename(dirname(p))
  m   <- X[, 97] * 255          # luminosità media
  s   <- X[, 98] * 255          # deviazione standard dei grigi (contrasto)
  fuori <- function(v) {        # regola dell'IQR, per classe
    r <- rep(FALSE, length(v))
    for (c in unique(cl)) {
      i <- cl == c; q <- quantile(v[i], c(.25, .75)); w <- 1.5 * diff(q)
      r[i] <- v[i] < q[1] - w | v[i] > q[2] + w
    }
    r
  }
  data.frame(dataset = n, n = length(p),
             pct_outlier_luminosita = round(100 * mean(fuori(m)), 1),
             pct_outlier_contrasto  = round(100 * mean(fuori(s)), 1),
             pct_quasi_uniformi_sd_lt5 = round(100 * mean(s < 5), 2),
             pct_molto_scure_o_chiare = round(100 * mean(m < 20 | m > 235), 2))
}))
print(out)
write.csv(out, file.path(BASE, "analisi", "outlier_riepilogo.csv"), row.names = FALSE)