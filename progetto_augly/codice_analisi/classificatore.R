#  Utilità in classificazione: scenari A, B, C (report: 7.3)
#
#  Random Forest (ranger) su 98 feature elementari per immagine; confronta
#  training reale (A), reale + AugLy (B), reale + duplicati casuali (C),
#  sempre su test reale, con 5 semi.
#
#  PRIMA DI USARLO: cambia BASE e, nel blocco DS, i nomi delle cartelle
#  (rid = cartella in ridotti/, run = cartella in generati/).
#  Pacchetti: magick, ranger.
#  Le feature vengono salvate in analisi/cache_feature/ (la prima esecuzione
#  è lenta, le successive no).
#  Output: analisi/classificatore_*.csv
#
# RQ1: il bilanciamento con AugLy migliora il riconoscimento delle classi minoritarie?
suppressPackageStartupMessages({ library(magick); library(ranger) })

BASE <- "/Users/fefy/Desktop/dataset_progetto"
# nome nel report -> cartella in ridotti/ e cartella in generati/
DS <- list(
  TrashNet  = list(rid = "trash",   run = "trashnet_standard"),
  Vehicle   = list(rid = "vehicle", run = "vehicle_standard"),
  Food11    = list(rid = "food",    run = "food_standard"),
  ChestXRay = list(rid = "chest",   run = "chest_xray_standard"),
  COVID19   = list(rid = "covid",   run = "covid_standard")
)
SEEDS <- 1:5
CACHE <- file.path(BASE, "analisi", "cache_feature")
dir.create(CACHE, recursive = TRUE, showWarnings = FALSE)

#feature di una immagine: 32 (istogramma) + 64 (miniatura 8x8) + 2
feat <- function(path) {
  g <- image_convert(image_read(path), colorspace = "Gray")
  v <- as.integer(image_data(g, channels = "gray"))
  h <- tabulate(findInterval(v, seq(0, 256, by = 8)), nbins = 32) / length(v)
  t <- as.integer(image_data(image_scale(g, "8x8!"), channels = "gray")) / 255
  c(h, t, mean(v) / 255, sd(v) / 255)
}
feat_set <- function(paths, cache_file) {
  if (file.exists(cache_file)) return(readRDS(cache_file))
  X <- t(sapply(seq_along(paths), function(i) {
    if (i %% 1000 == 0) message("  ", i, "/", length(paths))
    feat(paths[i])
  }))
  saveRDS(X, cache_file)
  X
}
lista_dir <- function(dir) {
  p <- list.files(dir, pattern = "\\.(jpg|jpeg|png)$", recursive = TRUE,
                  full.names = TRUE, ignore.case = TRUE)
  list(paths = p, cls = basename(dirname(p)))
}

#generate: manifest di output (colonne file + source_files +label)
carica_generate <- function(run) {
  gen_dir <- file.path(BASE, "generati", run)
  man <- NULL
  for (f in list.files(gen_dir, pattern = "\\.csv$", recursive = TRUE, full.names = TRUE)) {
    d <- tryCatch(read.csv(f, stringsAsFactors = FALSE), error = function(e) NULL)
    if (!is.null(d) && all(c("file", "source_files", "label") %in% names(d))) { man <- d; break }
  }
  if (is.null(man)) stop("Manifest di output non trovato in ", gen_dir)
  imgs <- list.files(gen_dir, pattern = "\\.(png|jpg|jpeg)$", recursive = TRUE,
                     full.names = TRUE, ignore.case = TRUE)
  m <- setNames(imgs, basename(imgs))
  p <- unname(m[basename(man$file)])
  if (anyNA(p)) stop("Immagini generate mancanti in ", gen_dir)
  list(paths = p, cls = as.character(man$label))
}

# metriche
metriche <- function(truth, pred, classes) {
  cm   <- table(factor(truth, classes), factor(pred, classes))
  tp   <- diag(cm)
  rec  <- tp / rowSums(cm)
  prec <- tp / colSums(cm); prec[is.nan(prec)] <- 0
  f1   <- ifelse(prec + rec == 0, 0, 2 * prec * rec / (prec + rec))
  list(acc = sum(tp) / sum(cm), macro_f1 = mean(f1), recall = rec)
}

valuta <- function(nome, cfg) {
  message("== ", nome)
  tr <- lista_dir(file.path(BASE, "ridotti", cfg$rid, "train"))
  te <- lista_dir(file.path(BASE, "ridotti", cfg$rid, "test"))
  ge <- carica_generate(cfg$run)
  classes <- sort(unique(tr$cls))
  minoritarie <- sort(unique(ge$cls))
  
  message("feature training...");  Xtr <- feat_set(tr$paths, file.path(CACHE, paste0(nome, "_train.rds")))
  message("feature test...");      Xte <- feat_set(te$paths, file.path(CACHE, paste0(nome, "_test.rds")))
  message("feature generate...");  Xge <- feat_set(ge$paths, file.path(CACHE, paste0(nome, "_gen.rds")))
  
  set.seed(123)
  n_gen <- table(ge$cls)
  idx_dup <- unlist(lapply(names(n_gen), function(cl) {
    pool <- which(tr$cls == cl)
    pool[sample.int(length(pool), n_gen[[cl]], replace = TRUE)]
  }))
  
  scenari <- list(
    A_sbilanciato = list(X = Xtr,            y = tr$cls),
    B_bilanciato  = list(X = rbind(Xtr, Xge), y = c(tr$cls, ge$cls)),
    C_duplicazione = list(X = rbind(Xtr, Xtr[idx_dup, , drop = FALSE]),
                          y = c(tr$cls, tr$cls[idx_dup]))
  )
  righe <- list(); per_cl <- list()
  for (sc in names(scenari)) for (s in SEEDS) {
    d  <- scenari[[sc]]
    #rf <- ranger(x = d$X, y = factor(d$y, classes), num.trees = 300, seed = s)
    #pr <- as.character(predict(rf, Xte)$predictions)
    dtr <- data.frame(d$X); names(dtr) <- paste0("f", seq_len(ncol(d$X)))
    dtr$y <- factor(d$y, classes)
    dte <- data.frame(Xte); names(dte) <- paste0("f", seq_len(ncol(Xte)))
    rf <- ranger(y ~ ., data = dtr, num.trees = 300, seed = s)
    pr <- as.character(predict(rf, data = dte)$predictions)
    m  <- metriche(te$cls, pr, classes)
    righe[[length(righe) + 1]] <- data.frame(
      dataset = nome, scenario = sc, seed = s, accuracy = m$acc, macro_f1 = m$macro_f1,
      recall_minoritarie = mean(m$recall[minoritarie]))
    per_cl[[length(per_cl) + 1]] <- data.frame(
      dataset = nome, scenario = sc, seed = s, classe = classes, recall = as.numeric(m$recall),
      n_test = as.integer(table(factor(te$cls, classes))), minoritaria = classes %in% minoritarie)
  }
  list(run = do.call(rbind, righe), per_classe = do.call(rbind, per_cl))
}

ris <- lapply(names(DS), function(n) valuta(n, DS[[n]]))
runs <- do.call(rbind, lapply(ris, `[[`, "run"))
pcl  <- do.call(rbind, lapply(ris, `[[`, "per_classe"))

# riepilogo: media e deviazione standard sui 5 seed
agg <- aggregate(cbind(accuracy, macro_f1, recall_minoritarie) ~ dataset + scenario,
                 data = runs, FUN = function(x) c(m = mean(x), s = sd(x)))
agg <- do.call(data.frame, agg)
riep <- reshape(agg, idvar = "dataset", timevar = "scenario", direction = "wide")
riep$delta_macroF1   <- riep$macro_f1.m.B_bilanciato - riep$macro_f1.m.A_sbilanciato
riep$delta_recallMin <- riep$recall_minoritarie.m.B_bilanciato - riep$recall_minoritarie.m.A_sbilanciato

pcl_agg <- aggregate(recall ~ dataset + scenario + classe + minoritaria + n_test, data = pcl, FUN = mean)

write.csv(runs, file.path(BASE, "analisi", "classificatore_runs.csv"), row.names = FALSE)
write.csv(riep, file.path(BASE, "analisi", "classificatore_riepilogo.csv"), row.names = FALSE)
write.csv(pcl_agg, file.path(BASE, "analisi", "classificatore_per_classe.csv"), row.names = FALSE)
print(round(riep[, c("dataset", "macro_f1.m.A_sbilanciato", "macro_f1.m.B_bilanciato", "delta_macroF1",
                     "recall_minoritarie.m.A_sbilanciato", "recall_minoritarie.m.B_bilanciato",
                     "delta_recallMin")][, -1], 3))
print(riep$dataset)