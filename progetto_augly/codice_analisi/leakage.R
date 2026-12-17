#  Sovrapposizione tra test e training (report: 5.5)
#
#  Per ogni immagine di test cerca la più vicina nel training (impronta dHash)
#  e conferma la somiglianza con l'errore sui pixel (versioni 32x32).
#
#  PRIMA DI USARLO: cambia BASE e controlla che i nomi nelle righe
#  controlla_leakage("nome") coincidano con le cartelle in ridotti/.
#  Pacchetti: magick, digest.  Output: analisi/<dataset>/leakage_*.csv

#  Controllo di leakage: quante immagini di test hanno un quasi-duplicato
#  nel training? (usa le cartelle ridotti/<ds>/train e ridotti/<ds>/test)
suppressPackageStartupMessages({
  library(magick)
  library(digest)
})

BASE <- "/Users/fefy/Desktop/dataset_progetto"

estrai_hash <- function(path) {
  img   <- image_convert(image_read(path), colorspace = "Gray")
  gray  <- as.integer(image_data(img, channels = "gray"))
  small <- as.integer(image_data(image_scale(img, "9x8!"), channels = "gray"))
  m     <- matrix(small, nrow = 9, ncol = 8)
  list(md5 = digest(gray, algo = "md5"),
       bits = as.integer(as.vector(m[1:8, ] > m[2:9, ])))
}

leggi_set <- function(dir) {
  paths <- list.files(dir, pattern = "\\.(jpg|jpeg|png)$", recursive = TRUE,
                      full.names = TRUE, ignore.case = TRUE)
  if (length(paths) == 0) stop("Nessuna immagine in ", dir)
  res <- lapply(seq_along(paths), function(i) {
    if (i %% 500 == 0) message("  ", i, "/", length(paths))
    estrai_hash(paths[i])
  })
  list(paths = paths,
       cls   = basename(dirname(paths)),
       md5   = sapply(res, `[[`, "md5"),
       bits  = do.call(rbind, lapply(res, `[[`, "bits")))
}

hamming <- function(A, B) outer(rowSums(A), rowSums(B), "+") - 2 * (A %*% t(B))

grigio32 <- function(p) {
  as.integer(image_data(
    image_scale(image_convert(image_read(p), colorspace = "Gray"), "32x32!"),
    channels = "gray")) / 255
}

controlla_leakage <- function(ds) {
  out_dir <- file.path(BASE, "analisi", ds)
  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  
  message("[", ds, "] lettura training...");  tr <- leggi_set(file.path(BASE, "ridotti", ds, "train"))
  message("[", ds, "] lettura test...");      te <- leggi_set(file.path(BASE, "ridotti", ds, "test"))
  
  # distanze test -> training
  H       <- hamming(te$bits, tr$bits)
  nn_any  <- apply(H, 1, which.min)
  d_any   <- H[cbind(seq_len(nrow(H)), nn_any)]
  H[!outer(te$cls, tr$cls, "==")] <- Inf
  d_same  <- apply(H, 1, min)
  rm(H)
  
  # riferimento: training -> training (stessa classe, escludendo se stesse)
  d_tr <- rep(NA_real_, length(tr$paths))
  for (cl in unique(tr$cls)) {
    ii <- which(tr$cls == cl)
    if (length(ii) > 1) {
      Hs <- hamming(tr$bits[ii, , drop = FALSE], tr$bits[ii, , drop = FALSE])
      diag(Hs) <- Inf
      d_tr[ii] <- apply(Hs, 1, min)
    }
  }
  
  exact_any <- te$md5 %in% tr$md5
  cross     <- d_any <= 5 & tr$cls[nn_any] != te$cls
  
  # verifica sui pixel per le coppie con hash <= 5
  mae32 <- rep(NA_real_, length(d_any))
  cand  <- which(d_any <= 5)
  message("[", ds, "] verifica pixel su ", length(cand), " coppie...")
  for (k in cand) {
    mae32[k] <- mean(abs(grigio32(te$paths[k]) - grigio32(tr$paths[nn_any[k]])))
  }
  
  riassunto <- data.frame(
    dataset = ds,
    n_train = length(tr$paths), n_test = length(te$paths),
    pct_test_copia_esatta_in_train = 100 * mean(exact_any),
    pct_test_dist0 = 100 * mean(d_any <= 0),
    pct_test_dist_le5 = 100 * mean(d_any <= 5),
    pct_test_dist_le10 = 100 * mean(d_any <= 10),
    mediana_dist_test_train_stessa_classe = median(d_same),
    mediana_dist_train_train_stessa_classe = median(d_tr, na.rm = TRUE),
    pct_test_vicino_di_altra_classe_le5 = 100 * mean(cross),
    pct_test_le5_e_mae32_le005 = 100 * mean(!is.na(mae32) & mae32 <= 0.05),
    mediana_mae32_coppie_le5 = if (length(cand)) median(mae32[cand]) else NA
  )
  
  coppie <- data.frame(
    test_file = te$paths, test_classe = te$cls,
    train_file_piu_vicino = tr$paths[nn_any], train_classe = tr$cls[nn_any],
    dist_hash = d_any, dist_hash_stessa_classe = d_same,
    copia_esatta = exact_any, mae32 = mae32
  )
  coppie <- coppie[order(coppie$dist_hash, coppie$mae32), ]
  
  write.csv(riassunto, file.path(out_dir, "leakage_riassunto.csv"), row.names = FALSE)
  write.csv(coppie, file.path(out_dir, "leakage_coppie.csv"), row.names = FALSE)
  message("[", ds, "] salvato in ", out_dir)
  invisible(riassunto)
}

# Esecuzione: usa gli STESSI nomi delle cartelle in ridotti
# Lancia un dataset per volta (commenta gli altri!!!)
leak <- list()
# leak$vehicle <- controlla_leakage("vehicle")
# leak$trash   <- controlla_leakage("trash")
# leak$chest <- controlla_leakage("chest")
leak$covid      <- controlla_leakage("covid")
# leak$food     <- controlla_leakage("food")
print(t(leak$covid))