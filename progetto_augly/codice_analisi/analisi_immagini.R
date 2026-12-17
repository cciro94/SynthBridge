#  Duplicati, fedeltà e diversità delle immagini generate (report: 5.4, 7.1, 7.2)
#
#  Per ogni dataset confronta le immagini generate con le reali del training:
#  copie esatte, distanze tra impronte dHash, riuso delle sorgenti, test KS
#  su luminosità e contrasto, MAE e SSIM rispetto alla sorgente.
#
#  PRIMA DI USARLO:
#   - cambia BASE con la cartella che contiene ridotti/, generati/ e analisi/
#   - nelle righe analizza_dataset("nome", "run") in fondo, i nomi devono
#     coincidere con le cartelle in ridotti/ e in generati/
#   - pacchetti: magick, digest, ggplot2
#  Output: analisi/<dataset>/ (CSV e grafici)
suppressPackageStartupMessages({
  library(magick)
  library(digest)
  library(ggplot2)
})

BASE <- "/Users/fefy/Desktop/dataset_progetto"
FEATURES <- c("mean_gray", "sd_gray", "R", "G", "B")

#Estrazione di feature da una singola immagine
estrai <- function(path) {
  img  <- image_read(path)
  info <- image_info(img)
  rgb  <- as.integer(image_data(img, channels = "rgb"))
  dim(rgb) <- c(3, info$width * info$height)
  g    <- image_convert(img, colorspace = "Gray")
  gray <- as.integer(image_data(g, channels = "gray"))
  # dHash: griglia 9x8 in grigio, confronto tra pixel adiacenti -> 64 bit
  small <- as.integer(image_data(image_scale(g, "9x8!"), channels = "gray"))
  m     <- matrix(small, nrow = 9, ncol = 8)
  bits  <- as.integer(as.vector(m[1:8, ] > m[2:9, ]))
  list(mean_gray = mean(gray), sd_gray = sd(gray),
       R = mean(rgb[1, ]), G = mean(rgb[2, ]), B = mean(rgb[3, ]),
       md5 = digest(gray, algo = "md5"), bits = bits)
}

carica_set <- function(paths) {
  res <- lapply(seq_along(paths), function(i) {
    if (i %% 500 == 0) message("  ", i, "/", length(paths))
    estrai(paths[i])
  })
  feat <- data.frame(
    path = paths,
    mean_gray = sapply(res, `[[`, "mean_gray"),
    sd_gray   = sapply(res, `[[`, "sd_gray"),
    R = sapply(res, `[[`, "R"),
    G = sapply(res, `[[`, "G"),
    B = sapply(res, `[[`, "B"),
    md5 = sapply(res, `[[`, "md5"),
    stringsAsFactors = FALSE
  )
  list(feat = feat, bits = do.call(rbind, lapply(res, `[[`, "bits")))
}

# distanza di Hamming tra due matrici di bit (righe = immagini)
hamming <- function(A, B) {
  outer(rowSums(A), rowSums(B), "+") - 2 * (A %*% t(B))
}

# confronto pixel a pixel tra immagine generata e sua sorgente
metriche_coppia <- function(p_gen, p_src) {
  leggi <- function(p) as.integer(image_data(
    image_convert(image_read(p), colorspace = "Gray"), channels = "gray")) / 255
  a <- leggi(p_gen); b <- leggi(p_src)
  if (length(a) != length(b)) return(c(mae = NA, cor = NA, ssim_globale = NA))
  c1 <- 0.01^2; c2 <- 0.03^2
  ssim <- ((2 * mean(a) * mean(b) + c1) * (2 * cov(a, b) + c2)) /
    ((mean(a)^2 + mean(b)^2 + c1) * (var(a) + var(b) + c2))
  c(mae = mean(abs(a - b)),
    cor = suppressWarnings(cor(a, b)),
    ssim_globale = ssim)
}

# Analisi completa di un dataset
analizza_dataset <- function(ds, run, soglie = c(0, 5, 10)) {
  real_dir <- file.path(BASE, "ridotti", ds, "train")
  gen_dir  <- file.path(BASE, "generati", run)
  out_dir  <- file.path(BASE, "analisi", ds)
  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  
  # 1. manifest di output: il CSV con colonne file + source_files
  csvs <- list.files(gen_dir, pattern = "\\.csv$", recursive = TRUE, full.names = TRUE)
  man <- NULL
  for (f in csvs) {
    d <- tryCatch(read.csv(f, stringsAsFactors = FALSE), error = function(e) NULL)
    if (!is.null(d) && all(c("file", "source_files") %in% names(d))) { man <- d; break }
  }
  if (is.null(man)) stop("Manifest di output non trovato in ", gen_dir)
  man$file <- basename(man$file)
  
  gen_paths <- list.files(gen_dir, pattern = "\\.(png|jpg|jpeg)$",
                          recursive = TRUE, full.names = TRUE, ignore.case = TRUE)
  gen_map <- setNames(gen_paths, basename(gen_paths))
  man$path <- unname(gen_map[man$file])
  if (anyNA(man$path)) stop("Immagini generate mancanti, ad esempio: ",
                            paste(head(man$file[is.na(man$path)], 3), collapse = ", "))
  
  # 2. immagini reali del training e collegamento alla sorgente
  real_paths <- list.files(real_dir, pattern = "\\.(jpg|jpeg|png)$",
                           recursive = TRUE, full.names = TRUE, ignore.case = TRUE)
  real_class <- basename(dirname(real_paths))
  real_map   <- setNames(real_paths, basename(real_paths))
  man$src_path <- unname(real_map[basename(man$source_files)])
  if (anyNA(man$src_path)) stop("Sorgenti non trovate, ad esempio: ",
                                paste(head(man$source_files[is.na(man$src_path)], 3), collapse = ", "))
  idx_src <- match(man$src_path, real_paths)
  man$classe <- real_class[idx_src]
  message("Reali: ", length(real_paths), " | Generate: ", nrow(man))
  
  # 3. feature e impronte
  message("Lettura immagini reali...");    R <- carica_set(real_paths)
  message("Lettura immagini generate..."); G <- carica_set(man$path)
  real_feat <- R$feat; real_feat$classe <- real_class
  gen_feat  <- G$feat; gen_feat$classe  <- man$classe
  
  # 4. copie esatte
  exact_src      <- G$feat$md5 == R$feat$md5[idx_src]
  exact_any_real <- G$feat$md5 %in% R$feat$md5
  exact_gen_gen  <- sum(duplicated(G$feat$md5))
  
  # 5. distanze di hash
  Hgr <- hamming(G$bits, R$bits)
  d_src     <- Hgr[cbind(seq_len(nrow(Hgr)), idx_src)]   # generata -> sua sorgente
  d_nn_real <- apply(Hgr, 1, min)                         # generata -> reale più vicina
  rm(Hgr)
  
  d_real_nn <- rep(NA_real_, length(real_paths))          # reale -> reale più vicina (stessa classe)
  for (cl in unique(real_class)) {
    ii <- which(real_class == cl)
    if (length(ii) > 1) {
      Hs <- hamming(R$bits[ii, , drop = FALSE], R$bits[ii, , drop = FALSE])
      diag(Hs) <- Inf
      d_real_nn[ii] <- apply(Hs, 1, min)
    }
  }
  d_gen_nn <- rep(NA_real_, nrow(man))                    # generata -> generata più vicina (stessa classe)
  for (cl in unique(man$classe)) {
    ii <- which(man$classe == cl)
    if (length(ii) > 1) {
      Hs <- hamming(G$bits[ii, , drop = FALSE], G$bits[ii, , drop = FALSE])
      diag(Hs) <- Inf
      d_gen_nn[ii] <- apply(Hs, 1, min)
    }
  }
  
  # 6. riepilogo globale
  riassunto <- data.frame(
    dataset = ds, run = run,
    n_reali_train = length(real_paths), n_generate = nrow(man),
    copie_esatte_della_sorgente = sum(exact_src),
    copie_esatte_di_una_reale = sum(exact_any_real),
    duplicati_esatti_tra_generate = exact_gen_gen,
    mediana_dist_sorgente = median(d_src),
    mediana_dist_reale_piu_vicina = median(d_nn_real),
    mediana_nn_reale_reale = median(d_real_nn, na.rm = TRUE),
    mediana_nn_gen_gen = median(d_gen_nn, na.rm = TRUE)
  )
  for (s in soglie) {
    riassunto[[paste0("pct_sorgente_dist_le", s)]]  <- 100 * mean(d_src <= s)
    riassunto[[paste0("pct_reale_vicina_dist_le", s)]] <- 100 * mean(d_nn_real <= s)
  }
  
  # 7. per classe (riuso delle sorgenti e diversità)
  cl_gen <- sort(unique(man$classe))
  per_classe <- do.call(rbind, lapply(cl_gen, function(cl) {
    i <- man$classe == cl
    n_src <- length(unique(man$src_path[i]))
    data.frame(classe = cl,
               n_reali_train = sum(real_class == cl),
               n_generate = sum(i),
               sorgenti_usate = n_src,
               generate_per_sorgente = sum(i) / n_src,
               med_dist_sorgente = median(d_src[i]),
               pct_sorgente_le5 = 100 * mean(d_src[i] <= 5),
               med_nn_gen_gen = median(d_gen_nn[i], na.rm = TRUE),
               med_nn_reale_reale = median(d_real_nn[real_class == cl], na.rm = TRUE))
  }))
  
  # 8. fedeltà: KS per classe e feature
  ks_tab <- do.call(rbind, lapply(cl_gen, function(cl) {
    do.call(rbind, lapply(FEATURES, function(f) {
      x <- real_feat[[f]][real_feat$classe == cl]
      y <- gen_feat[[f]][gen_feat$classe == cl]
      k <- suppressWarnings(ks.test(x, y))
      data.frame(classe = cl, feature = f,
                 media_reale = mean(x), media_gen = mean(y),
                 sd_reale = sd(x), sd_gen = sd(y),
                 D = unname(k$statistic), p_value = k$p.value)
    }))
  }))
  
  # 9. confronto pixel a pixel con la sorgente
  message("Confronto con le sorgenti...")
  pm <- t(sapply(seq_len(nrow(man)), function(i) {
    if (i %% 500 == 0) message("  ", i, "/", nrow(man))
    metriche_coppia(man$path[i], man$src_path[i])
  }))
  pair <- data.frame(file = man$file, classe = man$classe, pm, dist_hash = d_src)
  riassunto$mae_medio <- mean(pair$mae, na.rm = TRUE)
  riassunto$ssim_globale_medio <- mean(pair$ssim_globale, na.rm = TRUE)
  
  # 10. grafici
  dd <- rbind(
    data.frame(tipo = "generata -> sua sorgente", d = d_src),
    data.frame(tipo = "generata -> reale più vicina", d = d_nn_real),
    data.frame(tipo = "reale -> reale più vicina (stessa classe)", d = d_real_nn[!is.na(d_real_nn)])
  )
  p1 <- ggplot(dd, aes(d, colour = tipo)) + geom_density() +
    labs(x = "Distanza di Hamming dHash (64 bit)", y = "Densità", colour = NULL,
         title = paste("Distanze tra impronte -", ds)) +
    theme_minimal() + theme(legend.position = "bottom")
  ggsave(file.path(out_dir, "distanze_hash.png"), p1, width = 8, height = 5, dpi = 150)
  
  dl <- rbind(
    data.frame(origine = "reale", classe = real_feat$classe, mean_gray = real_feat$mean_gray),
    data.frame(origine = "generata", classe = gen_feat$classe, mean_gray = gen_feat$mean_gray)
  )
  dl <- dl[dl$classe %in% cl_gen, ]
  p2 <- ggplot(dl, aes(mean_gray, colour = origine)) + geom_density() +
    facet_wrap(~classe, scales = "free_y") +
    labs(x = "Luminosità media (0-255)", y = "Densità", colour = NULL,
         title = paste("Luminosità reale vs generata -", ds)) +
    theme_minimal()
  ggsave(file.path(out_dir, "luminosita_per_classe.png"), p2, width = 9, height = 6, dpi = 150)
  
  # 11. salvataggio
  write.csv(riassunto, file.path(out_dir, "riassunto.csv"), row.names = FALSE)
  write.csv(per_classe, file.path(out_dir, "per_classe.csv"), row.names = FALSE)
  write.csv(ks_tab, file.path(out_dir, "fedelta_ks.csv"), row.names = FALSE)
  write.csv(pair, file.path(out_dir, "coppie_gen_sorgente.csv"), row.names = FALSE)
  message("Risultati salvati in ", out_dir)
  invisible(list(riassunto = riassunto, per_classe = per_classe, ks = ks_tab, coppie = pair))
}

# Esecuzione (cambia i due nomi per gli altri dataset)
res <- analizza_dataset("covid", "covid_standard")
print(t(res$riassunto))
print(res$per_classe)
print(res$ks[res$ks$feature %in% c("mean_gray", "sd_gray"), ], digits = 3, row.names = FALSE)