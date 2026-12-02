# Funzioni di supporto per input/output multimediali (immagini e audio).
# Nessuna dipendenza esterna obbligatoria: usa R base + grDevices.

MEDIA_EXTS <- list(
  image = c("png", "jpg", "jpeg", "bmp", "webp", "gif", "tiff", "tif"),
  audio = c("wav", "mp3", "flac", "ogg", "m4a", "aac")
)

media_accept_attr <- function(modality) {
  paste0(".", MEDIA_EXTS[[modality]], collapse = ",")
}

is_ext_in <- function(paths, exts) {
  tolower(tools::file_ext(paths)) %in% exts
}

read_png_dims <- function(path) {
  tryCatch({
    con <- file(path, "rb")
    on.exit(close(con), add = TRUE)
    hdr <- readBin(con, what = "raw", n = 24L)
    if (length(hdr) < 24L || !identical(hdr[1:8], as.raw(c(0x89, 0x50, 0x4e, 0x47, 0x0d, 0x0a, 0x1a, 0x0a)))) return("")
    w <- sum(as.integer(hdr[17:20]) * c(16777216, 65536, 256, 1))
    h <- sum(as.integer(hdr[21:24]) * c(16777216, 65536, 256, 1))
    sprintf("%dx%d", w, h)
  }, error = function(e) "")
}

read_wav_info <- function(path) {
  tryCatch({
    con <- file(path, "rb")
    on.exit(close(con), add = TRUE)
    hdr <- readBin(con, what = "raw", n = 44L)
    if (length(hdr) < 44L || rawToChar(hdr[1:4]) != "RIFF" || rawToChar(hdr[9:12]) != "WAVE") return("")
    sr <- sum(as.integer(hdr[25:28]) * c(1, 256, 65536, 16777216))
    byte_rate <- sum(as.integer(hdr[29:32]) * c(1, 256, 65536, 16777216))
    data_sz <- file.info(path)$size - 44
    if (sr <= 0 || byte_rate <= 0 || is.na(data_sz) || data_sz <= 0) return("")
    sprintf("%d Hz · %.1fs", sr, data_sz / byte_rate)
  }, error = function(e) "")
}

media_file_detail <- function(path, modality) {
  ext <- tolower(tools::file_ext(path))
  if (modality == "image" && ext == "png") return(read_png_dims(path))
  if (modality == "audio" && ext == "wav") return(read_wav_info(path))
  ""
}

enrich_manifest <- function(df, base_dir, modality) {
  if (!nrow(df) || !"file" %in% names(df)) return(df)
  full <- file.path(base_dir, as.character(df$file))
  exists_vec <- file.exists(full)
  df$format <- toupper(tools::file_ext(df$file))
  df$size_kb <- ifelse(exists_vec, round(file.info(full)$size / 1024, 1), NA_real_)
  df$detail <- ifelse(exists_vec, vapply(full, media_file_detail, character(1), modality = modality), "")
  df
}

# --- Generatori di dataset di esempio (senza file esterni) ------------------

write_wav_pcm16 <- function(path, samples, sample_rate = 16000L) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  pcm <- as.integer(pmax(-32767, pmin(32767, round(samples * 32767))))
  n_bytes <- length(pcm) * 2L
  con <- file(path, "wb")
  on.exit(close(con), add = TRUE)
  writeChar("RIFF", con, eos = NULL)
  writeBin(as.integer(36L + n_bytes), con, size = 4L, endian = "little")
  writeChar("WAVE", con, eos = NULL)
  writeChar("fmt ", con, eos = NULL)
  writeBin(16L, con, size = 4L, endian = "little")       # PCM chunk size
  writeBin(1L, con, size = 2L, endian = "little")        # PCM format
  writeBin(1L, con, size = 2L, endian = "little")        # mono
  writeBin(as.integer(sample_rate), con, size = 4L, endian = "little")
  writeBin(as.integer(sample_rate * 2L), con, size = 4L, endian = "little")
  writeBin(2L, con, size = 2L, endian = "little")        # block align
  writeBin(16L, con, size = 2L, endian = "little")       # bits per sample
  writeChar("data", con, eos = NULL)
  writeBin(as.integer(n_bytes), con, size = 4L, endian = "little")
  writeBin(pcm, con, size = 2L, endian = "little")
}

create_example_media <- function(modality, target_dir) {
  unlink(target_dir, recursive = TRUE)
  dir.create(target_dir, recursive = TRUE, showWarnings = FALSE)

  if (modality == "image") {
    specs <- list(
      list(file = "circle/circle_1.png", label = "circle", bg = "#eaf4ff", fg = "#1d6fa5", shape = "circle", r = 0.28),
      list(file = "circle/circle_2.png", label = "circle", bg = "#eefaf2", fg = "#2a9d5c", shape = "circle", r = 0.22),
      list(file = "square/square_1.png", label = "square", bg = "#fff3e6", fg = "#d96b27", shape = "square", r = 0.26),
      list(file = "square/square_2.png", label = "square", bg = "#fceef5", fg = "#b8326a", shape = "square", r = 0.20)
    )
    for (sp in specs) {
      p <- file.path(target_dir, sp$file)
      dir.create(dirname(p), recursive = TRUE, showWarnings = FALSE)
      grDevices::png(p, width = 128, height = 128, bg = sp$bg)
      op <- graphics::par(mar = c(0, 0, 0, 0))
      graphics::plot.new()
      graphics::plot.window(xlim = c(0, 1), ylim = c(0, 1), asp = 1)
      if (sp$shape == "circle") {
        th <- seq(0, 2 * pi, length.out = 100)
        graphics::polygon(0.5 + sp$r * cos(th), 0.5 + sp$r * sin(th), col = sp$fg, border = NA)
      } else {
        graphics::rect(0.5 - sp$r, 0.5 - sp$r, 0.5 + sp$r, 0.5 + sp$r, col = sp$fg, border = NA)
      }
      graphics::par(op)
      grDevices::dev.off()
    }
    df <- data.frame(
      file = vapply(specs, `[[`, character(1), "file"),
      label = vapply(specs, `[[`, character(1), "label"),
      stringsAsFactors = FALSE
    )
    return(list(name = "example_shapes", manifest = enrich_manifest(df, target_dir, "image"), warnings = character()))
  }

  sr <- 16000L
  t_seq <- seq(0, 1.2, length.out = as.integer(sr * 1.2))
  env <- sin(pi * seq(0, 1, length.out = length(t_seq)))^0.3
  specs <- list(
    list(file = "tone_low/low_1.wav",   label = "tone_low",  caption = "Low frequency pure tone at 220 Hz",  f = 220),
    list(file = "tone_low/low_2.wav",   label = "tone_low",  caption = "Low frequency pure tone at 294 Hz",  f = 293.66),
    list(file = "tone_high/high_1.wav", label = "tone_high", caption = "High frequency harmonic tone at 659 Hz", f = 659.25),
    list(file = "tone_high/high_2.wav", label = "tone_high", caption = "High frequency harmonic tone at 880 Hz", f = 880)
  )
  for (sp in specs) {
    sig <- 0.55 * env * (sin(2 * pi * sp$f * t_seq) + 0.25 * sin(4 * pi * sp$f * t_seq))
    write_wav_pcm16(file.path(target_dir, sp$file), sig, sample_rate = sr)
  }
  df <- data.frame(
    file = vapply(specs, `[[`, character(1), "file"),
    label = vapply(specs, `[[`, character(1), "label"),
    caption = vapply(specs, `[[`, character(1), "caption"),
    stringsAsFactors = FALSE
  )
  list(name = "example_tones", manifest = enrich_manifest(df, target_dir, "audio"), warnings = character())
}

# --- Scansione e unione con CSV metadati -------------------------------------

scan_media_files <- function(dir, modality) {
  all_f <- list.files(dir, recursive = TRUE, full.names = FALSE, all.files = FALSE)
  all_f <- gsub("\\\\", "/", all_f)
  # Ignora artefatti macOS degli archivi zip
  keep <- !grepl("(^|/)__MACOSX(/|$)|(^|/)\\._|(^|/)\\.DS_Store$", all_f)
  all_f <- all_f[keep]
  exts <- MEDIA_EXTS[[modality]]
  sort(all_f[is_ext_in(all_f, exts)])
}

find_zip_csv <- function(dir) {
  csvs <- list.files(dir, pattern = "\\.csv$", recursive = TRUE, full.names = FALSE, ignore.case = TRUE)
  csvs <- csvs[!grepl("(^|/)__MACOSX(/|$)|(^|/)\\._", csvs)]
  if (!length(csvs)) return(NULL)
  preferred <- c("labels.csv", "metadata.csv", "manifest.csv", "train.csv")
  b <- tolower(basename(csvs))
  hit <- match(preferred, b)
  hit <- hit[!is.na(hit)]
  idx <- if (length(hit)) hit[1] else 1L
  file.path(dir, csvs[idx])
}

read_manifest_csv <- function(csv_path) {
  first <- readLines(csv_path, n = 1, warn = FALSE, encoding = "UTF-8")
  sep <- if (length(first) && grepl(";", first, fixed = TRUE) && !grepl(",", first, fixed = TRUE)) ";" else ","
  utils::read.csv(csv_path, sep = sep, stringsAsFactors = FALSE, check.names = FALSE,
                  na.strings = c("", "NA"), fileEncoding = "UTF-8")
}

merge_media_manifest <- function(rel_files, input_dir, modality, csv_path = NULL, lang = default_lang()) {
  warnings <- character()
  inferred_label <- vapply(rel_files, function(f) {
    d <- dirname(f)
    if (d == ".") NA_character_ else basename(d)
  }, character(1), USE.NAMES = FALSE)

  base_df <- data.frame(
    file = rel_files,
    label = inferred_label,
    stringsAsFactors = FALSE
  )

  if (!is.null(csv_path) && file.exists(csv_path)) {
    meta <- tryCatch(read_manifest_csv(csv_path), error = function(e) {
      warnings <<- c(warnings, tr("csv_unreadable", lang, conditionMessage(e)))
      NULL
    })
    if (!is.null(meta) && nrow(meta) > 0 && ncol(meta) > 0) {
      key_candidates <- c("file", "filename", "slice_file_name", "audio_file", "image", "path", "id")
      lower_names <- tolower(names(meta))
      hit <- match(key_candidates, lower_names)
      hit <- hit[!is.na(hit)]
      key_col <- if (length(hit)) names(meta)[hit[1]] else names(meta)[1]

      meta_keys <- gsub("\\\\", "/", trimws(as.character(meta[[key_col]])))
      rel_lower <- tolower(rel_files)
      base_lower <- tolower(basename(rel_files))

      idx <- match(tolower(meta_keys), rel_lower)
      miss <- is.na(idx)
      if (any(miss)) {
        idx2 <- match(tolower(basename(meta_keys[miss])), base_lower)
        idx[miss] <- idx2
      }

      matched <- which(!is.na(idx))
      if (!length(matched)) {
        warnings <- c(warnings, tr("media_csv_no_match", lang, key_col))
      } else {
        extra_cols <- setdiff(names(meta), key_col)
        if ("class" %in% tolower(extra_cols) && !"label" %in% tolower(extra_cols)) {
          c_idx <- which(tolower(extra_cols) == "class")[1]
          names(meta)[names(meta) == extra_cols[c_idx]] <- "label"
          extra_cols[c_idx] <- "label"
        }
        for (col in extra_cols) {
          if (!col %in% names(base_df)) base_df[[col]] <- NA
          vals <- meta[[col]][matched]
          # Se è 'label', aggiorna anche la colonna esistente
          base_df[[col]][idx[matched]] <- as.character(vals)
        }
      }
    }
  }

  # Rimuove label se tutte NA per pulizia, mantenendo la colonna solo se valorizzata o utile
  list(manifest = enrich_manifest(base_df, input_dir, modality), warnings = warnings)
}

stage_uploaded_media <- function(modality, source_type, files_df = NULL, zip_df = NULL,
                                 csv_df = NULL, target_dir, lang = default_lang()) {
  unlink(target_dir, recursive = TRUE)
  dir.create(target_dir, recursive = TRUE, showWarnings = FALSE)
  warnings <- character()
  exts <- MEDIA_EXTS[[modality]]
  ds_name <- ""

  if (source_type == "files") {
    if (is.null(files_df) || !nrow(files_df)) stop(tr("media_no_files", lang))
    valid <- is_ext_in(files_df$name, exts)
    if (!all(valid)) {
      warnings <- c(warnings, tr("media_skipped_files", lang, sum(!valid)))
    }
    files_df <- files_df[valid, , drop = FALSE]
    if (!nrow(files_df)) stop(tr("media_no_valid_files", lang, paste(exts, collapse = ", ")))

    for (i in seq_len(nrow(files_df))) {
      nm <- basename(gsub("\\\\", "/", files_df$name[i]))
      dst <- file.path(target_dir, nm)
      if (file.exists(dst)) {
        stem <- tools::file_path_sans_ext(nm)
        ext <- tools::file_ext(nm)
        dst <- file.path(target_dir, sprintf("%s_%d.%s", stem, i, ext))
      }
      file.copy(files_df$datapath[i], dst, overwrite = TRUE)
    }
    ds_name <- if (nrow(files_df) == 1) files_df$name[1] else sprintf("%d file", nrow(files_df))
  } else if (source_type == "zip") {
    if (is.null(zip_df) || !nrow(zip_df)) stop(tr("media_no_zip", lang))
    utils::unzip(zip_df$datapath[1], exdir = target_dir)
    ds_name <- zip_df$name[1]
  }

  rel_files <- scan_media_files(target_dir, modality)
  if (!length(rel_files)) stop(tr("media_no_valid_files", lang, paste(exts, collapse = ", ")))

  csv_path <- if (!is.null(csv_df) && nrow(csv_df)) {
    csv_df$datapath[1]
  } else if (source_type == "zip") {
    find_zip_csv(target_dir)
  } else {
    NULL
  }

  merged <- merge_media_manifest(rel_files, target_dir, modality, csv_path = csv_path, lang = lang)
  list(name = ds_name, manifest = merged$manifest, warnings = c(warnings, merged$warnings))
}

# Crea un archivio ZIP con output/ e output_manifest.csv.
create_output_zip <- function(run_dir, out_zip) {
  files <- character()
  if (file.exists(file.path(run_dir, "output_manifest.csv"))) files <- c(files, "output_manifest.csv")
  if (dir.exists(file.path(run_dir, "output"))) {
    out_files <- list.files(file.path(run_dir, "output"), recursive = TRUE, full.names = FALSE)
    if (length(out_files)) files <- c(files, file.path("output", out_files))
  }
  if (!length(files)) stop("No output files to archive.")

  out_zip_abs <- normalizePath(out_zip, winslash = "/", mustWork = FALSE)
  old_wd <- setwd(run_dir)
  on.exit(setwd(old_wd), add = TRUE)

  status <- suppressWarnings(utils::zip(out_zip_abs, files = files, flags = "-r9Xq"))
  if (!identical(status, 0L) || !file.exists(out_zip_abs)) {
    py <- Sys.which("python3")
    if (!nzchar(py)) py <- Sys.which("python")
    if (nzchar(py)) {
      script <- paste(
        "import sys, zipfile, os",
        "z = zipfile.ZipFile(sys.argv[1], 'w', zipfile.ZIP_DEFLATED)",
        "for p in sys.argv[2:]:",
        "    if os.path.isfile(p): z.write(p)",
        "z.close()",
        sep = "\n"
      )
      res <- system2(py, c("-c", shQuote(script), shQuote(out_zip_abs), shQuote(files)))
      if (!identical(res, 0L)) stop("Unable to create ZIP archive.")
    } else {
      stop("Unable to create ZIP archive.")
    }
  }
}

