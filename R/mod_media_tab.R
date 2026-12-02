# Modulo Shiny riutilizzabile per le schede Immagini e Audio.
# Riusa params_panel(), collect_params(), algorithm_ready(), start_env_setup() e start_job().

media_tab_ui <- function(id, modality, default_lang = "it") {
  ns <- NS(id)
  L0 <- default_lang

  layout_sidebar(
    sidebar = sidebar(width = 380, open = "always",
      h6(tr_ui("step_data")),
      radioButtons(
        ns("source"), NULL, inline = TRUE,
        choiceNames = list(tr_ui("src_example"), tr_ui("src_media_files"), tr_ui("src_media_zip")),
        choiceValues = c("example", "files", "zip")
      ),
      conditionalPanel("input.source == 'files'", ns = ns,
        i18n_placeholder(
          fileInput(ns("files"), NULL, multiple = TRUE, accept = media_accept_attr(modality),
                    buttonLabel = tr_ui("browse"), placeholder = tr("no_file", L0)),
          "no_file"
        )
      ),
      conditionalPanel("input.source == 'zip'", ns = ns,
        i18n_placeholder(
          fileInput(ns("zip_file"), NULL, accept = ".zip",
                    buttonLabel = tr_ui("browse"), placeholder = tr("no_file", L0)),
          "no_file"
        ),
        tags$div(class = "form-text param-help", tr_ui("media_zip_hint"))
      ),
      conditionalPanel("input.source != 'example'", ns = ns,
        i18n_placeholder(
          fileInput(ns("labels_csv"), tr_ui("media_labels_csv"), accept = ".csv",
                    buttonLabel = tr_ui("browse"), placeholder = tr("no_file", L0)),
          "no_file"
        ),
        tags$div(class = "form-text param-help", tr_ui("media_labels_hint")),
        uiOutput(ns("upload_limit_hint"))
      ),
      hr(),
      h6(tr_ui("step_algorithm")),
      selectInput(ns("algorithm"), NULL, choices = NULL),
      uiOutput(ns("algorithm_info")),
      hr(),
      h6(tr_ui("step_params")),
      uiOutput(ns("params_ui")),
      actionLink(ns("reset_params"), tr_ui("reset_params"), icon = icon("rotate-left")),
      hr(),
      layout_columns(
        numericInput(ns("n_rows"), tr_ui(paste0("n_samples_", modality)), value = 4, min = 1),
        numericInput(ns("seed"), tr_ui("seed"), value = 42)
      ),
      layout_columns(
        actionButton(ns("run"), tr_ui("run"), icon = icon("play"), class = "btn-primary"),
        actionButton(ns("cancel"), tr_ui("cancel"), icon = icon("stop"), class = "btn-outline-danger")
      )
    ),

    layout_columns(col_widths = c(6, 6),
      card(full_screen = TRUE,
        card_header(textOutput(ns("input_title"), inline = TRUE)),
        navset_tab(
          nav_panel(tr_ui("tab_preview"), uiOutput(ns("input_gallery"))),
          nav_panel(tr_ui("tab_manifest"), DT::DTOutput(ns("input_table")))
        )
      ),
      card(full_screen = TRUE,
        card_header(tr_ui("execution")),
        uiOutput(ns("job_status")),
        verbatimTextOutput(ns("job_log")) |> tagAppendAttributes(class = "sb-log")
      )
    ),
    card(full_screen = TRUE,
      card_header(class = "d-flex justify-content-between align-items-center",
        textOutput(ns("output_title"), inline = TRUE),
        downloadButton(ns("download_zip"), tr_ui("download_zip"), class = "btn-sm btn-outline-primary")
      ),
      navset_tab(
        nav_panel(tr_ui("tab_preview"), uiOutput(ns("output_gallery"))),
        nav_panel(tr_ui("tab_manifest"), DT::DTOutput(ns("output_table")))
      )
    )
  )
}

media_tab_server <- function(id, modality, registry, lang, cfg_rv, setup_job,
                             runs_version, external_run = NULL) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    preview_root <- file.path(tempdir(), paste0("sb_", id, "_", gsub("[^A-Za-z0-9]", "", session$token)))
    in_preview_dir <- file.path(preview_root, "in")
    out_preview_dir <- file.path(preview_root, "out")
    dir.create(in_preview_dir, recursive = TRUE, showWarnings = FALSE)
    dir.create(out_preview_dir, recursive = TRUE, showWarnings = FALSE)

    in_prefix <- paste0("sb_", id, "_in_", substr(gsub("[^A-Za-z0-9]", "", session$token), 1, 10))
    out_prefix <- paste0("sb_", id, "_out_", substr(gsub("[^A-Za-z0-9]", "", session$token), 1, 10))
    shiny::addResourcePath(in_prefix, in_preview_dir)
    shiny::addResourcePath(out_prefix, out_preview_dir)

    session$onSessionEnded(function() unlink(preview_root, recursive = TRUE))

    preview_counters <- new.env(parent = emptyenv())
    preview_counters$in_v <- 0L
    preview_counters$out_v <- 0L
    job <- reactiveVal(NULL)
    job_state <- reactiveVal(NULL)
    result <- reactiveVal(NULL)
    params_version <- reactiveVal(0L)

    dt_options <- function(...) c(list(...), list(language = dt_language(lang())))

    encode_rel_url <- function(rel) {
      parts <- strsplit(gsub("\\\\", "/", rel), "/", fixed = TRUE)[[1]]
      paste(vapply(parts, function(p) utils::URLencode(p, reserved = TRUE), character(1)), collapse = "/")
    }

    sync_preview_dir <- function(src_dir, files, preview_base, key) {
      v <- preview_counters[[key]] + 1L
      old_dir <- file.path(preview_base, paste0("v", v - 1L))
      if (dir.exists(old_dir)) unlink(old_dir, recursive = TRUE)
      dst_dir <- file.path(preview_base, paste0("v", v))
      dir.create(dst_dir, recursive = TRUE, showWarnings = FALSE)
      copy_media_files(files, src_dir, dst_dir)
      preview_counters[[key]] <- v
      v
    }

    render_media_gallery <- function(df, prefix, v, empty_key) {
      l <- lang()
      if (is.null(df) || !nrow(df) || !"file" %in% names(df)) {
        return(div(class = "p-3 text-muted small", tr(empty_key, l)))
      }
      max_show <- 24L
      total <- nrow(df)
      sub_df <- utils::head(df, max_show)

      items <- lapply(seq_len(nrow(sub_df)), function(i) {
        rel <- as.character(sub_df$file[i])
        src <- sprintf("%s/v%d/%s", prefix, v, encode_rel_url(rel))
        lbl <- if ("label" %in% names(sub_df) && !is.na(sub_df$label[i]) && nzchar(sub_df$label[i])) {
          as.character(sub_df$label[i])
        } else NULL
        cap <- if ("caption" %in% names(sub_df) && !is.na(sub_df$caption[i]) && nzchar(sub_df$caption[i])) {
          as.character(sub_df$caption[i])
        } else NULL

        if (is_ext_in(rel, MEDIA_EXTS$image)) {
          div(class = "col",
            div(class = "card h-100 shadow-sm",
              tags$a(href = src, target = "_blank",
                tags$img(src = src, class = "card-img-top sb-thumb", alt = basename(rel))
              ),
              div(class = "card-body p-2",
                div(class = "small text-truncate", title = rel, basename(rel)),
                if (!is.null(lbl)) span(class = "badge text-bg-light border mt-1", lbl)
              )
            )
          )
        } else if (is_ext_in(rel, MEDIA_EXTS$audio)) {
          div(class = "border rounded p-2 mb-2 bg-light-subtle",
            div(class = "d-flex justify-content-between align-items-center mb-1 gap-2",
              span(class = "small fw-medium text-truncate", title = rel, rel),
              if (!is.null(lbl)) span(class = "badge text-bg-secondary", lbl)
            ),
            if (!is.null(cap)) div(class = "text-muted small mb-1", cap),
            tags$audio(controls = NA, preload = "metadata", src = src, style = "width: 100%; height: 34px;")
          )
        } else {
          div(class = "border rounded p-2 mb-2 small", rel)
        }
      })

      body <- if (any(is_ext_in(sub_df$file, MEDIA_EXTS$image)) && !any(is_ext_in(sub_df$file, MEDIA_EXTS$audio))) {
        div(class = "row row-cols-2 row-cols-sm-3 row-cols-lg-4 g-2 pt-2", items)
      } else {
        div(class = "pt-2", items)
      }

      tagList(
        if (total > max_show) div(class = "text-muted small pt-2", tr("media_showing_first", l, max_show, total)),
        body
      )
    }

    output$upload_limit_hint <- renderUI({
      l <- lang(); mb <- cfg_rv()$max_upload_mb %||% 200
      div(class = "text-muted small mt-1", tr("upload_limit_hint", l, mb))
    })

    # --- algoritmi filtrati per modalità ------------------------------------
    mod_algorithms <- reactive({
      algorithms_by_modality(registry()$algorithms, modality)
    })

    observe({
      algs <- mod_algorithms()
      choices <- if (length(algs)) algorithm_choices(algs, lang()) else character()
      sel <- isolate(input$algorithm)
      updateSelectInput(session, "algorithm", choices = choices,
                        selected = if (length(choices) && isTRUE(sel %in% choices)) sel else if (length(choices)) choices[[1]] else "")
    })

    spec <- reactive({
      algs <- mod_algorithms()
      req(length(algs) > 0, input$algorithm, algs[[input$algorithm]])
      algs[[input$algorithm]]
    })

    readiness <- reactive({
      setup_job()
      algorithm_ready(spec(), cfg_rv(), lang())
    })

    output$algorithm_info <- renderUI({
      l <- lang()
      algs <- mod_algorithms()
      if (!length(algs)) {
        return(div(class = "alert alert-info py-2 px-3 small mb-0",
          icon("circle-info"), " ", tr("media_no_alg", l, tr(paste0("mod_", modality), l), modality)
        ))
      }
      s <- spec(); r <- readiness()
      tagList(
        div(class = "alg-desc mb-2",
          span(class = "badge text-bg-secondary me-1", toupper(s$backend)),
          if (isTRUE(s$requires_labels)) span(class = "badge text-bg-info me-1", tr("requires_labels_badge", l)),
          if (!is.null(s$reference)) tags$a(href = s$reference, target = "_blank", tr("reference", l)),
          markdown(loc(s$description, l))
        ),
        if (r$ok) {
          div(class = "text-success small", icon("circle-check"), r$msg)
        } else {
          div(class = "small",
            div(class = "text-warning mb-1", icon("triangle-exclamation"), r$msg),
            if (s$backend == "python") actionButton(ns("setup_env"), tr("setup_env", l),
                                                    icon = icon("download"), class = "btn-sm btn-warning")
          )
        }
      )
    })

    output$params_ui <- renderUI({
      algs <- mod_algorithms()
      if (!length(algs)) return(tags$p(class = "text-muted small", tr_ui("no_params")))
      params_version()
      params_panel(spec(), ns = ns)
    })

    observeEvent(input$reset_params, params_version(params_version() + 1L))

    # --- preparazione ambiente Python ----------------------------------------
    observeEvent(input$setup_env, {
      l <- lang()
      if (!is.null(setup_job())) return(showNotification(tr("setup_already", l), type = "warning"))
      sj <- tryCatch(start_env_setup(spec(), cfg_rv(), lang = l),
                     error = function(e) { showNotification(conditionMessage(e), type = "error"); NULL })
      req(sj)
      sj$target <- modality
      setup_job(sj)
      showNotification(tr("setup_started", l), duration = 8)
    })

    observe({
      sj <- setup_job()
      req(sj, identical(sj$target, modality))
      invalidateLater(1000)
      if (sj$process$is_alive()) {
        job_state(list(state = "setup", log = tail_file(sj$log, 60),
                       elapsed = as.numeric(difftime(Sys.time(), sj$started, units = "secs"))))
        return()
      }
      ok <- identical(sj$process$get_exit_status(), 0L)
      l <- isolate(lang())
      showNotification(
        if (ok) tr("setup_ok_notif", l) else tr("setup_fail_notif", l),
        type = if (ok) "message" else "error", duration = NULL
      )
      job_state(list(state = if (ok) "setup_done" else "setup_failed", log = tail_file(sj$log, 60)))
      setup_job(NULL)
    })

    # --- caricamento dati reali (esempio / file multipli / zip) ---------------
    staged_data <- reactive({
      src <- input$source %||% "example"
      l <- isolate(lang())
      stage_dir <- file.path(preview_root, "staged_input")

      res <- if (src == "example") {
        create_example_media(modality, stage_dir)
      } else if (src == "files") {
        req(input$files)
        tryCatch(
          stage_uploaded_media(modality, "files", files_df = input$files,
                               csv_df = input$labels_csv, target_dir = stage_dir, lang = l),
          error = function(e) { showNotification(conditionMessage(e), type = "error"); NULL }
        )
      } else {
        req(input$zip_file)
        tryCatch(
          stage_uploaded_media(modality, "zip", zip_df = input$zip_file,
                               csv_df = input$labels_csv, target_dir = stage_dir, lang = l),
          error = function(e) { showNotification(conditionMessage(e), type = "error"); NULL }
        )
      }
      req(res)
      for (w in res$warnings) showNotification(w, type = "warning", duration = 8)
      v <- sync_preview_dir(stage_dir, res$manifest$file, in_preview_dir, "in_v")
      list(name = res$name, manifest = res$manifest, dir = stage_dir, preview_v = v)
    })

    observe({
      d <- staged_data()
      updateNumericInput(session, "n_rows", value = nrow(d$manifest))
    })

    output$input_title <- renderText({
      d <- staged_data(); l <- lang()
      n_lbl <- if ("label" %in% names(d$manifest)) length(unique(stats::na.omit(d$manifest$label))) else 0L
      tr("media_input_title", l, d$name, nrow(d$manifest), n_lbl)
    })

    output$input_gallery <- renderUI({
      d <- staged_data()
      render_media_gallery(d$manifest, in_prefix, d$preview_v, "media_no_input")
    })

    output$input_table <- DT::renderDT({
      d <- staged_data()
      DT::datatable(utils::head(d$manifest, cfg_rv()$preview_rows %||% 200), rownames = FALSE,
                    options = dt_options(pageLength = 8, scrollX = TRUE, dom = "tip"), class = "compact stripe")
    })

    # --- esecuzione -----------------------------------------------------------
    observeEvent(input$run, {
      l <- lang()
      algs <- mod_algorithms()
      if (!length(algs)) return(showNotification(tr("media_no_alg_run", l), type = "warning"))
      if (!is.null(job())) return(showNotification(tr("job_busy", l), type = "warning"))

      s <- spec()
      r <- readiness()
      if (!r$ok) return(showNotification(r$msg, type = "error", duration = 10))
      p <- collect_params(s, input, l)
      if (length(p$errors)) {
        return(showNotification(
          HTML(paste(c(paste0("<b>", tr("invalid_params", l), "</b>"), htmltools::htmlEscape(p$errors)), collapse = "<br>")),
          type = "error", duration = 10))
      }
      n <- input$n_rows
      if (is.null(n) || is.na(n) || n < 1) return(showNotification(tr("invalid_n_samples", l), type = "error"))

      d <- staged_data()
      if (isTRUE(s$requires_labels) && (!"label" %in% names(d$manifest) || all(is.na(d$manifest$label)))) {
        showNotification(tr("media_labels_recommended", l), type = "warning", duration = 6)
      }

      j <- tryCatch(
        start_job(s, d$manifest, p$values, n, input$seed, cfg_rv(),
                  dataset_name = d$name, lang = l, input_dir = d$dir),
        error = function(e) { showNotification(conditionMessage(e), type = "error"); NULL }
      )
      req(j)
      job(j)
      job_state(list(state = "running", log = "", elapsed = 0))
    })

    observeEvent(input$cancel, {
      j <- job(); req(j)
      cancel_job(j, lang())
      job(NULL)
      job_state(list(state = "cancelled", log = tail_file(file.path(j$run_dir, "log.txt"))))
      runs_version(runs_version() + 1L)
    })

    observe({
      j <- job(); req(j)
      invalidateLater(700)
      l <- isolate(lang())
      st <- poll_job(j, cfg_rv(), l)
      job_state(st)
      if (st$state != "running") {
        job(NULL)
        runs_version(isolate(runs_version()) + 1L)
        if (st$state == "done") {
          v <- sync_preview_dir(st$output_dir, st$synthetic$file, out_preview_dir, "out_v")
          result(list(real = j$real, synthetic = st$synthetic, run_dir = j$run_dir,
                      output_dir = st$output_dir, spec = j$spec, preview_v = v))
          showNotification(tr("done_media_notif", l, nrow(st$synthetic), st$elapsed), type = "message")
        } else {
          showNotification(st$error, type = "error", duration = NULL)
        }
      }
    })

    # Caricamento run dallo Storico
    if (!is.null(external_run)) {
      observeEvent(external_run(), {
        lr <- external_run(); req(lr, identical(lr$modality, modality))
        s <- registry()$algorithms[[lr$job$algorithm]] %||% list(name = lr$job$algorithm_name %||% lr$job$algorithm)
        v <- sync_preview_dir(lr$output_dir, lr$synthetic$file, out_preview_dir, "out_v")
        result(list(real = lr$real, synthetic = lr$synthetic, run_dir = lr$run_dir,
                    output_dir = lr$output_dir, spec = s, preview_v = v))
        job_state(list(state = "loaded", log = tail_file(file.path(lr$run_dir, "log.txt"), 60)))
      }, ignoreInit = TRUE)
    }

    output$job_status <- renderUI({
      st <- job_state(); l <- lang()
      if (is.null(st)) return(p(class = "text-muted", tr("no_runs_yet", l)))
      switch(st$state,
        running = {
          pr <- st$progress
          tagList(
            p(icon("spinner", class = "fa-spin"), tr("running_for", l, st$elapsed),
              if (!is.null(pr$message)) span(class = "text-muted", " · ", pr$message)),
            if (!is.null(pr$fraction)) div(class = "progress mb-2",
              div(class = "progress-bar", style = sprintf("width:%.0f%%", 100 * pr$fraction)))
          )
        },
        setup = p(icon("spinner", class = "fa-spin"), tr("setup_running", l, st$elapsed)),
        setup_done = p(class = "text-success", icon("circle-check"), tr("setup_done", l)),
        setup_failed = p(class = "text-danger", icon("circle-xmark"), tr("setup_failed", l)),
        done = p(class = "text-success", icon("circle-check"), tr("completed_in", l, st$elapsed)),
        loaded = p(class = "text-info", icon("folder-open"), tr("loaded_from_history", l)),
        cancelled = p(class = "text-muted", icon("ban"), tr("cancelled", l)),
        p(class = "text-danger", icon("circle-xmark"), " ", st$error)
      )
    })

    output$job_log <- renderText(job_state()$log %||% "")

    output$output_title <- renderText({
      r <- result(); l <- lang()
      if (is.null(r)) tr("media_output_title", l) else
        tr("media_output_title_full", l, loc(r$spec$name, l), nrow(r$synthetic), basename(r$run_dir))
    })

    output$output_gallery <- renderUI({
      r <- result()
      if (is.null(r)) return(div(class = "p-3 text-muted small", tr("media_no_output", lang())))
      render_media_gallery(r$synthetic, out_prefix, r$preview_v, "media_no_output")
    })

    output$output_table <- DT::renderDT({
      r <- result(); req(r)
      DT::datatable(utils::head(r$synthetic, cfg_rv()$preview_rows %||% 200), rownames = FALSE,
                    options = dt_options(pageLength = 8, scrollX = TRUE, dom = "tip"), class = "compact stripe")
    })

    output$download_zip <- downloadHandler(
      filename = function() paste0(tr("download_prefix", lang()), basename(result()$run_dir %||% modality), ".zip"),
      content = function(file) {
        req(result())
        create_output_zip(result()$run_dir, file)
      }
    )
  })
}
