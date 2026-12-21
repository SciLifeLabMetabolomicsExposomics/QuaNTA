# ------------------------------------------------------------------------------------------- #
# Shiny modules to run an Rscript in a child process and display its output
#
# On every click:
#   1. the current Shiny inputs are written to a private per-session params file
#   2. the script is started as a child process whose environment variable
#      `QUANTA_PARAMS_FILE` points to that file (read by `msdial$get_user_input()`)
# The Shiny process is never blocked, so other users' sessions stay responsive.
# ------------------------------------------------------------------------------------------- #

#' A Shiny UI module to run a script and display the output
#'
#' @param uiId A string that identifies the UI module.
#' @param label A string that specifies the label for the action button.
#' @export
runScriptUI <- function(uiId, label, download=FALSE) {
  ns <- shiny::NS(uiId)
  shiny::tagList(
    shiny::actionButton(ns("run_button"), label),
    # The export (`download`): a progress bar instead of the log (errors as a notification:
    # `notify` of `.runScriptCore()`)
    if (download) shiny::div(style = "margin-top: 8px;", run_progress_ui(ns("progress_bar"))) else
      shiny::verbatimTextOutput(ns("script_output"), placeholder = TRUE),
    shiny::br(),
    # Greyed out until tables have been generated (`runScriptServer2()`)
    if(download){
      shinyjs::disabled(shiny::downloadButton(ns("download_tables"), "Download tables (.zip)"))
    }
  )
}

#' The progress bar of a script, above its log: hidden until the first run, then updated by the
#' module (`quanta_runbar` messages, www/quanta_ui.js)
#'
#' @param id The ID of the bar: `ns("progress_bar")` of the module
#' @export
run_progress_ui <- function(id) {
  shiny::div(
    id = id, class = "q-runbar", style = "display: none;",
    shiny::div(class = "q-runbar-fill", style = "width: 0%;"),
    shiny::span(class = "q-runbar-text"),
    # The same text in white, shown only over the filled part (www/quanta_ui.js)
    shiny::span(class = "q-runbar-text q-runbar-text-on")
  )
}

# Shared implementation --------------------------------------------------------------------

#' Whether a step of the session is running (reading, processing, export or a report), as one
#' `reactiveVal` shared by all modules of the session: the steps read and write the same files,
#' so only one runs at a time
#'
#' @param session A (module) Shiny session
#' @export
session_busy <- function(session) {
  if (is.null(session$userData$quanta_busy)) session$userData$quanta_busy <- shiny::reactiveVal(FALSE)
  session$userData$quanta_busy
}

.runScriptCore <- function(serverId, script_path, what, param_ids, data_info, ws, extra_args,
                           clear = NULL, trigger = NULL, notify = FALSE) {
  shiny::moduleServer(serverId, function(input, output, session) {
    busy <- session_busy(session)
    # `notify`: no log in the UI (the export): its messages and errors as notifications
    say <- function(msg, type = "warning") {
      if (notify) shiny::showNotification(msg, type = type, duration = if (type == "error") NULL else 8)
    }
    recent <- character()   # The last lines of the script, for the error notification
    output_txt <- shiny::reactiveVal("")
    proc <- shiny::reactiveVal(NULL)
    done_at <- shiny::reactiveVal(NULL)   # Set every time a run has finished
    started_at <- shiny::reactiveVal(NULL)   # To report the elapsed time
    # The progress bar above the log: how far the script has come (its "@@progress <0-100>" lines,
    # taken out of the log) and its state (NULL: no bar; "running", "done" or "failed")
    progress <- shiny::reactiveVal(0)
    run_state <- shiny::reactiveVal(NULL)
    # Log time in front of each non-empty line (in the time zone of the user's browser)
    stamp <- function(lines) ifelse(nzchar(trimws(lines)), paste0(format_client_time(session, "[%H:%M:%S]  "), lines), "")

    # "Clear log" (a reactive from the app, e.g. a button); a running job keeps logging
    if (!is.null(clear)) shiny::observeEvent(clear(), {
      output_txt("")
      if (!busy()) run_state(NULL)
    }, ignoreInit = TRUE)

    # The run starts on the button, or on `trigger()` (e.g. after a confirmation popup)
    shiny::observeEvent(if (is.null(trigger)) input[["run_button"]] else trigger(), {
      if (busy()) {
        output_txt(paste0(output_txt(), "\nAnother step (reading, processing, export or a report) is running. ",
                          "Please wait until it finishes.\n"))
        say("Another step (reading, processing, export or a report) is running. Please wait until it finishes.")
        return()
      }
      recent <<- character()
      tryCatch({
        # 1. Hand the current inputs over to the script
        params_file <- write_session_params(shiny::reactiveValuesToList(data_info), ws)

        # 2. Script arguments from this module's inputs (+ optional extra ones)
        script <- normalizePath(script_path, mustWork = TRUE)
        args <- script
        for (param_id in param_ids) {
          v <- input[[param_id]]
          if (!is.null(v)) args <- c(args, paste0("--", param_id, "=", v))
        }
        if (!is.null(extra_args)) args <- c(args, extra_args())

        # 3. Child process with its own environment
        env <- c(unlist(as.list(Sys.getenv())),
                 QUANTA_PARAMS_FILE = params_file,
                 R_BOX_PATH = find_box_root(),
                 QUANTA_PROGRESS = "1")   # The scripts print their progress for the bar
        env <- env[!duplicated(names(env), fromLast = TRUE)]
        p <- processx::process$new(
          command = "Rscript",
          args = args,
          stdout = "|",
          stderr = "|",
          poll_connection = TRUE,
          wd = "..",          # Every script is written to be executed at the project root
          env = env
        )
        proc(p)
        busy(TRUE)
        progress(0)
        run_state("running")
        started_at(Sys.time())
        output_txt(paste0(stamp(paste(what, "is running ...")), "\n"))
      }, error = function(e) {
        output_txt(paste0(stamp(paste("Error running script:", conditionMessage(e))), "\n"))
        say(paste(what, "could not start:", conditionMessage(e)), type = "error")
        proc(NULL)
      })
    })

    # Poll the child process only while one is running
    shiny::observe({
      p <- proc()
      shiny::req(p)
      shiny::invalidateLater(1000, session)
      alive <- p$is_alive()
      if (alive) {
        out <- p$read_output_lines()
        err <- p$read_error_lines()
      } else {
        out <- p$read_all_output_lines()
        err <- p$read_all_error_lines()
      }
      shiny::isolate({
        # New lines with the time they were received
        lines <- c(out, err)
        # The progress lines: to the bar, not to the log
        is_prog <- grepl("^@@progress\\s+[0-9]+", lines)
        if (any(is_prog)) {
          progress(min(100, as.numeric(sub("^@@progress\\s+([0-9]+).*$", "\\1", utils::tail(lines[is_prog], 1)))))
          lines <- lines[!is_prog]
        }
        recent <<- utils::tail(c(recent, lines[nzchar(trimws(lines))]), 20)
        if (!alive) {
          status <- p$get_exit_status()
          if (identical(status, 0L)) { progress(100); run_state("done") } else {
            run_state("failed")
            # The last messages of the script (its error)
            say(shiny::tagList(shiny::strong(paste(what, "failed:")),
                               shiny::tags$pre(style = "white-space: pre-wrap; margin: 4px 0 0;",
                                               paste(utils::tail(recent, 6), collapse = "\n"))),
                type = "error")
          }
          lines <- c(lines,
                     if (identical(status, 0L)) "Finished." else
                       paste0("Script ended with exit status ", status, ". See the messages above."),
                     paste("Elapsed time:", format_elapsed(started_at())))
          proc(NULL)
          busy(FALSE)
          done_at(structure(Sys.time(), ok = identical(status, 0L)))   # `ok`: the script succeeded
        }
        if (length(lines) > 0) output_txt(add_log_lines(output_txt(), stamp(lines), lines))
      })
    })

    # Do not leave orphan processes behind when the user closes the browser tab
    session$onSessionEnded(function() {
      p <- shiny::isolate(proc())
      if (!is.null(p) && p$is_alive()) p$kill()
    })

    output[["script_output"]] <- shiny::renderText(output_txt())
    # The bar (above the log in the UI of reading and processing: `run_progress_ui()`), drawn once
    # and updated in the browser (www/quanta_ui.js), so that it slides instead of being redrawn
    shiny::observe({
      session$sendCustomMessage("quanta_runbar", list(
        id = session$ns("progress_bar"), percent = progress(),
        state = if (is.null(run_state())) "" else run_state()
      ))
    })

    done_at
  })
}

#' A time formatted in the time zone of the user's browser
#'
#' The page sends its time zone (`input$quanta_tz`, e.g. "Europe/Stockholm") when it connects
#' (script in the page head, app.R), so that users anywhere see their own time, not the server's
#' (on SciLifeLab Serve, the zone of the container). The server's zone until then, or for an
#' unknown zone.
#'
#' @param session A (module) Shiny session
#' @param fmt A format for [format.POSIXct()]
#' @param time A `POSIXct` time
#' @export
format_client_time <- function(session, fmt, time = Sys.time()) {
  tz <- tryCatch(shiny::isolate(session$rootScope()$input$quanta_tz), error = function(e) NULL)
  if (is.null(.known_tz$names)) .known_tz$names <- OlsonNames()
  if (!is.character(tz) || length(tz) != 1 || !tz %in% .known_tz$names) tz <- ""
  format(time, fmt, tz = tz)
}
.known_tz <- new.env()

#' Add lines to a log text. A progress bar line ("[####------]  40%", e.g. of process.R) replaces
#' the progress bar line just before it, so that the bar advances in place.
#'
#' @param txt The log so far (lines ending with "\n")
#' @param stamped The new lines as shown (e.g. with the time)
#' @param lines The new lines as printed (to recognise the progress bars)
#' @export
add_log_lines <- function(txt, stamped, lines) {
  is_bar <- function(x) grepl("^\\s*\\[[#-]+\\]\\s+[0-9]+%\\s*$", x)
  last_is_bar <- grepl("\\[[#-]+\\]\\s+[0-9]+%\\s*\n$", txt)
  for (i in seq_along(lines)) {
    if (is_bar(lines[i]) && last_is_bar) {
      txt <- sub("[^\n]*\n$", paste0(stamped[i], "\n"), txt)   # Replace the previous bar
    } else {
      txt <- paste0(txt, stamped[i], "\n")
    }
    last_is_bar <- is_bar(lines[i])
  }
  txt
}

#' Time elapsed since `start`, e.g. "2 min 35 s"
#'
#' @param start A `POSIXct` time
#' @export
format_elapsed <- function(start) {
  if (is.null(start)) return("unknown")
  secs <- round(as.numeric(difftime(Sys.time(), start, units = "secs")))
  if (secs < 60) return(paste(secs, "s"))
  h <- secs %/% 3600
  m <- (secs %% 3600) %/% 60
  s <- secs %% 60
  if (h > 0) paste(h, "h", m, "min", s, "s") else paste(m, "min", s, "s")
}

#' Locate the folder that contains `projlib/msdial.R` (and `SumExp`), whatever it is called
#' (`code/`, `app/`, ...). Passed to the child processes as an absolute path so it does not
#' depend on their working directory.
#' @export
find_box_root <- function() {
  cands <- c(".", "..", "code", "../code", "app", "../app")
  hit <- cands[file.exists(file.path(cands, "projlib", "msdial.R"))]
  if (length(hit) == 0) {
    stop("Could not find `projlib/msdial.R` in any of: ", paste(cands, collapse = ", "),
         " (relative to ", getwd(), ").", call. = FALSE)
  }
  normalizePath(hit[1], winslash = "/", mustWork = TRUE)
}

#' A Shiny server module to run a script and display the output
#'
#' @param serverId A string that identifies the server module.
#' @param script_path Path to the script to be run (relative to the app directory).
#' @param what Context / purpose of the script, used in messages.
#' @param param_ids IDs of this module's inputs passed to the script as `--id=value`.
#' @param data_info The `reactiveValues` returned by [msdialInfoServer()].
#' @param ws The session workspace from [create_session_workspace()].
#' @param clear Optional reactive (e.g. a "Clear log" button); its changes empty the log.
#' @param trigger Optional reactive that starts the run instead of the module's "run_button"
#'   (ignore its initial value: `NULL` or 0).
#'
#' @returns A reactive that changes every time a run has finished (use it to invalidate
#'   downstream reactives that load the results).
#' @export
runScriptServer <- function(serverId, script_path, what, param_ids = NULL, data_info, ws,
                            clear = NULL, trigger = NULL) {
  .runScriptCore(serverId, script_path, what, param_ids, data_info, ws, extra_args = NULL,
                 clear = clear, trigger = trigger)
}

#' Same as [runScriptServer()] for the export script, with the normalization methods, the layout
#' of the tables and a zip download
#'
#' @inheritParams runScriptServer
#' @param norm_methods A reactive with the matrix IDs of the normalization methods to export
#'   (e.g. `c("loess_norm", "raw")`)
#' @param layout_args A reactive with the script arguments of the injections and their order
#'   (`--keep_qc=...`, `--column_order=...`, ...; see scripts/export_data.R)
#' @export
runScriptServer2 <- function(serverId, script_path, what, param_ids = NULL, data_info, ws,
                             norm_methods, layout_args) {
  exported <- NULL   # The methods of the latest export (in the zip file name)
  # The tables of the latest export (also their CSV copies):
  # "(base name).(method).(norm|norm_blk|conc|history)(.(sheet)).(xlsx|csv)"
  pattern <- "\\.(norm|norm_blk|conc|history)(\\.[^.]+)?\\.(xlsx|csv)$"
  generated <- shiny::reactiveVal(FALSE)   # Tables to download: the download button is enabled
  extra_args <- function() {
    m <- shiny::isolate(norm_methods())
    exported <<- m
    generated(FALSE)   # The earlier tables are deleted below
    # A new export replaces the earlier one (also its methods and options): the session's
    # private tables folder is emptied first, so that the zip has the latest tables only
    unlink(list.files(ws$tables, full.names = TRUE), recursive = TRUE)
    c(paste0("--norm_method=", paste(m, collapse = ",")), shiny::isolate(layout_args()), serve_export_args())
  }
  done_at <- .runScriptCore(serverId, script_path, what, param_ids, data_info, ws, extra_args, notify = TRUE)

  # Second module server with the same ID: the outputs share the namespace of the UI
  shiny::moduleServer(serverId, function(input, output, session) {
    shiny::observeEvent(done_at(), {
      generated(isTRUE(attr(done_at(), "ok")) && length(list.files(ws$tables, pattern = pattern)) > 0)
    })
    shiny::observe(shinyjs::toggleState("download_tables", condition = generated()))
    output$download_tables <- shiny::downloadHandler(
      filename = function() {
        paste0("QuaNTA_tables_", paste(sub("_norm$", "", exported), collapse = "_"), "_",
               format_client_time(session, "%Y%m%d_%H%M%S"), ".zip")
      },
      content = function(file) {
        files <- list.files(ws$tables, pattern = pattern, full.names = TRUE)
        if (length(files) == 0) stop("No exported tables yet. Run the export first.")
        ext <- tolower(tools::file_ext(files))
        if (length(unique(ext)) < 2) {
          zip::zip(zipfile = file, files = files, mode = "cherry-pick")
          return(invisible())
        }
        # Both formats: a folder "xlsx" and a folder "csv" in the zip file (the files linked into
        # a staging folder of the session, copied where links are not possible)
        stage <- file.path(ws$base, "zip_staging")
        unlink(stage, recursive = TRUE)
        on.exit(unlink(stage, recursive = TRUE), add = TRUE)
        for (e in unique(ext)) {
          dir.create(file.path(stage, e), recursive = TRUE)
          for (f in files[ext == e]) {
            dest <- file.path(stage, e, basename(f))
            if (!isTRUE(suppressWarnings(file.link(f, dest)))) file.copy(f, dest)
          }
        }
        zip::zip(zipfile = file, files = sort(unique(ext)), root = stage, mode = "mirror")
      }
    )
  })
  done_at
}
