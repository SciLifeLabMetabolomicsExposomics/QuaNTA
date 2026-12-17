# ------------------------------------------------------------------------------------------- #
# A Shiny module to collect the user's project / MS-DIAL information
#   - values are typed into inputs (or pre-filled from an uploaded parameter file)
#   - the MS-DIAL file is uploaded (not browsed on the server)
#   - directories are per-session and not chosen by the user
# ------------------------------------------------------------------------------------------- #

.hr <- function() shiny::tags$hr(class = "q-divider")

# "Read data file" and "Process data" greyed out in the browser as soon as a data file is chosen:
# the server learns of the new file only when its upload has finished, and until then the steps
# would run on the earlier file, which the finished upload then deletes. They are enabled again by
# app.R ("Step buttons are disabled ...") when the upload has arrived. A file stopped by the Serve
# upload limit (R/uploadLimit.R) never reaches this listener (it stops the event first).
.disable_steps_while_uploading <- function(input_ids) {
  shiny::tags$script(shiny::HTML(sprintf("
    document.addEventListener('change', function(e) {
      var el = e.target;
      if (!el || %s.indexOf(el.id) < 0 || !el.files || el.files.length === 0) return;
      ['read_msdial-run_button', 'proc-run_button'].forEach(function(id) {
        var b = document.getElementById(id);
        if (b) b.disabled = true;
      });
    });
  ", jsonlite::toJSON(input_ids))))
}

# The file types of the tables of other tools (projlib/generic.R)
.table_accept <- c(".csv", ".tsv", ".txt", ".xlsx", ".zip", ".gz")

# A file upload with a small link under the field that downloads an empty template of the file
# (www/templates/: the required columns and one made-up row)
.with_template <- function(file_input, file, what) {
  link <- shiny::tags$a(
    class = "q-template-link", href = paste0("templates/", file), download = file,
    title = paste0("Download a template of ", what, ": the required columns and one made-up row"),
    `aria-label` = paste("Download a template of", what), shiny::icon("file-arrow-down"), "Download a template"
  )
  htmltools::tagQuery(file_input)$find(".input-group")$after(link)$allTags()
}

#' MS-DIAL User Information UI for Shiny
#'
#' @param uiId The ID of the UI module. It should match the ID of [msdialInfoServer()].
#' @returns A Shiny UI module
#' @export
msdialInfoUI <- function(uiId) {
  ns <- shiny::NS(uiId)
  shiny::tagList(
    shiny::strong("Load a saved parameters file (optional)"),
    shiny::fileInput(
      ns("load_params"),
      label = NULL,
      buttonLabel = "Load parameters",
      placeholder = "No file loaded",
      accept = c(".yml", ".yaml"),
      width = "100%"
    ),
    .hr(),
    shiny::textInput(ns("project_title"), "Project title", value = "", width = "100%"),
    shiny::textInput(ns("user"), "User", value = "", width = "100%"),
    shiny::textInput(ns("university"), "University", value = "", width = "100%"),
    shiny::textAreaInput(ns("free_text"), "Comments (used for reports)",
                         value = "", width = "100%"),
    .hr(),
    shiny::textInput(ns("concentration_unit"), "Concentration unit", value = "", width = "100%"),
    # The data: the MS-DIAL export, or two tables (features and injections) of other tools
    shiny::div(
      style = "display: flex; align-items: baseline; gap: 1.5em; flex-wrap: wrap;",
      shiny::strong("Data file"),
      shiny::radioButtons(ns("input_format"), NULL, choices = c("MS-DIAL" = "msdial", "Other tools" = "generic"),
                          selected = "msdial", inline = TRUE)
    ),
    shiny::uiOutput(ns("upload_hint")),   # Mentions the upload limit only on SciLifeLab Serve
    shiny::conditionalPanel(
      "input.input_format == 'msdial'", ns = ns,
      .with_template(shiny::fileInput(
        ns("input_file_upload"),
        label = NULL,
        buttonLabel = "Browse",
        placeholder = "No file selected",
        # Only the file dialog's filter; the server checks the type too (`upload_type_problem()`)
        accept = c(".txt", ".csv", ".xlsx", ".gz", ".zip"),
        width = "100%"
      ), "QuaNTA_template_MS-DIAL.txt", "an MS-DIAL alignment export (tab-delimited)")
    ),
    shiny::conditionalPanel(
      "input.input_format == 'generic'", ns = ns,
      .with_template(shiny::fileInput(ns("feature_table_upload"), label = "Feature table", buttonLabel = "Browse",
                                      placeholder = "No file selected", accept = .table_accept, width = "100%"),
                     "QuaNTA_template_feature_table.csv", "the feature table"),
      .with_template(shiny::fileInput(ns("injection_table_upload"), label = "Injection table", buttonLabel = "Browse",
                                      placeholder = "No file selected", accept = .table_accept, width = "100%"),
                     "QuaNTA_template_injection_table.csv", "the injection table")
    ),
    .disable_steps_while_uploading(ns(c("input_file_upload", "feature_table_upload", "injection_table_upload"))),
    shiny::verbatimTextOutput(ns("input_file_out"), placeholder = TRUE)
    # The download of the parameters is at the end of the processing settings (app.R):
    # msdialInfoDownloadUI()
  )
}

#' Button to download the parameters and processing settings (a `.yml` file that "Load parameters
#' file" reads), for placement outside the module's UI
#'
#' @inheritParams msdialInfoUI
#' @param where "settings" (the processing settings, page 2) or "export" (the export box, page 5):
#'   the same file, one button in each place
#' @export
msdialInfoDownloadUI <- function(uiId, label = "Download parameters and processing settings (.yml)",
                                 class = NULL, where = c("settings", "export")) {
  where <- match.arg(where)
  id <- if (where == "settings") "download_params" else "download_params_export"
  shiny::downloadButton(shiny::NS(uiId)(id), label, class = class)
}

#' MS-DIAL User Information Server for Shiny
#'
#' @param serverId The ID of the server module. It should match the UI ID.
#' @param ws The session workspace from [create_session_workspace()].
#' @param processing_params A reactive returning the current processing options as a list. Only
#'   used to include them in the downloaded parameter file.
#'
#' @returns A `reactiveValues` object with the parameters (`project_title`, `user`, `university`,
#'   `free_text`, `input_file`, `concentration_unit`, `intermediate_dir`, `table_dir`,
#'   `report_dir`). `data_info$loaded_processing` is set when an uploaded parameter file contains
#'   a `processing:` section; `data_info$previous_dataset` is the name of the dataset saved in it
#'   (`""` if none).
#' @param remove_results `NULL`, or a function called when a parameters file is loaded or a new
#'   data file is uploaded, to remove the earlier results (they no longer match)
#' @param export_params A reactive returning the export options as a list (the `export:` section
#'   of the file; their defaults until the user changes them). `data_info$loaded_export` is set
#'   when a loaded parameters file has an `export:` section.
#' @export
msdialInfoServer <- function(serverId, ws, processing_params = shiny::reactive(list()),
                             remove_results = NULL, export_params = shiny::reactive(NULL)) {
  shiny::moduleServer(serverId, function(input, output, session) {
    # A running step (reading, processing, export, report) would write its old results after they
    # were removed, so loading parameters or a new data file waits until it has finished
    refuse_if_busy <- function(what) {
      if (!session_busy(session)()) return(FALSE)
      shiny::showNotification(paste0("Wait until the running step has finished before ", what, "."),
                              type = "warning")
      TRUE
    }
    init <- lapply(rlang::set_names(.user_param_ids), function(x) "")
    init$intermediate_dir <- ws$intermediate
    init$table_dir <- ws$tables
    init$report_dir <- ws$report
    data_info <- do.call(shiny::reactiveValues, init)

    # Text inputs -> data_info
    for (id in c(.text_param_ids, .textarea_param_ids)) {
      local({
        id <- id
        shiny::observeEvent(input[[id]], {
          data_info[[id]] <- input[[id]]
        }, ignoreNULL = FALSE)
      })
    }

    # MS-DIAL file upload: keep the original file name (used to name reports and tables).
    # A tab-delimited text file is used as it is. Others are made ready for reading in a background
    # process (scripts/prepare_input.R, projlib/input_file.R): .gz / .zip unpacked, an .xlsx sheet
    # converted to text (the user chooses the sheet when there are several), text separated by
    # semicolons or commas, in UTF-16 or with decimal commas rewritten as tab-delimited text.
    box::use(input_file = projlib/input_file, generic = projlib/generic)

    # The data format ("MS-DIAL" or "Other tools"): each keeps its uploads, and `data_info` holds
    # those of the chosen one. `input_file` is the file read: the MS-DIAL file, or for the tables of
    # other tools the MS-DIAL file that "Read" makes of them (scripts/read-msdial.R); the tables
    # are `feature_table` and `injection_table` ("" with MS-DIAL)
    uploads <- list(msdial = list(path = "", name = ""), features = NULL, injections = NULL)
    use_format <- function() shiny::isolate({
      tables <- identical(input$input_format, "generic")
      f <- uploads$features
      i <- uploads$injections
      ready <- tables && !is.null(f) && !is.null(i)
      data_info$feature_table <- if (ready) f$path else ""
      data_info$injection_table <- if (ready) i$path else ""
      data_info$feature_table_name <- if (ready) f$name else ""
      data_info$injection_table_name <- if (ready) i$name else ""
      if (tables) {
        data_info$input_file <- if (ready) {
          file.path(dirname(dirname(f$path)), paste0(tools::file_path_sans_ext(basename(f$path), compression = TRUE), ".txt"))
        } else ""
        data_info$input_file_name <- if (is.null(f) && is.null(i)) "" else
          paste(f$name %||% "(no feature table)", "+", i$name %||% "(no injection table)")
      } else {
        data_info$input_file <- uploads$msdial$path
        data_info$input_file_name <- uploads$msdial$name
      }
    })
    set_msdial <- function(path, name) {
      uploads$msdial <<- list(path = path, name = name)
      use_format()
    }
    shiny::observeEvent(input$input_format, use_format(), ignoreInit = TRUE)

    # Tables of other tools: copied as they are (read and checked by "Read")
    for (what in c("features", "injections")) local({
      what <- what
      id <- if (what == "features") "feature_table_upload" else "injection_table_upload"
      shiny::observeEvent(input[[id]], {
        up <- input[[id]]
        if (refuse_if_busy("uploading a new data file")) return()
        problem <- generic$type_problem(up$name)
        if (!is.null(problem)) {
          shiny::showModal(shiny::modalDialog(
            title = "This file cannot be used", shiny::p(problem),
            shiny::p(paste0("Upload ", generic$accepted_types_text, ".")), easyClose = TRUE
          ))
          return()
        }
        dir <- file.path(ws$base, "generic_input", what)
        unlink(dir, recursive = TRUE)
        dir.create(dir, recursive = TRUE)
        dest <- file.path(dir, gsub("[^A-Za-z0-9._-]", "_", basename(up$name)))
        file.copy(up$datapath, dest, overwrite = TRUE)
        if (!is.null(remove_results)) remove_results()   # A new table makes all earlier results stale
        uploads[[what]] <<- list(path = normalizePath(dest, winslash = "/"), name = up$name)
        use_format()
        if (what == "features") warn_if_large_upload(dest, session)
      }, priority = 100)
    })

    n_uploads <- 0   # A preparation that ends after a newer upload is ignored
    pending_sheet <- shiny::reactiveVal(NULL)   # An .xlsx file waiting for the choice of its sheet
    file_problem_modal <- function(title, ...) {
      shiny::showModal(shiny::modalDialog(
        title = title, ...,
        shiny::p(paste0("Upload ", input_file$accepted_types_text, ". A parameters file (.yml) is loaded ",
                        "with \"Load parameters\" above.")),
        easyClose = TRUE
      ))
    }
    prepare_upload <- function(src, name, sheet, this_upload, out_dir, label, remove_src = FALSE) {
      set_msdial("", paste(label, "(preparing ...)"))   # Not usable until ready ("Read" stays disabled)
      result_file <- file.path(ws$base, paste0("prepare_result_", this_upload, ".rds"))
      unlink(result_file)
      job <- list(src = src, name = name, out_dir = out_dir, sheet = sheet, result_file = result_file)
      run_bg_rscript(
        session, ws, "scripts/prepare_input.R", job,
        progress_message = paste("Preparing", label),
        on_done = function(ok, log) {
          res <- if (ok && file.exists(result_file)) readRDS(result_file)
          unlink(result_file)
          # Another file was uploaded meanwhile: that one is the data file
          if (this_upload != n_uploads) {
            unlink(out_dir, recursive = TRUE)
            return()
          }
          if (is.null(res)) {
            set_msdial("", paste(label, "(could not be used)"))
            file_problem_modal("The file could not be used", shiny::p(bg_error_message(log)))
            return()
          }
          if (!is.null(res$sheets)) {
            pending_sheet(list(path = res$path, name = res$name, upload = this_upload, out_dir = out_dir,
                               label = label))
            set_msdial("", paste(label, "(choose a sheet)"))
            shiny::showModal(shiny::modalDialog(
              title = "Which sheet has the data?",
              shiny::p(sprintf("The workbook %s has %d sheets. Choose the sheet with the MS-DIAL data to analyse.",
                               res$name, length(res$sheets))),
              shiny::selectInput(session$ns("xlsx_sheet"), "Sheet", choices = res$sheets, width = "100%"),
              easyClose = FALSE,
              footer = shiny::tagList(
                shiny::modalButton("Cancel"),
                shiny::actionButton(session$ns("xlsx_sheet_ok"), "Use this sheet", class = "btn-primary")
              )
            ))
            return()
          }
          if (remove_src && !identical(normalizePath(src, mustWork = FALSE), res$path)) unlink(src)
          set_msdial(res$path, res$label %||% res$name)   # "data.xlsx [Sheet1]" for a sheet of a workbook
          if (length(res$notes) > 0) {
            shiny::showNotification(paste(res$notes, collapse = " "), type = "message", duration = 15)
          }
          warn_if_large_upload(res$path, session)
        }
      )
    }
    shiny::observeEvent(input$xlsx_sheet_ok, {
      p <- pending_sheet()
      shiny::removeModal()
      pending_sheet(NULL)
      shiny::req(p, p$upload == n_uploads, input$xlsx_sheet)
      prepare_upload(p$path, p$name, input$xlsx_sheet, p$upload, p$out_dir,
                     paste0(p$label, " [", input$xlsx_sheet, "]"), remove_src = TRUE)
    })

    shiny::observeEvent(input$input_file_upload, {
      up <- input$input_file_upload
      if (refuse_if_busy("uploading a new data file")) return()
      # Only the accepted types (the file inside a .gz / .zip is checked when it is unpacked);
      # another file keeps the earlier data
      problem <- upload_type_problem(up$name)
      if (!is.null(problem)) {
        file_problem_modal("This file cannot be used as the data file", shiny::p(problem))
        return()
      }
      # A text file: its format from its first lines (quick). Not an MS-DIAL export: the earlier
      # data is kept
      ext <- tolower(tools::file_ext(up$name))
      as_is <- FALSE
      if (ext %in% c("txt", "csv", "tsv")) {
        fmt <- tryCatch(input_file$detect_text_format(up$datapath), error = function(e) e)
        if (inherits(fmt, "error")) {
          file_problem_modal("The file could not be read", shiny::p(conditionMessage(fmt)))
          return()
        }
        as_is <- !fmt$needs_rewrite
      }
      # Counted only when used: a refused file leaves an earlier one that is still being prepared
      n_uploads <<- n_uploads + 1
      this_upload <- n_uploads
      # A new file makes all earlier results stale (data, exported tables, reports, and their
      # tables and figures)
      unlink(list.files(ws$input, full.names = TRUE), recursive = TRUE)
      if (!is.null(remove_results)) remove_results()
      pending_sheet(NULL)

      if (!as_is) {
        # A folder per upload: an older preparation cannot overwrite a newer file of the same name
        out_dir <- file.path(ws$input, this_upload)
        dir.create(out_dir)
        prepare_upload(up$datapath, up$name, NULL, this_upload, out_dir, up$name)
        return()
      }

      safe_name <- gsub("[^A-Za-z0-9._-]", "_", basename(up$name))
      dest <- file.path(ws$input, safe_name)
      file.copy(up$datapath, dest, overwrite = TRUE)
      set_msdial(normalizePath(dest, winslash = "/", mustWork = TRUE), up$name)
      warn_if_large_upload(dest, session)
    }, priority = 100)   # Before the outputs re-read the (deleted) data files
    output$upload_hint <- shiny::renderUI(upload_hint(session))
    # The dataset saved in a loaded parameters file; otherwise the uploaded file (also shown in the
    # upload field)
    output$input_file_out <- shiny::renderText({
      prev <- data_info$previous_dataset
      if (isTRUE(nzchar(prev))) return(paste0("Previously processed dataset:\n", prev))
      nm <- data_info$input_file_name
      if (is.null(nm) || !nzchar(nm)) "No file uploaded" else nm
    })

    # Load parameters file -> update the inputs. Earlier results (read data, processing, tables,
    # reports) no longer match the settings: they are removed, after a confirmation when there are
    # any (the uploaded data file stays)
    has_results <- function() {
      length(c(list.files(ws$intermediate), list.files(ws$tables), list.files(ws$report))) > 0
    }
    pending_params <- shiny::reactiveVal(NULL)
    shiny::observeEvent(input$load_params, {
      p <- tryCatch(
        read_params_file(input$load_params$datapath),
        error = function(e) {
          shiny::showNotification(conditionMessage(e), type = "error")
          NULL
        }
      )
      shiny::req(p)
      if (refuse_if_busy("loading a parameters file")) return()
      if (!has_results()) return(apply_params(p))
      pending_params(p)
      shiny::showModal(shiny::modalDialog(
        title = "Load the parameters file?",
        shiny::p("Loading a parameters file removes all earlier results of this session: the read data,",
                 "the processing results, the exported tables and the reports, with their tables and figures.",
                 "The uploaded data file stays; read and process it again with the new settings."),
        easyClose = FALSE,
        footer = shiny::tagList(
          shiny::modalButton("Cancel"),
          shiny::actionButton(session$ns("load_params_confirm"), "Load and remove the results", class = "btn-primary")
        )
      ))
    })
    shiny::observeEvent(input$load_params_confirm, {
      shiny::removeModal()
      p <- pending_params()
      pending_params(NULL)
      shiny::req(p)
      if (refuse_if_busy("loading a parameters file")) return()
      apply_params(p)
    })
    apply_params <- function(p) {
      if (!is.null(remove_results)) remove_results()
      prev <- p[["dataset"]]
      data_info$previous_dataset <- if (length(prev) == 1 && !is.na(prev) && nzchar(prev)) as.character(prev) else ""
      for (id in .text_param_ids) {
        if (!is.null(p[[id]])) shiny::updateTextInput(session, id, value = as.character(p[[id]]))
      }
      if (!is.null(p[["free_text"]])) {
        shiny::updateTextAreaInput(session, "free_text", value = as.character(p[["free_text"]]))
      }
      if (is.list(p[["processing"]])) {
        # The nonce makes loading the same file twice trigger the observer again
        data_info$loaded_processing <- c(p[["processing"]], list(.nonce = as.numeric(Sys.time())))
      }
      # The export options: used when the export box is shown (after the processing)
      if (is.list(p[["export"]])) {
        data_info$loaded_export <- c(p[["export"]], list(.nonce = as.numeric(Sys.time())))
      }
      shiny::showNotification(
        paste("Parameters loaded from", shiny::isolate(input$load_params$name),
              "- read and process the data file (again)."),
        type = "message"
      )
    }

    # Download the current parameters: the user information, the processing settings and the
    # export options (the same file from page 2 and from the export box of page 5)
    params_download <- function() shiny::downloadHandler(
      filename = function() paste0("quanta_parameters_", format_client_time(session, "%Y%m%d"), ".yml"),
      content = function(file) {
        info <- shiny::reactiveValuesToList(data_info)
        p <- info[c(.text_param_ids, .textarea_param_ids)]
        # The name of the uploaded dataset, if any (shown when the file is loaded again)
        if (isTRUE(nzchar(info$input_file)) && isTRUE(nzchar(info$input_file_name))) p$dataset <- info$input_file_name
        ex <- export_params()
        yaml::write_yaml(c(p, list(processing = processing_params()), if (!is.null(ex)) list(export = ex)), file)
      }
    )
    output$download_params <- params_download()
    output$download_params_export <- params_download()

    data_info
  })
}
