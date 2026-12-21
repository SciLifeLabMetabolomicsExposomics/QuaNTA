# ------------------------------------------------------------------------------------------- #
# Closest RT normalization: which IS groups and IS are used outside their groups
#
# IS with the Comment `IS\<group>` form a group; Closest RT uses them for the compounds of the
# group (`Quant\<group>`). Here the user chooses, per group and per IS, whether they are also used
# for the other features (all ticked by default). Only what is unticked is stored (in
# `data_info`, the parameters file and the session file read by process.R), by name: IS or groups
# that are new, moved or renamed are ticked, and names not in the data are ignored.
# The popup opens after "Read data file" when the data has groups, and with the button in the
# processing settings (`runProcessUI()`: "proc-crt_groups").
# ------------------------------------------------------------------------------------------- #

#' The Closest RT choices of `data_info` for the parameters file (`processing:` section)
#'
#' @param info `data_info` as a list (or the `reactiveValues` itself)
#' @returns A list of `closest_rt_excluded_groups` and `closest_rt_excluded_is` (lists of names)
#' @export
closest_rt_params <- function(info) {
  list(closest_rt_excluded_groups = as.list(as.character(info[["closest_rt_excluded_groups"]])),
       closest_rt_excluded_is = as.list(as.character(info[["closest_rt_excluded_is"]])))
}

#' The IS groups of the read data: a named list (group label) of IS names
#' @param se The read data (`raw_se_r()`)
.crt_groups <- function(se) {
  type <- as.character(SumExp::row_df(se)$.std_type)
  in_group <- grepl("^IS\\\\", type)
  split(SumExp::row_df(se)$feature_name[in_group], sub("^IS\\\\", "", type[in_group]))
}

#' Server part of the Closest RT groups popup (in `server()` of app.R)
#'
#' @param input,session The root `input` and `session` of `server()`
#' @param data_info The `reactiveValues` of `msdialInfoServer()`: holds the choices
#' @param raw_se A function returning the read data (`raw_se_r()`; an error before reading)
#' @param read_done The reactive that changes when a reading has finished
#' @param errors_file The file of input errors of the reading (no popup when it exists)
#' @export
closestRtServer <- function(input, session, data_info, raw_se, read_done, errors_file) {
  # The groups of the open popup: `multi` (2 or more IS: a row each) and `single` (one IS: all in
  # one row, only in the popup, not a group of the data)
  shown_groups <- shiny::reactiveVal(list(multi = list(), single = list()))

  # One row of the popup: the group checkbox, then the IS dropdown. The dropdown's button shows
  # the group and its IS: "PFAS (11 IS)", or "PFAS (9 of 11 IS)" when some are unticked (set in
  # the browser from `q-crt-label`: www/quanta_ui.js)
  row <- function(check, id, choices, selected, label) {
    shiny::div(
      style = "display: flex; gap: 10px; align-items: center; margin-bottom: 6px;",
      shiny::div(style = "flex: 0 0 auto;", class = "q-crt-check", check),
      # q-crt-is: checkboxes in the dropdown (www/quanta.css). The dropdown opens in the page body,
      # so that the scrolling popup body does not cut it off
      shiny::div(style = "flex: 1; min-width: 0;", class = "q-crt-is",
                 shinyWidgets::pickerInput(
                   id, label = NULL, choices = choices, selected = selected, multiple = TRUE, width = "100%",
                   options = list(`actions-box` = FALSE, `selected-text-format` = "static", title = label,
                                  container = "body", `q-crt-label` = label)))
    )
  }

  show_popup <- function(auto) {
    se <- tryCatch(raw_se(), error = function(e) NULL)
    groups <- if (is.null(se)) list() else .crt_groups(se)
    if (auto && length(groups) == 0) return()
    multi <- groups[lengths(groups) > 1]
    single <- groups[lengths(groups) == 1]
    shown_groups(list(multi = multi, single = single))
    ex_g <- as.character(data_info$closest_rt_excluded_groups)
    ex_is <- as.character(data_info$closest_rt_excluded_is)
    body <- if (is.null(se)) {
      shiny::p("Read the data file first.")
    } else if (length(groups) == 0) {
      shiny::p("The data has no compound groups (Comment", shiny::tags$code("IS\\<group>"), "): all IS are used.")
    } else {
      single_is <- unlist(single, use.names = FALSE)
      shiny::tagList(
        shiny::p("The IS of a compound group (Comment", shiny::tags$code("IS\\<group>"), ") are used for the compounds",
                 "of the compound group (", shiny::tags$code("Quant\\<group>"), "). Ticked: also used for Closest RT",
                 "normalization of the other features (by RT only: names match only within a compound group).",
                 "Unticked groups and IS are not used for them at all."),
        lapply(seq_along(multi), function(i) {
          nm <- multi[[i]]
          row(shiny::checkboxInput(paste0("crt_g_", i), NULL, value = !(names(multi)[i] %in% ex_g)),
              paste0("crt_is_", i), nm, setdiff(nm, ex_is), names(multi)[i])
        }),
        # The groups with one IS: their IS in one dropdown, as "IS (group)". The checkbox ticks /
        # unticks all of them (only in the browser: www/quanta_ui.js, "q-crt-all"), a dash when
        # some are ticked
        if (length(single) > 0) {
          sel <- single_is[!(names(single) %in% ex_g) & !(single_is %in% ex_is)]
          # The same checkbox as those of the groups (a Shiny checkbox; its value is not used)
          check <- htmltools::tagQuery(shiny::checkboxInput("crt_all_single", NULL, value = length(sel) == length(single_is)))$
            find("input")$addClass("q-crt-all")$addAttrs(`data-target` = "crt_is_single")$allTags()
          row(check, "crt_is_single", stats::setNames(single_is, sprintf("%s (%s)", single_is, names(single))),
              sel, "Other")
        },
        if (length(multi) > 0) {
          shiny::helpText("An IS of an unticked group is not used outside its group, whatever its own tick.")
        }
      )
    }
    shiny::showModal(shiny::modalDialog(
      title = "Closest RT normalization: compound groups",
      body, size = "m", easyClose = FALSE,
      footer = shiny::tagList(
        shiny::modalButton(if (length(groups) == 0) "OK" else "Cancel"),
        if (length(groups) > 0) shiny::actionButton("crt_apply", "Apply", class = "btn-primary")
      )
    ))
  }

  # After reading (only with groups and without input errors), and with the button
  shiny::observeEvent(read_done(), {
    if (!file.exists(errors_file)) show_popup(auto = TRUE)
  }, ignoreInit = TRUE)
  shiny::observeEvent(input[["proc-crt_groups"]], show_popup(auto = FALSE))

  # Apply: the unticked groups and IS of this data; those of other data (not shown) are kept. An
  # unticked IS of a group with one IS is saved as an IS (same result as leaving out its group)
  shiny::observeEvent(input$crt_apply, {
    multi <- shown_groups()$multi
    single <- shown_groups()$single
    ticked <- vapply(seq_along(multi), \(i) isTRUE(input[[paste0("crt_g_", i)]]), logical(1))
    off_is <- unlist(lapply(seq_along(multi), \(i) setdiff(multi[[i]], input[[paste0("crt_is_", i)]])))
    if (length(single) > 0) off_is <- c(off_is, setdiff(unlist(single, use.names = FALSE), input$crt_is_single))
    shown_is <- unlist(c(multi, single), use.names = FALSE)
    data_info$closest_rt_excluded_groups <- union(setdiff(as.character(data_info$closest_rt_excluded_groups),
                                                          c(names(multi), names(single))),
                                                  names(multi)[!ticked])
    data_info$closest_rt_excluded_is <- union(setdiff(as.character(data_info$closest_rt_excluded_is), shown_is), off_is)
    shiny::removeModal()
  })
}
