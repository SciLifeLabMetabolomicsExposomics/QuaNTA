# ------------------------------------------------------------------------------------------- #
# GDPR notice before uploading data on SciLifeLab Serve
#
# On Serve (see R/uploadLimit.R for how that is detected), choosing an MS-DIAL file first shows a
# popup about personal data under the GDPR. The file dialog opens only
# after "Yes". Run locally, nothing is shown: the data then stay on the user's own computer.
# Everything happens in the browser: the popup cannot be skipped by a slow server round trip.
# ------------------------------------------------------------------------------------------- #

# The file inputs with data (module namespace of app.R: msdialInfoUI("data_info"))
.gdpr_guarded_inputs <- c("data_info-input_file_upload", "data_info-feature_table_upload",
                          "data_info-injection_table_upload")

#' Content of the GDPR popup
#'
#' >>> EDIT THE TEXT OF THE GDPR POPUP HERE <<<
#'
#' @returns A character string of HTML (the body of the popup; the question "Do you want to
#'   proceed?" and the Yes / No buttons are added below it)
#' @export
gdpr_notice_html <- function() {
  as.character(shiny::tagList(
    shiny::p(shiny::strong("This app runs on a web server (SciLifeLab Serve)."),
             "Do not upload personal data that is sensitive under the EU General Data Protection",
             "Regulation (GDPR)."),
    shiny::tags$ul(
      shiny::tags$li("Measurements of human samples (e.g. blood, plasma, urine or tissue) that can be",
                     "linked to a person are personal data, and usually", shiny::strong("data concerning health"),
                     "— a special category of personal data (GDPR Art. 9)."),
      shiny::tags$li(shiny::strong("Pseudonymised data are still personal data"), "(GDPR Recital 26): e.g. samples",
                     "with codes or IDs while a key to the persons exists, even if it is kept elsewhere."),
      shiny::tags$li("Only anonymised data, where the persons cannot be identified by any means reasonably",
                     "likely to be used, are outside the GDPR.")
    ),
    shiny::p("Upload only data you are allowed to process on this server, e.g. anonymised, non-human or",
             "synthetic data such as the QuaNTA example dataset. Otherwise, run QuaNTA on your own computer,",
             "where the data do not leave it. If in doubt, ask your data protection officer."),
    shiny::p("You can run QuaNTA on your own computer with Docker, so that the data never leave it: see",
             shiny::strong("Run locally"), "below.")
  ))
}

# The image of QuaNTA on GitHub's container registry (without a tag)
.quanta_image_repo <- "ghcr.io/scilifelabmetabolomicsexposomics/quanta"
.quanta_image_page <- "https://github.com/ScilifeLabMetabolomicsExposomics/QuaNTA/pkgs/container/quanta"

#' The image of the running app with its tag (`quanta_image.txt`, written when the Docker image is
#' built by the GitHub workflow), or `NULL` (run outside such an image)
.quanta_image <- function() {
  f <- "quanta_image.txt"
  img <- if (file.exists(f)) trimws(readLines(f, n = 1, warn = FALSE)) else ""
  if (length(img) == 1 && nzchar(img)) img else NULL
}

#' The version of QuaNTA (`Version` of the app's DESCRIPTION file), or `NULL`
.quanta_version <- function() {
  v <- tryCatch(read.dcf("DESCRIPTION", fields = "Version")[1, 1], error = function(e) NA)
  if (is.na(v) || !nzchar(v)) NULL else v
}

#' Content of the "Run locally" view of the GDPR popup: how to run this version with Docker
#'
#' @returns A character string of HTML
#' @export
local_run_html <- function() {
  img <- .quanta_image()
  # A container name with the version, so that it is easy to find in Docker Desktop
  ver <- .quanta_version()
  cmd <- paste("docker run --rm -p 3838:3838", paste0("--name QuaNTA", if (!is.null(ver)) paste0("-", ver)),
               if (is.null(img)) paste0(.quanta_image_repo, ":<tag>") else img)
  link <- function(href, text) shiny::tags$a(href = href, target = "_blank", rel = "noopener", text)
  as.character(shiny::tagList(
    shiny::p("Instead of using QuaNTA on the SciLifeLab Serve servers, you can run a copy of it on your own",
             "computer: your data then stay on it. QuaNTA is packaged as a",
             link("https://www.docker.com/resources/what-container/", "Docker container:"),
             "it includes everything it needs and runs on any computer. The computer should have",
             "at least 8 GB of memory; the download is about 6 GB."),
    shiny::h5("Step 1. Install Docker"),
    shiny::p("Docker Desktop or Docker Engine must be running on your computer. Follow the",
             link("https://docs.docker.com/get-started/get-docker/", "official instructions"), "for your operating system."),
    shiny::h5("Step 2. Start QuaNTA"),
    shiny::p("Open a terminal (on Windows: Windows Terminal or PowerShell) and run the command below. It",
             "downloads", if (is.null(img)) "QuaNTA" else "this version of QuaNTA", "(the first time only) and starts it."),
    shiny::tags$pre(style = "white-space: pre-wrap; user-select: all;", cmd),
    if (is.null(img)) shiny::p("Replace", shiny::tags$code("<tag>"), "with the latest version listed here:",
                               link(.quanta_image_page, "QuaNTA package page")),
    shiny::p("Then open", link("http://localhost:3838/", "http://localhost:3838/"), "in your web browser. Or open the app through the running container Docker Desktop shortcut."),
    shiny::h5("Step 3. Stop QuaNTA"),
    shiny::p("Press Control+C in the terminal. Nothing is kept when QuaNTA stops: download your results",
             "first. Each start begins from the same empty state.")
  ))
}

#' JavaScript of the GDPR popup (only active on SciLifeLab Serve)
#'
#' A capture listener on the document stops the click (and drag-and-drop) on the guarded file
#' inputs before the browser opens its file dialog, and shows a Bootstrap modal. "Yes" opens the
#' file dialog (a click within the user's own click on "Yes", so browsers allow it); "No" closes
#' the popup.
#' @export
gdpr_notice_script <- function() {
  shiny::tags$script(shiny::HTML(sprintf("
    (function() {
      if (!new RegExp(%s, 'i').test(window.location.hostname)) return;
      var GUARDED = %s, BODY = %s, LOCAL = %s, allowNext = null, modal = null, pending = null;

      // The guarded file input of an event target: the input itself or its button (`within`:
      // '.btn-file, .input-group-btn' for clicks; the whole input group for dropped files)
      function guardedInput(target, within) {
        if (!target || !target.closest) return null;
        var box = target.matches('input[type=file]') ? null : target.closest(within);
        var inp = box ? box.querySelector('input[type=file]') : (target.matches('input[type=file]') ? target : null);
        return inp && GUARDED.indexOf(inp.id) >= 0 ? inp : null;
      }
      function ensureModal() {
        if (modal) return modal;
        var el = document.createElement('div');
        el.className = 'modal fade'; el.id = 'quanta-gdpr'; el.tabIndex = -1;
        el.setAttribute('data-bs-backdrop', 'static'); el.setAttribute('data-bs-keyboard', 'false');
        el.innerHTML =
          '<div class=\"modal-dialog modal-dialog-centered modal-lg\"><div class=\"modal-content\">' +
          '<div class=\"modal-header\"><h4 class=\"modal-title\" id=\"quanta-gdpr-title\"></h4></div>' +
          '<div class=\"modal-body\" id=\"quanta-gdpr-body\"></div>' +
          '<div class=\"modal-footer\" id=\"quanta-gdpr-ask\" style=\"justify-content: space-between;\">' +
          '<strong>Do you want to proceed?</strong><span>' +
          '<button type=\"button\" class=\"btn btn-outline-secondary\" id=\"quanta-gdpr-local\">Run locally (Docker)</button> ' +
          '<button type=\"button\" class=\"btn btn-secondary\" id=\"quanta-gdpr-no\">No</button> ' +
          '<button type=\"button\" class=\"btn btn-primary\" id=\"quanta-gdpr-yes\">Yes</button></span></div>' +
          '<div class=\"modal-footer\" id=\"quanta-gdpr-back-row\" style=\"display: none;\">' +
          '<button type=\"button\" class=\"btn btn-secondary\" id=\"quanta-gdpr-back\">Back</button></div>' +
          '</div></div>';
        document.body.appendChild(el);
        modal = new bootstrap.Modal(el);
        // The two views of the popup: the GDPR question, or how to run QuaNTA locally
        el.querySelector('#quanta-gdpr-local').addEventListener('click', function() { view(false); });
        el.querySelector('#quanta-gdpr-back').addEventListener('click', function() { view(true); });
        el.querySelector('#quanta-gdpr-no').addEventListener('click', function() { pending = null; modal.hide(); });
        el.querySelector('#quanta-gdpr-yes').addEventListener('click', function() {
          var inp = pending; pending = null; modal.hide();
          if (inp) { allowNext = inp; inp.click(); }   // Opens the file dialog
        });
        return modal;
      }
      function view(gdpr) {
        document.getElementById('quanta-gdpr-title').textContent = gdpr ? 'Personal data and the GDPR' : 'Running QuaNTA locally';
        document.getElementById('quanta-gdpr-body').innerHTML = gdpr ? BODY : LOCAL;
        document.getElementById('quanta-gdpr-ask').style.display = gdpr ? '' : 'none';
        document.getElementById('quanta-gdpr-back-row').style.display = gdpr ? 'none' : '';
      }
      function ask(e, inp) {
        e.preventDefault(); e.stopPropagation(); e.stopImmediatePropagation();
        pending = inp; ensureModal(); view(true); modal.show();
      }
      document.addEventListener('click', function(e) {
        var inp = guardedInput(e.target, '.btn-file, .input-group-btn');
        if (!inp) return;
        if (allowNext === inp) { allowNext = null; return; }   // The click from \"Yes\"
        ask(e, inp);
      }, true);
      // Files dropped on the input's text field: ask too, then open the file dialog
      document.addEventListener('drop', function(e) {
        var inp = guardedInput(e.target, '.input-group');
        if (inp) ask(e, inp);
      }, true);
    })();
  ", jsonlite::toJSON(.serve_host_regex, auto_unbox = TRUE),
     jsonlite::toJSON(.gdpr_guarded_inputs),
     jsonlite::toJSON(gdpr_notice_html(), auto_unbox = TRUE),
     jsonlite::toJSON(local_run_html(), auto_unbox = TRUE))))
}
