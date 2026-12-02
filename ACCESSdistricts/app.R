# ==============================================================================
# GitHub Data Dashboard (Shiny)
#
# Pulls data files (CSV / TSV / Excel) from a GitHub repository, merges them
# (stack rows or join on a key), lets you filter the result, and download it.
#
# Requires R >= 4.1. Install packages once:
#   install.packages(c("shiny", "bslib", "DT", "dplyr", "readr", "httr2",
#                      "ggplot2", "readxl", "writexl"))
#   (readxl is needed for .xlsx/.xls inputs, writexl for Excel downloads;
#    the app runs without them but those features are disabled)
#
# Private repos: set a GitHub personal access token (repo / contents read scope)
#   in ~/.Renviron as   GITHUB_PAT=ghp_xxxxxxxx   then restart R.
#   (usethis::edit_r_environ() opens that file.)
# ==============================================================================

library(shiny)
library(bslib)
library(DT)
library(dplyr)
library(readr)
library(httr2)
library(ggplot2)

# ---- Defaults: edit these for your repository --------------------------------
DEFAULT_OWNER  <- "your-org-or-username"
DEFAULT_REPO   <- "your-repo"
DEFAULT_BRANCH <- "main"
DEFAULT_FOLDER <- "data"        # sub-folder holding the files ("" = whole repo)
MAX_TEXT_LEVELS <- 500          # text columns with more unique values get a "contains" box

has_readxl  <- requireNamespace("readxl",  quietly = TRUE)
has_writexl <- requireNamespace("writexl", quietly = TRUE)

# ==============================================================================
# GitHub helpers
# ==============================================================================

gh_req <- function(url, token = "", raw = FALSE) {
  req <- request(url) |>
    req_headers(
      Accept = if (raw) "application/vnd.github.raw+json" else "application/vnd.github+json",
      `X-GitHub-Api-Version` = "2022-11-28"
    ) |>
    req_user_agent("shiny-github-dashboard") |>
    req_error(is_error = \(r) FALSE)
  if (nzchar(token)) req <- req_auth_bearer_token(req, token)
  
  resp <- req_perform(req)
  if (resp_status(resp) >= 400) {
    msg <- tryCatch(resp_body_json(resp)$message, error = \(e) resp_status_desc(resp))
    hint <- if (resp_status(resp) %in% c(401, 403, 404))
      " (check owner/repo/branch spelling and, for private repos, your token)" else ""
    stop(sprintf("GitHub returned %s: %s%s", resp_status(resp), msg, hint), call. = FALSE)
  }
  resp
}

gh_list_files <- function(owner, repo, branch, folder = "", token = "") {
  url <- sprintf(
    "https://api.github.com/repos/%s/%s/git/trees/%s?recursive=1",
    owner, repo, URLencode(branch, reserved = TRUE)
  )
  body <- resp_body_json(gh_req(url, token))
  blobs <- Filter(\(x) identical(x$type, "blob"), body$tree)
  paths <- vapply(blobs, \(x) x$path, character(1))
  
  folder <- gsub("^/+|/+$", "", folder)
  if (nzchar(folder)) paths <- paths[startsWith(paths, paste0(folder, "/"))]
  
  ok_ext <- if (has_readxl) "csv|tsv|xlsx|xls" else "csv|tsv"
  paths <- paths[grepl(sprintf("\\.(%s)$", ok_ext), paths, ignore.case = TRUE)]
  if (isTRUE(body$truncated))
    showNotification("Repository is very large; GitHub truncated the file list.", type = "warning")
  paths
}

gh_read_file <- function(owner, repo, branch, path, token = "") {
  url <- sprintf(
    "https://api.github.com/repos/%s/%s/contents/%s?ref=%s",
    owner, repo, URLencode(path, reserved = FALSE), URLencode(branch, reserved = TRUE)
  )
  bytes <- resp_body_raw(gh_req(url, token, raw = TRUE))
  ext <- tolower(tools::file_ext(path))
  
  if (ext %in% c("xlsx", "xls")) {
    tmp <- tempfile(fileext = paste0(".", ext))
    on.exit(unlink(tmp), add = TRUE)
    writeBin(bytes, tmp)
    readxl::read_excel(tmp)
  } else if (ext == "tsv") {
    readr::read_tsv(bytes, show_col_types = FALSE)
  } else {
    readr::read_csv(bytes, show_col_types = FALSE)
  }
}

# ==============================================================================
# Merge helpers
# ==============================================================================

# If a column has different types across files (e.g. numeric in one, text in
# another), convert it to character everywhere so bind_rows() doesn't fail.
harmonize_types <- function(dfs) {
  cols <- unique(unlist(lapply(dfs, names)))
  for (cl in cols) {
    classes <- unique(unlist(lapply(dfs, \(d) if (cl %in% names(d)) class(d[[cl]])[1])))
    if (length(classes) > 1) {
      dfs <- lapply(dfs, \(d) {
        if (cl %in% names(d)) d[[cl]] <- as.character(d[[cl]])
        d
      })
    }
  }
  dfs
}

merge_stack <- function(dfs) {
  out <- dplyr::bind_rows(harmonize_types(dfs), .id = "source_file")
  # re-guess types for columns that were forced to text
  suppressMessages(readr::type_convert(out, col_types = cols(.default = col_guess())))
}

merge_join <- function(dfs, key) {
  stems <- tools::file_path_sans_ext(basename(names(dfs)))
  nonkey <- lapply(dfs, \(d) setdiff(names(d), key))
  counts <- table(unlist(nonkey))
  dup <- names(counts)[counts > 1]
  
  # prefix clashing non-key columns with the file name so nothing is overwritten
  dfs <- Map(function(d, s) {
    clash <- intersect(names(d), dup)
    names(d)[names(d) %in% clash] <- paste0(s, "__", names(d)[names(d) %in% clash])
    d
  }, dfs, stems)
  
  dfs <- harmonize_types(dfs)
  Reduce(\(a, b) dplyr::full_join(a, b, by = key), dfs)
}

# ==============================================================================
# Filter helpers
# ==============================================================================

is_date_col <- function(x) inherits(x, c("Date", "POSIXt"))
is_text_mode <- function(x) !is.numeric(x) && !is_date_col(x) &&
  length(unique(x)) > MAX_TEXT_LEVELS

slider_params <- function(x) {
  rng <- suppressWarnings(range(x, na.rm = TRUE))
  if (!all(is.finite(rng)) || rng[1] == rng[2]) return(NULL)
  step <- signif((rng[2] - rng[1]) / 200, 2)
  list(
    lo = rng[1], hi = rng[2], step = step,
    lo2 = floor(rng[1] / step) * step,
    hi2 = ceiling(rng[2] / step) * step,
    tol = step * 1e-6
  )
}

# ==============================================================================
# UI
# ==============================================================================

ui <- page_sidebar(
  title = "GitHub Data Dashboard",
  theme = bs_theme(version = 5, preset = "shiny"),
  
  sidebar = sidebar(
    width = 360,
    
    h6("1. GitHub source"),
    textInput("owner",  "Owner",  DEFAULT_OWNER),
    textInput("repo",   "Repository", DEFAULT_REPO),
    layout_columns(
      col_widths = c(5, 7),
      textInput("branch", "Branch", DEFAULT_BRANCH),
      textInput("folder", "Folder (optional)", DEFAULT_FOLDER)
    ),
    passwordInput("token", "Access token (private repos)", Sys.getenv("GITHUB_PAT")),
    actionButton("list_files", "Find data files", class = "btn-primary w-100"),
    
    hr(),
    h6("2. Choose & merge files"),
    selectizeInput("files", NULL, choices = NULL, multiple = TRUE,
                   options = list(placeholder = "Click 'Find data files' first")),
    radioButtons("merge_mode", "Merge method",
                 c("Stack rows (same columns)" = "stack",
                   "Join side by side on a key" = "join")),
    conditionalPanel(
      "input.merge_mode == 'join'",
      selectizeInput("join_key", "Key column(s) shared by all files",
                     choices = NULL, multiple = TRUE)
    ),
    actionButton("load", "Load & merge", class = "btn-success w-100"),
    
    hr(),
    h6("3. Filters"),
    selectizeInput("filter_cols", "Columns to filter on", choices = NULL, multiple = TRUE),
    uiOutput("filter_ui"),
    actionButton("clear_filters", "Clear filters", class = "btn-outline-secondary btn-sm"),
    
    hr(),
    h6("4. Download"),
    downloadButton("dl_csv", "Filtered data (CSV)", class = "w-100 mb-2"),
    if (has_writexl) downloadButton("dl_xlsx", "Filtered data (Excel)", class = "w-100 mb-2"),
    downloadButton("dl_merged", "Full merged data (CSV)", class = "w-100")
  ),
  
  layout_columns(
    fill = FALSE,
    value_box("Rows shown",  textOutput("n_rows")),
    value_box("Rows merged", textOutput("n_total")),
    value_box("Columns",     textOutput("n_cols")),
    value_box("Files loaded", textOutput("n_files"))
  ),
  
  navset_card_tab(
    nav_panel("Data", DTOutput("table")),
    nav_panel(
      "Plot",
      layout_columns(
        col_widths = c(3, 3, 3, 3),
        selectInput("plot_type", "Plot type",
                    c("Histogram / bar count", "Scatter", "Line", "Box plot")),
        selectInput("x_var", "X", choices = NULL),
        selectInput("y_var", "Y", choices = NULL),
        selectInput("color_var", "Colour by", choices = NULL)
      ),
      plotOutput("plot", height = "480px")
    ),
    nav_panel("Summary", verbatimTextOutput("summary"))
  )
)

# ==============================================================================
# Server
# ==============================================================================

server <- function(input, output, session) {
  
  raw_list <- reactiveVal(list())
  
  notify_error <- function(e) {
    showNotification(conditionMessage(e), type = "error", duration = NULL)
  }
  
  # ---- 1. list files in the repo --------------------------------------------
  observeEvent(input$list_files, {
    req(nzchar(input$owner), nzchar(input$repo), nzchar(input$branch))
    withProgress(message = "Listing files on GitHub...", {
      tryCatch({
        paths <- gh_list_files(trimws(input$owner), trimws(input$repo),
                               trimws(input$branch), input$folder, input$token)
        if (!length(paths)) {
          showNotification("No CSV/TSV/Excel files found at that location.", type = "warning")
        }
        updateSelectizeInput(session, "files", choices = paths, selected = paths)
      }, error = notify_error)
    })
  })
  
  # ---- 2. download + merge --------------------------------------------------
  observeEvent(input$load, {
    req(input$files)
    withProgress(message = "Downloading files...", value = 0, {
      dfs <- list()
      for (i in seq_along(input$files)) {
        p <- input$files[i]
        incProgress(1 / length(input$files), detail = basename(p))
        dfs[[p]] <- tryCatch(
          gh_read_file(trimws(input$owner), trimws(input$repo),
                       trimws(input$branch), p, input$token),
          error = function(e) {
            showNotification(paste0(basename(p), ": ", conditionMessage(e)),
                             type = "error", duration = NULL)
            NULL
          }
        )
      }
      dfs <- Filter(Negate(is.null), dfs)
      raw_list(dfs)
      
      if (length(dfs)) {
        common <- Reduce(intersect, lapply(dfs, names))
        updateSelectizeInput(session, "join_key", choices = common,
                             selected = if (length(common)) common[1] else character(0))
      }
    })
  })
  
  merged <- reactive({
    dfs <- raw_list()
    req(length(dfs) > 0)
    tryCatch({
      if (identical(input$merge_mode, "join") && length(dfs) > 1) {
        validate(need(length(input$join_key) > 0, "Pick at least one key column to join on."))
        merge_join(dfs, input$join_key)
      } else {
        merge_stack(dfs)
      }
    }, error = function(e) {
      validate(need(FALSE, paste("Merge failed:", conditionMessage(e))))
    })
  })
  
  # refresh column pickers whenever the merged data changes
  observeEvent(merged(), {
    cols <- names(merged())
    updateSelectizeInput(session, "filter_cols", choices = cols, selected = character(0))
    updateSelectInput(session, "x_var", choices = cols, selected = cols[1])
    updateSelectInput(session, "y_var", choices = c("(none)", cols), selected = "(none)")
    updateSelectInput(session, "color_var", choices = c("(none)", cols), selected = "(none)")
  })
  
  observeEvent(input$clear_filters, {
    updateSelectizeInput(session, "filter_cols", selected = character(0))
  })
  
  # ---- 3. dynamic filter widgets --------------------------------------------
  output$filter_ui <- renderUI({
    df <- merged()
    cols <- input$filter_cols
    if (!length(cols)) return(NULL)
    
    tagList(lapply(seq_along(cols), function(i) {
      col <- cols[i]
      id  <- paste0("flt_", i)
      x   <- df[[col]]
      
      if (is.numeric(x)) {
        p <- slider_params(x)
        if (is.null(p)) return(helpText(col, ": only one distinct value"))
        sliderInput(id, col, min = p$lo2, max = p$hi2,
                    value = c(p$lo2, p$hi2), step = p$step)
      } else if (is_date_col(x)) {
        d <- as.Date(x)
        rng <- range(d, na.rm = TRUE)
        dateRangeInput(id, col, start = rng[1], end = rng[2], min = rng[1], max = rng[2])
      } else if (is_text_mode(x)) {
        textInput(id, paste0(col, " (contains)"))
      } else {
        selectizeInput(id, col, choices = sort(unique(as.character(x))),
                       multiple = TRUE, options = list(placeholder = "All"))
      }
    }))
  })
  
  # ---- 4. apply filters -----------------------------------------------------
  filtered <- reactive({
    df   <- merged()
    cols <- input$filter_cols
    mask <- rep(TRUE, nrow(df))
    
    for (i in seq_along(cols)) {
      col <- cols[i]
      val <- input[[paste0("flt_", i)]]
      if (is.null(val) || !col %in% names(df)) next
      x <- df[[col]]
      keep <- NULL
      
      if (is.numeric(x)) {
        p <- slider_params(x)
        if (is.null(p)) next
        if (val[1] <= p$lo + p$tol && val[2] >= p$hi - p$tol) next   # full range = no filter
        keep <- !is.na(x) & x >= val[1] - p$tol & x <= val[2] + p$tol
      } else if (is_date_col(x)) {
        d   <- as.Date(x)
        rng <- range(d, na.rm = TRUE)
        if (val[1] <= rng[1] && val[2] >= rng[2]) next
        keep <- !is.na(d) & d >= val[1] & d <= val[2]
      } else if (is_text_mode(x)) {
        if (nzchar(val)) keep <- grepl(val, as.character(x), ignore.case = TRUE, fixed = TRUE)
      } else if (length(val)) {
        keep <- as.character(x) %in% val
      }
      
      if (!is.null(keep)) mask <- mask & keep
    }
    df[mask, , drop = FALSE]
  })
  
  # ---- outputs --------------------------------------------------------------
  output$n_rows  <- renderText(format(nrow(filtered()), big.mark = ","))
  output$n_total <- renderText(format(nrow(merged()),   big.mark = ","))
  output$n_cols  <- renderText(ncol(merged()))
  output$n_files <- renderText(length(raw_list()))
  
  output$table <- renderDT({
    datatable(filtered(), filter = "top", rownames = FALSE,
              options = list(pageLength = 25, scrollX = TRUE))
  })
  
  output$summary <- renderPrint(summary(filtered()))
  
  output$plot <- renderPlot({
    df <- filtered()
    req(nrow(df) > 0, input$x_var, input$x_var %in% names(df))
    x <- input$x_var
    y <- input$y_var
    colr <- input$color_var
    type <- input$plot_type
    use_y <- !is.null(y) && y != "(none)" && y %in% names(df)
    
    if (type == "Box plot") df[[x]] <- as.factor(df[[x]])
    
    if (type == "Histogram / bar count") {
      p <- ggplot(df, aes(x = .data[[x]]))
      p <- p + if (is.numeric(df[[x]])) geom_histogram(bins = 30, alpha = 0.8) else geom_bar(alpha = 0.8)
    } else {
      validate(need(use_y, "Choose a Y column for this plot type."))
      p <- ggplot(df, aes(x = .data[[x]], y = .data[[y]]))
      p <- p + switch(type,
                      "Scatter"  = geom_point(alpha = 0.7),
                      "Line"     = geom_line(),
                      "Box plot" = geom_boxplot())
    }
    
    if (!is.null(colr) && colr != "(none)" && colr %in% names(df)) {
      p <- p + aes(colour = .data[[colr]], fill = .data[[colr]])
    }
    
    p + theme_minimal(base_size = 14) +
      theme(axis.text.x = element_text(angle = if (is.numeric(df[[x]])) 0 else 45, hjust = 1))
  })
  
  # ---- downloads ------------------------------------------------------------
  output$dl_csv <- downloadHandler(
    filename = \() paste0("filtered_data_", Sys.Date(), ".csv"),
    content  = \(file) readr::write_csv(filtered(), file, na = "")
  )
  
  output$dl_merged <- downloadHandler(
    filename = \() paste0("merged_data_", Sys.Date(), ".csv"),
    content  = \(file) readr::write_csv(merged(), file, na = "")
  )
  
  if (has_writexl) {
    output$dl_xlsx <- downloadHandler(
      filename = \() paste0("filtered_data_", Sys.Date(), ".xlsx"),
      content  = \(file) writexl::write_xlsx(filtered(), file)
    )
  }
}

shinyApp(ui, server)