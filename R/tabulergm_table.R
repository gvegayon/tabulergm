#' Generate a Publication-Ready Table from an ERGM Object
#'
#' S3 generic that dispatches to methods for fitted [ergm][ergm::ergm] objects
#' or plain [formula][stats::formula] objects, calling the internal parsing
#' engine and returning a formatted table.
#'
#' @param object A fitted [ergm][ergm::ergm] object or an ERGM
#'   [formula][stats::formula].
#' @param ... Additional arguments passed to methods.
#' @return A `data.frame` (default), or a `knitr_kable` object when
#'   `format` is `"html"` or `"markdown"`; these additionally inherit from
#'   internal `tabulergm_table` and `tabulergm_kable` classes so styles can be
#'   safely applied after rendering. When the term figures use
#'   drawing conventions (orange for focal attributes, orange/teal for
#'   mixing, squares/circles for bipartite modes), an explanatory note is
#'   appended below `"html"` and `"markdown"` tables. Terms carrying a
#'   citation get a `(key)` marker next to their description, and the
#'   matching `[key] identifier` lines are appended below the table.
#' @export
#' @seealso [tabulergm_table.ergm()], [tabulergm_table.formula()]
tabulergm_table <- function(object, ...) {
  UseMethod("tabulergm_table")
}

#' @describeIn tabulergm_table Method for fitted ergm objects.
#'
#' Calls [parse_ergm_model()] and returns a table with default columns
#' `term`, `figure`, `estimate`, `se`, and `pvalue`.
#' Optional columns (`title`, `description`, `math`, `attribute`) can be
#' included via logical arguments. The `title` column, when included, is
#' placed immediately after `term`. Estimates and standard errors are rounded
#' for display according to `digits`, and p-values are formatted as strings
#' with the same number of decimal places, showing values below the display
#' precision as an upper bound (e.g. `"<0.01"`). The attached table
#' specification retains the full-precision values.
#'
#' @param include_description Logical. Include the term description column?
#'   Default `FALSE`.
#' @param include_math Logical. Include the mathematical notation column?
#'   Default `FALSE`.
#' @param include_attribute Logical. Include the attribute column? Default
#'   `FALSE`.
#' @param include_title Logical. Include the short term-title column?
#'   Default `FALSE`.
#' @param digits Non-negative whole number of decimal places used to display
#'   every numeric column of a fitted-model table (estimates, standard
#'   errors, and p-values; p-values below `10^-digits` display as
#'   `"<0.01"`-style bounds). Default `2`. Use `NULL` to
#'   retain full precision. Parsed model data always retain full precision.
#' @param format Character. Output format: `"data.frame"` (default),
#'   `"html"`, or `"markdown"`. HTML and Markdown output require the
#'   \pkg{knitr} package.
#' @param figures_dir Optional directory for figure assets when
#'   `format = "markdown"`. When `NULL`, figures are copied automatically to
#'   the active knitr/Quarto/R Markdown figure path during non-interactive
#'   document rendering.
#' @inheritParams parse_ergm_model
#'
#' @export
#' @examples
#' library(ergm)
#' fit <- readRDS(system.file("fits", "fit_edges.rds", package = "tabulergm"))
#' tabulergm_table(fit)
#' tabulergm_table(fit, include_description = TRUE)
#' tabulergm_table(fit, format = "markdown")
#'
#' # Replace the shipped title and description for one term
#' tabulergm_table(
#'   fit,
#'   include_title = TRUE,
#'   include_description = TRUE,
#'   override.title = c(edges = "Density"),
#'   override.desc  = c(edges = "Baseline propensity to form ties.")
#' )
tabulergm_table.ergm <- function(
    object,
    include_description = FALSE,
    include_math = FALSE,
    include_attribute = FALSE,
    include_title = FALSE,
    digits = 2L,
    format = c("data.frame", "html", "markdown"),
    figures_dir = NULL,
    override = NULL,
    override.title = NULL,
    override.desc = NULL,
    override.math = NULL,
    override.figure = NULL,
    override.citation = NULL,
    ...) {

  format <- match.arg(format)

  parsed <- parse_ergm_model(
    object,
    override          = override,
    override.title    = override.title,
    override.desc     = override.desc,
    override.math     = override.math,
    override.figure   = override.figure,
    override.citation = override.citation
  )

  # Default columns; `title` reads as a label for `term`, so it sits next to it
  cols <- c(
    "term", if (include_title) "title",
    "figure", "estimate", "se", "pvalue"
  )

  # Optional columns
  if (include_description) cols <- c(cols, "description")
  if (include_math)        cols <- c(cols, "math")
  if (include_attribute)   cols <- c(cols, "attribute")

  result <- parsed[, cols, drop = FALSE]
  rownames(result) <- NULL

  .render_table_spec(.new_table_spec(
    result, parsed, format = format, figures_dir = figures_dir, digits = digits
  ))
}

#' @describeIn tabulergm_table Method for formula objects.
#'
#' Calls [parse_ergm_formula()] and returns a table with columns
#' `term`, `figure`, `math`, and, by default, `description`. Coefficient
#' statistics are excluded because no fitted model is available.
#'
#' @param directed Logical or `NULL`. Whether the network is directed.
#'   Passed to [parse_ergm_formula()]; when `NULL` (the default),
#'   directedness is inferred from the network on the left-hand side of
#'   the formula when possible.
#' @param egocentric Logical or `NULL`. Whether the formula specifies an
#'   egocentric model for [ergm.ego::ergm.ego()]. Passed to
#'   [parse_ergm_formula()]; when `NULL` (the default), it is inferred from
#'   an [egor][egor::egor] object on the left-hand side of the formula.
#'   Egocentric tables carry a note saying so.
#'
#' @export
#' @examples
#' library(ergm)
#' tabulergm_table(network ~ edges + nodematch("gender"))
tabulergm_table.formula <- function(
    object,
    format = c("data.frame", "html", "markdown"),
    figures_dir = NULL,
    directed = NULL,
    egocentric = NULL,
    include_title = FALSE,
    include_description = TRUE,
    override = NULL,
    override.title = NULL,
    override.desc = NULL,
    override.math = NULL,
    override.figure = NULL,
    override.citation = NULL,
    ...) {

  format <- match.arg(format)

  parsed <- parse_ergm_formula(
    object,
    directed          = directed,
    egocentric        = egocentric,
    override          = override,
    override.title    = override.title,
    override.desc     = override.desc,
    override.math     = override.math,
    override.figure   = override.figure,
    override.citation = override.citation
  )

  # Formula-only columns (no coefficient statistics)
  cols <- c(
    "term", if (include_title) "title",
    "figure", "math", if (include_description) "description"
  )

  result <- parsed[, cols, drop = FALSE]
  rownames(result) <- NULL

  .render_table_spec(.new_table_spec(
    result, parsed, format = format, figures_dir = figures_dir
  ))
}


# ---- Internal Helpers: Citation Markers ----

#' Append citation markers to a table and collect the bibliography it needs
#'
#' The marker goes next to the description, which is where a reader looks
#' for what the term means. When the table has no `description` column, or
#' the description of a cited term is missing, the marker falls back to the
#' `term` cell so that a citation never disappears from a table.
#'
#' @param result The column-subset table about to be formatted.
#' @param parsed The full parsed table, carrying the `citation` column and
#'   the `"tabulergm_citations"` attribute.
#' @return A list with the marked-up `df` and the `citations` actually
#'   referenced, in order of first appearance.
#' @noRd
.apply_citation_markers <- function(result, parsed) {
  empty <- list(df = result, citations = list())

  keys <- parsed[["citation"]]
  bib <- attr(parsed, "tabulergm_citations")
  if (is.null(keys) || length(bib) == 0L) {
    return(empty)
  }

  has_key <- !is.na(keys) & nzchar(keys)
  if (!any(has_key)) {
    return(empty)
  }

  target <- if ("description" %in% names(result)) "description" else "term"
  used <- character(0)

  for (i in which(has_key)) {
    row_keys <- trimws(strsplit(keys[[i]], ",", fixed = TRUE)[[1L]])
    row_keys <- row_keys[nzchar(row_keys)]
    if (length(row_keys) == 0L) next

    column <- target
    if (!identical(column, "term")) {
      value <- result[[column]][[i]]
      if (is.na(value) || !nzchar(trimws(value))) column <- "term"
    }

    value <- result[[column]][[i]]
    if (is.na(value)) value <- ""

    result[[column]][[i]] <- paste0(
      trimws(value), " (", paste(row_keys, collapse = "; "), ")"
    )
    used <- c(used, row_keys)
  }

  used <- unique(used)
  citations <- Filter(function(e) e[["key"]] %in% used, bib)

  list(df = result, citations = citations)
}


# ---- Internal Helpers: Output Formatting ----

#' Pre-process math and figure columns for formatted output
#'
#' For `"markdown"` and `"html"` formats:
#' * `math` values are wrapped in output-specific delimiters: `$$...$$` for
#'   HTML output and `$...$` for Markdown output.
#' * `figure` file-paths are converted to output-specific image markup:
#'   Markdown image syntax for Markdown output and `<img>` tags for HTML.
#'
#' @param df A data frame containing the table.
#' @param format One of `"data.frame"`, `"html"`, or `"markdown"`.
#' @param figures_dir Optional figure asset directory for Markdown output.
#' @param copy_figures Logical. Copy Markdown figures to `figures_dir` or the
#'   active knitr figure path?
#' @param terms Optional bare term names, one per row, used to name copied
#'   figure files when the `term` column carries citation markers.
#' @return A modified copy of `df`.
#' @noRd
.preprocess_columns <- function(
    df,
    format,
    figures_dir = NULL,
    copy_figures = TRUE,
    terms = NULL) {
  if (format == "data.frame") return(df)

  figures_dir <- .validate_figures_dir(figures_dir)
  df <- .escape_pvalue_html(df)

  # Math column: wrap non-NA values in display-math delimiters
  if ("math" %in% names(df)) {
    has_math <- !is.na(df[["math"]]) & nzchar(trimws(df[["math"]]))
    math_values <- trimws(df[["math"]][has_math])
    if (format == "html") {
      math_values <- vapply(
        math_values,
        .escape_math_html,
        FUN.VALUE = character(1)
      )
      df[["math"]][has_math] <- paste0("$$", math_values, "$$")
    } else {
      math_values <- vapply(
        math_values,
        .escape_math_markdown,
        FUN.VALUE = character(1)
      )
      df[["math"]][has_math] <- paste0("$", math_values, "$")
    }
  }

  # Figure column: convert file paths to <img> tags
  if ("figure" %in% names(df)) {
    if (format == "markdown" && isTRUE(copy_figures)) {
      df <- .copy_markdown_figures(df, figures_dir = figures_dir,
        terms = terms
      )
    }

    has_fig <- !is.na(df[["figure"]]) & nzchar(df[["figure"]])
    fig_src <- vapply(
      df[["figure"]][has_fig],
      .figure_src_for_format,
      FUN.VALUE = character(1),
      format = format
    )
    if (format == "markdown") {
      df[["figure"]][has_fig] <- sprintf(
        '![](%s){width=80px}',
        fig_src
      )
    } else {
      df[["figure"]][has_fig] <- sprintf(
        '<img src="%s" style="width:80px;max-width:100%%;" alt="term figure">',
        fig_src
      )
    }
    df[["figure"]][!has_fig] <- ""
  }

  df
}


#' Escape HTML-sensitive characters inside TeX math strings
#'
#' When table output is rendered with `escape = FALSE`, symbols like `<` and
#' `>` in TeX expressions can be interpreted as HTML and break MathJax parsing.
#' This helper preserves TeX while making the string safe for HTML contexts.
#'
#' @param x A TeX math string.
#' @return A string with HTML-sensitive characters escaped.
#' @noRd
.escape_math_html <- function(x) {
  x <- gsub("&", "&amp;", x, fixed = TRUE)
  x <- gsub("<", "&lt;", x, fixed = TRUE)
  gsub(">", "&gt;", x, fixed = TRUE)
}


#' Make TeX safe inside raw-HTML Markdown
#'
#' GitHub parses math delimiters inside raw HTML, but HTML entities within the
#' expression are escaped a second time before they reach its math renderer.
#' Express angle brackets as TeX commands so the raw HTML remains valid and the
#' math renderer receives TeX rather than `&lt;` or `&gt;`.
#'
#' @param x A TeX math string.
#' @return A TeX string without literal HTML angle brackets.
#' @noRd
.escape_math_raw_html_markdown <- function(x) {
  backslash <- intToUtf8(92L)
  x <- gsub("<", paste0(backslash, "lt{}"), x, fixed = TRUE)
  gsub(">", paste0(backslash, "gt{}"), x, fixed = TRUE)
}


#' Escape pipe-table delimiters inside TeX math strings
#'
#' `knitr::kable(format = "pipe")` converts literal vertical bars to the HTML
#' entity `&#124;` so they cannot be mistaken for table delimiters. That entity
#' is not valid inside TeX math. Replace bars with equivalent TeX delimiter
#' commands before passing the table to knitr.
#'
#' @param x A TeX math string.
#' @return A TeX string without literal vertical bars.
#' @noRd
.escape_math_markdown <- function(x) {
  x <- gsub("\\left|", "\\left\\lvert{}", x, fixed = TRUE)
  x <- gsub("\\right|", "\\right\\rvert{}", x, fixed = TRUE)
  gsub("|", "\\vert{}", x, fixed = TRUE)
}


#' Build an image source URL appropriate for output format
#'
#' For HTML output, local files are embedded as base64 data URIs so that
#' viewer pages remain self-contained and do not depend on external files.
#'
#' @param path Character path to an image file.
#' @param format One of `"data.frame"`, `"html"`, or `"markdown"`.
#' @return A character string suitable for an `<img src="...">` attribute.
#' @noRd
.figure_src_for_format <- function(path, format) {
  if (!nzchar(path) || !file.exists(path)) {
    return(path)
  }

  if (format != "html") {
    return(path)
  }

  ext <- tolower(tools::file_ext(path))
  mime <- switch(ext,
    png  = "image/png",
    jpg  = "image/jpeg",
    jpeg = "image/jpeg",
    gif  = "image/gif",
    svg  = "image/svg+xml",
    webp = "image/webp",
    "application/octet-stream"
  )

  encoded <- base64enc::base64encode(path)
  sprintf("data:%s;base64,%s", mime, encoded)
}


#' Validate an optional Markdown figure directory
#'
#' @param figures_dir `NULL` or a scalar character directory.
#' @return A normalized directory string or `NULL`.
#' @noRd
.validate_figures_dir <- function(figures_dir) {
  if (is.null(figures_dir)) {
    return(NULL)
  }

  if (!is.character(figures_dir) || length(figures_dir) != 1L ||
      is.na(figures_dir) || !nzchar(figures_dir)) {
    stop("'figures_dir' must be NULL or a non-empty character string.",
      call. = FALSE
    )
  }

  sub("/+$", "", .forward_slash_path(figures_dir))
}


#' Copy Markdown figures to a durable document-local path
#'
#' @param df A data frame containing a `figure` column.
#' @param figures_dir Optional user-specified output directory. When `NULL`,
#'   the active knitr figure path is used during non-interactive rendering.
#' @param terms Optional bare term names, one per row of `df`, used for the
#'   copied file names instead of the displayed `term` column.
#' @return A copy of `df` with `figure` paths rewritten when files are copied.
#' @noRd
.copy_markdown_figures <- function(df, figures_dir = NULL, terms = NULL) {
  # Normalized here as well as at specification time: this is the funnel
  # every figure-copying route passes through, and an unnormalized Windows
  # path reaching .manual_markdown_figure_target() resolves against the
  # working directory (#35).
  figures_dir <- .validate_figures_dir(figures_dir)

  figures <- as.character(df[["figure"]])
  has_figure <- !is.na(figures) & nzchar(figures) & file.exists(figures)

  if (!any(has_figure)) {
    return(df)
  }

  target <- .markdown_figure_target(figures_dir)
  if (is.null(target)) {
    return(df)
  }

  unique_sources <- unique(figures[has_figure])
  # File names come from the bare term names when given, so a citation
  # marker appended to the displayed term never leaks into them
  label_df <- if (is.null(terms)) df else data.frame(term = terms)
  destinations <- .build_markdown_figure_destinations(
    sources = unique_sources,
    df = label_df,
    figures = figures,
    target = target
  )

  dirs <- unique(dirname(destinations$absolute))
  missing_dirs <- dirs[!dir.exists(dirs)]
  if (length(missing_dirs) > 0L) {
    ok <- vapply(
      missing_dirs,
      dir.create,
      logical(1),
      recursive = TRUE,
      showWarnings = FALSE
    )
    if (!all(ok)) {
      stop(
        "Could not create figure directory: ",
        paste(missing_dirs[!ok], collapse = ", "),
        call. = FALSE
      )
    }
  }

  copied <- .copy_markdown_figure_files(destinations)
  if (!all(copied)) {
    failed <- destinations$source[!copied]
    stop("Could not copy figure file(s): ", paste(failed, collapse = ", "),
      call. = FALSE
    )
  }

  rewritten <- stats::setNames(destinations$relative, destinations$source)
  df[["figure"]][has_figure] <- unname(rewritten[figures[has_figure]])
  df
}


#' Determine where Markdown figures should be copied
#'
#' @param figures_dir Optional user-specified output directory.
#' @return A list describing a directory target or knitr figure-prefix target,
#'   or `NULL` when automatic copying should not happen.
#' @noRd
.markdown_figure_target <- function(figures_dir = NULL) {
  if (!is.null(figures_dir)) {
    return(.manual_markdown_figure_target(figures_dir))
  }

  .knitr_markdown_figure_target()
}


#' Build a target from a user-specified figure directory
#'
#' @param figures_dir Figure output directory.
#' @return A directory target list.
#' @noRd
.manual_markdown_figure_target <- function(figures_dir) {
  output_dir <- .knitr_output_dir(default = getwd())

  absolute_dir <- if (.is_absolute_path(figures_dir)) {
    figures_dir
  } else {
    file.path(output_dir, figures_dir)
  }

  list(
    type = "directory",
    relative = figures_dir,
    absolute = absolute_dir
  )
}


#' Build a target from the active knitr figure path
#'
#' When `fig.path` ends with `/` it denotes a directory (figures are placed
#' inside it) and a `"directory"` target is returned.  Otherwise the path is
#' treated as a filename prefix and a `"prefix"` target is returned.
#'
#' Using `file.path()` for directory-type targets avoids a Windows-specific
#' issue where `file.path()` strips the trailing `/` from path components,
#' which would cause `paste0()` to concatenate the directory name and filename
#' without a separator.
#'
#' @return A knitr target list, or `NULL` outside a document render.
#' @noRd
.knitr_markdown_figure_target <- function() {
  if (!.is_noninteractive_document_render()) {
    return(NULL)
  }

  fig_path <- knitr::opts_current$get("fig.path")
  if (!is.character(fig_path) || length(fig_path) != 1L ||
      is.na(fig_path) || !nzchar(fig_path)) {
    return(NULL)
  }

  fig_path <- .forward_slash_path(fig_path)
  output_dir <- .knitr_output_dir(default = getwd())

  if (endsWith(fig_path, "/")) {
    dir_path <- sub("/+$", "", fig_path)
    absolute_dir <- if (.is_absolute_path(dir_path)) {
      dir_path
    } else {
      file.path(output_dir, dir_path)
    }
    return(list(
      type = "directory",
      relative = dir_path,
      absolute = absolute_dir
    ))
  }

  absolute_prefix <- if (.is_absolute_path(fig_path)) {
    fig_path
  } else {
    file.path(output_dir, fig_path)
  }

  list(
    type = "prefix",
    relative = fig_path,
    absolute = absolute_prefix
  )
}


#' Detect a non-interactive knitr render used by Quarto or R Markdown
#'
#' @return `TRUE` when the current session appears to be rendering a document.
#' @noRd
.is_noninteractive_document_render <- function() {
  if (!requireNamespace("knitr", quietly = TRUE)) {
    return(FALSE)
  }

  pandoc_to <- knitr::opts_knit$get("rmarkdown.pandoc.to")
  output_dir <- knitr::opts_knit$get("output.dir")

  .has_scalar_value(pandoc_to) || .has_scalar_value(output_dir)
}


#' Get knitr's output directory
#'
#' @param default Directory to use when knitr has no output directory.
#' @return A scalar character directory.
#' @noRd
.knitr_output_dir <- function(default = getwd()) {
  output_dir <- knitr::opts_knit$get("output.dir")
  if (.has_scalar_value(output_dir)) {
    return(output_dir)
  }

  default
}


#' Build Markdown figure destination paths
#'
#' @param sources Unique source image paths.
#' @param df Source table.
#' @param figures Original `figure` column.
#' @param target Figure target list.
#' @return A data frame of source, absolute destination, and relative paths.
#' @noRd
.build_markdown_figure_destinations <- function(sources, df, figures, target) {
  used_stems <- character(0)
  absolute <- character(length(sources))
  relative <- character(length(sources))

  for (i in seq_along(sources)) {
    source <- sources[[i]]
    row_index <- match(source, figures)
    label <- if ("term" %in% names(df)) df[["term"]][[row_index]] else source
    stem <- .unique_file_stem(
      .sanitize_file_stem(label, fallback = paste0("figure-", i)),
      used_stems
    )
    used_stems <- c(used_stems, stem)

    ext <- tolower(tools::file_ext(source))
    if (!nzchar(ext)) {
      ext <- "png"
    }

    file_name <- paste0(stem, ".", ext)
    relative[[i]] <- .target_figure_path(target$relative, file_name,
      target$type
    )
    absolute[[i]] <- .target_figure_path(target$absolute, file_name,
      target$type
    )
  }

  data.frame(
    source = sources,
    absolute = absolute,
    relative = .forward_slash_path(relative),
    stringsAsFactors = FALSE
  )
}


#' Build a figure path for a target
#'
#' @param target Directory or prefix.
#' @param file_name Figure file name.
#' @param type Either `"directory"` or `"prefix"`.
#' @return A character path.
#' @noRd
.target_figure_path <- function(target, file_name, type) {
  if (identical(type, "directory")) {
    return(file.path(target, file_name))
  }

  paste0(target, file_name)
}


#' Copy Markdown figure files
#'
#' @param destinations Destination data frame.
#' @return Logical vector indicating copy success.
#' @noRd
.copy_markdown_figure_files <- function(destinations) {
  copied <- logical(nrow(destinations))

  for (i in seq_len(nrow(destinations))) {
    source <- destinations$source[[i]]
    absolute <- destinations$absolute[[i]]

    same_file <- file.exists(absolute) &&
      identical(
        normalizePath(source, winslash = "/", mustWork = TRUE),
        normalizePath(absolute, winslash = "/", mustWork = TRUE)
      )

    copied[[i]] <- same_file || file.copy(
      from = source,
      to = absolute,
      overwrite = TRUE
    )
  }

  copied
}


#' Test whether a value is a non-empty scalar character
#'
#' @param x Object to check.
#' @return Logical scalar.
#' @noRd
.has_scalar_value <- function(x) {
  is.character(x) && length(x) == 1L && !is.na(x) && nzchar(x)
}


#' Test whether a path is absolute
#'
#' Windows paths may use either separator, so the path is normalized to
#' forward slashes first. This also makes UNC paths (`\\server\share`)
#' register as absolute.
#'
#' @param path Character path.
#' @return Logical scalar.
#' @noRd
.is_absolute_path <- function(path) {
  grepl("^(/|[A-Za-z]:/)", .forward_slash_path(path))
}


#' Format a data frame as HTML, Markdown, or return as-is
#'
#' For `"html"` and `"markdown"`, the \pkg{knitr} package must be installed.
#' If it is not available, an error is raised.
#'
#' Math and figure columns are transformed to output-specific markup: HTML
#' output uses `$$...$$` math and `<img>` tags, while Markdown output uses
#' `$...$` math and Markdown image syntax.
#'
#' @param df A data frame to format.
#' @param format One of `"data.frame"`, `"html"`, or `"markdown"`.
#' @param figures_dir Optional figure asset directory for Markdown output.
#' @param citations A list of normalized citation entries referenced by the
#'   table. For `"data.frame"` output these are attached as the
#'   `"tabulergm_citations"` attribute so that [tabulergm_save()] can render
#'   the same footnotes.
#' @return The data frame (if `format = "data.frame"`) or a `knitr_kable`
#'   object.
#' @noRd
.format_output <- function(df, format, figures_dir = NULL,
                           citations = list(), spec = NULL,
                           display = NULL) {
  if (format == "data.frame") {
    return(.attach_table_spec(
      df, spec, citations = citations, table_class = "tabulergm_table"
    ))
  }

  if (!requireNamespace("knitr", quietly = TRUE)) {
    stop(
      sprintf(
        "The 'knitr' package is required for format = \"%s\". Install it with install.packages(\"knitr\").",
        format
      ),
      call. = FALSE
    )
  }

  if (!is.null(spec) && identical(spec$style, "name_over_formula")) {
    return(.format_name_over_formula(
      display, requested_format = format, figures_dir = figures_dir,
      citations = citations, spec = spec
    ))
  }

  notes <- .table_notes(
    if ("term" %in% names(df)) df[["term"]],
    spec$parsed
  )

  citation_notes <- .render_citation_notes(citations, format)

  df <- .preprocess_columns(df, format, figures_dir = figures_dir,
    terms = display$terms
  )

  knitr_format <- switch(format,
    html     = "html",
    markdown = "pipe"
  )

  out <- knitr::kable(df, format = knitr_format, row.names = FALSE,
    escape = FALSE, align = .kable_align(df)
  )
  .append_table_notes(out, notes, format, citation_notes, spec = spec)
}


#' Append drawing-convention notes and citations below a formatted table
#'
#' When the figures in the table use drawing conventions (attribute
#' colors, mixing colors, or bipartite shapes), an explanatory note is
#' appended after the table so that readers can interpret the drawings.
#' Citation footnotes follow, one line per reference, matching the `(key)`
#' markers shown next to the term descriptions.
#'
#' @param kable_obj A `knitr_kable` object.
#' @param notes Character vector of notes (possibly empty).
#' @param format Either `"html"` or `"markdown"`.
#' @param citation_notes Character vector of rendered citation lines
#'   (possibly empty).
#' @return The `knitr_kable` object, with notes appended when present.
#' @noRd
.append_table_notes <- function(kable_obj, notes, format,
                                citation_notes = character(0), spec = NULL) {
  if (length(notes) == 0L && length(citation_notes) == 0L) {
    return(.attach_table_spec(kable_obj, spec, table_class = "tabulergm_kable"))
  }

  lines <- as.character(kable_obj)

  if (format == "markdown") {
    if (length(notes) > 0L) {
      lines <- c(lines, "", paste0("*Note: ", paste(notes, collapse = " "), "*"))
    }
    if (length(citation_notes) > 0L) {
      lines <- c(lines, "", .markdown_note_block(citation_notes))
    }
  } else {
    if (length(notes) > 0L) {
      lines <- c(lines, sprintf(
        '<p class="tabulergm-note"><em>Note: %s</em></p>',
        paste(notes, collapse = " ")
      ))
    }
    if (length(citation_notes) > 0L) {
      lines <- c(lines, sprintf(
        '<p class="tabulergm-citations">%s</p>',
        paste(sprintf("<em>%s</em>", citation_notes), collapse = "<br>")
      ))
    }
  }

  out <- structure(lines, format = attr(kable_obj, "format"), class = "knitr_kable")
  .attach_table_spec(out, spec, table_class = "tabulergm_kable")
}

#' Render note lines as a single italic Markdown block
#'
#' Consecutive Markdown lines collapse into one paragraph, so every line
#' but the last gets the two trailing spaces that force a hard break.
#'
#' @param x Character vector of note lines.
#' @return A character vector ready to be emitted as Markdown.
#' @noRd
.markdown_note_block <- function(x) {
  out <- paste0("*", x, "*")
  if (length(out) > 1L) {
    out[-length(out)] <- paste0(out[-length(out)], "  ")
  }
  out
}


# ---- tabulergm_view: open table in viewer or browser ----

#' View an ERGM Table in the RStudio Viewer or System Browser
#'
#' Builds a self-contained HTML page containing the formatted ERGM table
#' (with MathJax for LaTeX math rendering) and opens it in the RStudio
#' viewer pane when available, falling back to [utils::browseURL()].
#'
#' @param object A fitted [ergm][ergm::ergm] object, an ERGM
#'   [formula][stats::formula], or a table returned by [tabulergm_table()].
#' @param ... Additional arguments passed to [tabulergm_table()].
#' @return Invisibly returns the path to the temporary HTML file.
#' @export
#' @seealso [tabulergm_table()]
#' @examples
#' library(ergm)
#' fit <- readRDS(system.file("fits", "fit_edges.rds", package = "tabulergm"))
#' tabulergm_view(fit)
#'
#' # Also works with a formula (shows term metadata only)
#' tabulergm_view(network ~ edges + triangle)
tabulergm_view <- function(object, ...) {
  UseMethod("tabulergm_view")
}

#' @describeIn tabulergm_view Method for fitted ergm objects.
#' @export
tabulergm_view.ergm <- function(object, ...) {
  tbl <- tabulergm_table(object, format = "html", ...)
  .open_html_viewer(tbl)
}

#' @describeIn tabulergm_view Method for formula objects.
#' @export
tabulergm_view.formula <- function(object, ...) {
  tbl <- tabulergm_table(object, format = "html", ...)
  .open_html_viewer(tbl)
}

#' @describeIn tabulergm_view Method for table data frames returned by
#'   [tabulergm_table()].
#' @export
tabulergm_view.tabulergm_table <- function(object, ...) {
  spec <- .table_spec_from(object)
  spec$format <- "html"
  .open_html_viewer(.render_table_spec(spec))
}

#' @describeIn tabulergm_view Method for formatted tables returned by
#'   [tabulergm_table()].
#' @export
tabulergm_view.tabulergm_kable <- function(object, ...) {
  spec <- .table_spec_from(object)
  spec$format <- "html"
  .open_html_viewer(.render_table_spec(spec))
}


#' Build a self-contained HTML document and open it in a viewer
#'
#' Wraps the supplied `knitr_kable` HTML table in a minimal HTML page that
#' loads MathJax from a CDN for LaTeX rendering, writes it to a temporary
#' file, and opens it.
#'
#' @param tbl A `knitr_kable` object (html format) or any character that
#'   can be coerced to a string.
#' @return Invisibly returns the path to the temporary HTML file.
#' @noRd
.open_html_viewer <- function(tbl) {
  html_table <- paste(as.character(tbl), collapse = "\n")

  html_content <- paste0(
    "<!DOCTYPE html>\n",
    "<html>\n<head>\n",
    "<meta charset=\"UTF-8\">\n",
    "<title>ERGM Table</title>\n",
    "<script src=\"https://cdn.jsdelivr.net/npm/mathjax@3/es5/tex-chtml.js\"></script>\n",
    "<style>\n",
    "body{font-family:sans-serif;margin:2em;}\n",
    "table{border-collapse:collapse;width:100%;}\n",
    "th,td{border:1px solid #ddd;padding:8px;text-align:left;vertical-align:middle;}\n",
    "th{background-color:#f2f2f2;}\n",
    "img{display:block;}\n",
    "</style>\n",
    "</head>\n<body>\n",
    html_table, "\n",
    "</body>\n</html>"
  )

  tmp_file <- tempfile(fileext = ".html")
  writeLines(html_content, tmp_file)

  if (!interactive()) {
    return(invisible(tmp_file))
  }

  if (requireNamespace("rstudioapi", quietly = TRUE) &&
        rstudioapi::isAvailable()) {
    rstudioapi::viewer(tmp_file)
  } else {
    utils::browseURL(tmp_file)
  }

  invisible(tmp_file)
}
