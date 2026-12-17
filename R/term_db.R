# ---- Term YAML Database Infrastructure ----
#
# Functions for reading term definitions (plot specifications and math
# equations) from YAML files stored in inst/terms/, drawing network
# figures, and caching the results.


# ---- Package-level plotting function storage ----

#' @noRd
.tabulergm_env <- new.env(parent = emptyenv())
.tabulergm_env$plotfun <- NULL
.tabulergm_env$plotfun_generation <- 0L


#' Default Plot Function for Term Figures
#'
#' Draws a network figure using [netplot::nplot()]. This is the default
#' plot function used by `tabulergm` when generating term figures.
#'
#' A plot function must accept the arguments `netobj`, `layout`, `vcolor`,
#' `ecolor`, `directed`, and `...`, and draw on the current graphics device.
#'
#' @param netobj A [network::network] object.
#' @param layout A two-column numeric matrix of node coordinates (x, y).
#' @param vcolor Character vector of vertex colors.
#' @param ecolor Character vector of edge colors.
#' @param directed Logical. Whether the network is directed.
#' @param vshape Character or numeric vector of vertex shapes, such as
#'   `"circle"`/`"square"` or polygon side counts.
#' @param vrotation Numeric vector of vertex rotations (in degrees).
#' @param vsize Numeric vector of vertex sizes.
#' @param elinetype Numeric or character vector of edge line types.
#' @param ... Additional arguments (currently unused).
#' @return Called for its side-effect of drawing a plot on the current
#'   graphics device. Returns invisibly.
#' @export
#' @seealso [tabulergm_set_plotfun()], [tabulergm_get_plotfun()]
#' @examples
#' # See the default implementation
#' tabulergm_default_plotfun
#'
#' # Use a custom plot function
#' my_plotfun <- function(netobj, layout, vcolor, ecolor, directed, vshape, vrotation, vsize, ...) {
#'   netplot::nplot(netobj, vertex.color = vcolor, edge.color = ecolor,
#'                  layout = layout)
#' }
#' old <- tabulergm_get_plotfun()
#' tabulergm_set_plotfun(my_plotfun)
#' # Restore the previous plot function
#' tabulergm_set_plotfun(old)
tabulergm_default_plotfun <- function(
  netobj,
  layout,
  vcolor,
  vshape,
  vrotation,
  ecolor,
  directed,
  vsize,
  elinetype,
  ...
  ) {

  # Figuring out the edge width
  ewidth <- network::get.edge.attribute(netobj, "weight")

  # Verifying nsides
  if (!length(vshape))
    vshape <- "circle"

  if (!length(vrotation))
    vrotation <- 0

  if (!length(vsize))
    vsize <- 1

  if (!length(elinetype))
    elinetype <- 'solid'
  
  p <- netplot::nplot(
    netobj,
    vertex.color      = vcolor,
    edge.color        = ecolor,
    edge.width        = ewidth,
    layout            = layout,
    vertex.size.range = c(.15, .25, 1),
    edge.line.breaks  = 1,
    vertex.nsides     = vshape,
    vertex.rot        = vrotation,
    vertex.label      = NA,
    edge.width.range  = c(10, 10),
    vertex.size       = vsize,
    edge.line.lty     = elinetype
  )
  print(p)
  invisible(NULL)
}


#' Set the Plot Function for Term Figures
#'
#' Replaces the current plot function used when drawing term figures.
#' The function must accept `netobj`, `layout`, `vcolor`, `ecolor`,
#' `directed`, and `...`. Setting a plot function invalidates previously
#' cached term figures, so subsequent renders use the new function.
#'
#' @param plotfun A function with signature
#'   `function(netobj, layout, vcolor, ecolor, directed, ...)`.
#' @return Invisibly returns the previous plot function.
#' @export
#' @seealso [tabulergm_default_plotfun()], [tabulergm_get_plotfun()]
#' @examples
#' my_plotfun <- function(netobj, layout, vcolor, ecolor, directed, ...) {
#'   netplot::nplot(netobj, vertex.color = vcolor, edge.color = ecolor,
#'                  layout = layout)
#' }
#' old <- tabulergm_get_plotfun()
#' tabulergm_set_plotfun(my_plotfun)
#' # Restore the previous plot function
#' tabulergm_set_plotfun(old)
tabulergm_set_plotfun <- function(plotfun) {
  if (!is.function(plotfun)) {
    stop("'plotfun' must be a function.", call. = FALSE)
  }
  old <- .tabulergm_env$plotfun
  .tabulergm_env$plotfun <- plotfun
  # Start a new figure-cache generation so figures cached for the
  # previous plot function are never reused for this one (see
  # .get_cached_figure()).
  .tabulergm_env$plotfun_generation <- .tabulergm_env$plotfun_generation + 1L
  invisible(old)
}


#' Get the Current Plot Function
#'
#' Returns the function currently used to draw term figures.
#' If no custom function has been set, returns
#' [tabulergm_default_plotfun()].
#'
#' @return A function (the active plot function).
#' @export
#' @seealso [tabulergm_default_plotfun()], [tabulergm_set_plotfun()]
tabulergm_get_plotfun <- function() {
  if (is.null(.tabulergm_env$plotfun)) {
    .tabulergm_env$plotfun <- tabulergm_default_plotfun
  }
  .tabulergm_env$plotfun
}


# ---- YAML file lookup ----

#' Find the YAML file for a given term
#'
#' Searches in the package's `inst/terms/` directory for a YAML file
#' matching `[term_name].(directed|undirected).yml`. When `directed` is
#' `NULL`, tries undirected first, then directed.
#'
#' @param term_name A single term name (character).
#' @param directed Logical or `NULL`. If `NULL`, tries both.
#' @return The file path to the YAML file, or `NULL` if not found.
#' @noRd
.find_term_yml <- function(term_name, directed = NULL) {
  # Strip offset() wrapper
  clean_name <- sub("^offset\\((.*)\\)$", "\\1", term_name)

  terms_dir <- system.file("terms", package = "tabulergm")
  if (terms_dir == "") return(NULL)

  if (!is.null(directed)) {
    dir_str <- if (directed) "directed" else "undirected"
    path <- file.path(terms_dir, paste0(clean_name, ".", dir_str, ".yml"))
    if (file.exists(path)) return(path)
    return(NULL)
  }

  # Try both: undirected first (more common in practice)
  for (dir_str in c("undirected", "directed")) {
    path <- file.path(terms_dir, paste0(clean_name, ".", dir_str, ".yml"))
    if (file.exists(path)) return(path)
  }

  NULL
}


# ---- YAML data reading ----

#' Read term data from a YAML file
#'
#' Reads a term's YAML file and returns its metadata. `title`,
#' `description`, and `citation` are optional: when a file omits them the
#' corresponding element is `NA` (or an empty list for citations), and the
#' caller falls back to the `ergm` term database. The figure is drawn using
#' the active plot function (see [tabulergm_get_plotfun()]) and cached based
#' on the resolved plot specification, the active plot function, and
#' directedness.
#'
#' @param term_name A single term name (character).
#' @param directed Logical or `NULL`.
#' @return A named list with elements `title`, `description`, `math`,
#'   `figure`, and `citation`.
#' @noRd
.get_term_yml_data <- function(term_name, directed = NULL) {
  yml_path <- .find_term_yml(term_name, directed)

  empty <- list(
    title       = NA_character_,
    description = NA_character_,
    math        = NA_character_,
    figure      = NA_character_,
    citation    = list()
  )

  if (is.null(yml_path)) {
    return(empty)
  }

  yml_data <- .read_term_yml(yml_path)

  out <- empty
  out$title       <- .yml_text(yml_data$title)
  out$description <- .yml_text(yml_data$description)
  out$math        <- if (!is.null(yml_data$math)) {
    trimws(yml_data$math)
  } else {
    NA_character_
  }

  out$citation <- tryCatch(
    .normalize_citations(yml_data$citation),
    error = function(e) {
      warning(
        sprintf(
          "Ignoring malformed 'citation' entry in %s: %s",
          basename(yml_path), conditionMessage(e)
        ),
        call. = FALSE
      )
      list()
    }
  )

  if (!is.null(yml_data$plot)) {
    is_directed <- grepl("\\.directed\\.yml$", yml_path)
    out$figure <- .get_cached_figure(yml_data$plot, is_directed)
  }

  out
}

#' Read a term YAML file, resolving aliases
#'
#' A file with an `alias: <term>` entry reuses `<term>`'s YAML file of the
#' same directedness. Every other entry in the alias file overrides the
#' target's: `plot` is merged field by field, and any other entry replaces
#' the target's entry of the same name. Aliases may chain.
#'
#' @param yml_path Path to the YAML file.
#' @param seen Paths already visited, used to detect alias cycles.
#' @return The parsed (and resolved) YAML data as a list.
#' @noRd
.read_term_yml <- function(yml_path, seen = character(0)) {
  # YAML 1.1 treats bare 'y', 'n', 'yes', 'no' as booleans.  Identity
  # handlers keep them as literal strings so 'y' layout keys parse correctly.
  yml_data <- yaml::read_yaml(yml_path, handlers = list(
    "bool#yes" = function(x) x,
    "bool#no"  = function(x) x
  ))

  alias <- yml_data$alias
  if (is.null(alias)) return(yml_data)

  seen <- c(seen, normalizePath(yml_path))
  dir_str <- if (grepl("\\.directed\\.yml$", yml_path)) "directed" else "undirected"
  target <- file.path(dirname(yml_path), paste0(alias, ".", dir_str, ".yml"))
  if (!file.exists(target)) {
    stop(sprintf("%s is an alias of '%s', but %s does not exist.",
      basename(yml_path), alias, basename(target)), call. = FALSE)
  }
  if (normalizePath(target) %in% seen) {
    stop(sprintf("Alias cycle detected at %s.", basename(yml_path)),
      call. = FALSE)
  }

  out <- .read_term_yml(target, seen)
  for (key in setdiff(names(yml_data), "alias")) {
    if (identical(key, "plot") && is.list(out$plot)) {
      out$plot[names(yml_data$plot)] <- yml_data$plot
    } else {
      out[[key]] <- yml_data[[key]]
    }
  }
  out
}

#' Read an optional free-text YAML field
#'
#' Collapses internal whitespace so that block scalars written across
#' several lines render as a single paragraph in a table cell.
#'
#' @param x The raw YAML value, possibly `NULL`.
#' @return A character scalar, or `NA_character_` when absent or empty.
#' @noRd
.yml_text <- function(x) {
  if (is.null(x)) return(NA_character_)
  x <- paste(as.character(x), collapse = " ")
  x <- trimws(gsub("[[:space:]]+", " ", x))
  if (!nzchar(x)) NA_character_ else x
}


# ---- Drawing-convention notes ----

# Hex value used to draw "teal" mixing nodes (not a named R color).
.tabulergm_teal <- "#008080"

#' Collect drawing-convention flags for a set of terms
#'
#' Reads the plot specification of every term's YAML file and reports
#' which drawing conventions the figures use: `orange` (a focal node
#' attribute, without teal in the same drawing), `teal` (mixing between
#' two attribute values), and `bipartite` (square first-mode nodes).
#'
#' @param term_names Character vector of term names (possibly with `NA`s).
#' @return A named logical vector with elements `orange`, `teal`, and
#'   `bipartite`.
#' @noRd
.term_drawing_flags <- function(term_names) {
  flags <- c(orange = FALSE, teal = FALSE, bipartite = FALSE)

  for (tn in unique(term_names[!is.na(term_names)])) {
    yml_path <- .find_term_yml(tn, directed = NULL)
    if (is.null(yml_path)) next

    plot_data <- .read_term_yml(yml_path)$plot
    if (is.null(plot_data)) next

    vcolor <- tolower(as.character(plot_data$vcolor))
    vshape <- tolower(as.character(plot_data$vshape))

    has_teal <- any(vcolor %in% c("teal", tolower(.tabulergm_teal)))
    if (has_teal) flags[["teal"]] <- TRUE
    if (any(vcolor == "orange") && !has_teal) flags[["orange"]] <- TRUE
    if (any(vshape == "square")) flags[["bipartite"]] <- TRUE
  }

  flags
}

#' Build explanatory notes for the drawing conventions used in a table
#'
#' @param term_names Character vector of term names shown in the table.
#' @return A character vector of notes (possibly empty).
#' @noRd
.term_drawing_notes <- function(term_names) {
  flags <- .term_drawing_flags(term_names)
  notes <- character(0)

  if (flags[["orange"]]) {
    notes <- c(notes,
      "Orange nodes indicate nodes with a focal attribute.")
  }
  if (flags[["teal"]]) {
    notes <- c(notes,
      paste(
        "Orange and teal nodes represent nodes with different values",
        "of the focal attribute."
      ))
  }
  if (flags[["bipartite"]]) {
    notes <- c(notes,
      paste(
        "Square nodes represent nodes in the first mode and circle",
        "nodes in the second mode."
      ))
  }

  notes
}


#' Build every note shown below a table
#'
#' Combines the note on egocentric estimation (when the parsed table comes
#' from an `ergm.ego` fit or an egocentric formula) with the
#' drawing-convention notes.
#'
#' @param term_names Character vector of term names shown in the table.
#' @param parsed The parsed table, possibly carrying a
#'   `"tabulergm_egocentric"` attribute, or `NULL`.
#' @return A character vector of notes (possibly empty).
#' @noRd
.table_notes <- function(term_names, parsed = NULL) {
  c(
    .egocentric_note(attr(parsed, "tabulergm_egocentric", exact = TRUE)),
    .term_drawing_notes(term_names)
  )
}

#' Describe egocentric estimation in a table note
#'
#' @param info The `"tabulergm_egocentric"` attribute of a parsed table:
#'   `NULL`, or a list with `fitted` and, for fitted models, `popsize`.
#' @return A single note, or `character(0)` when `info` is `NULL`.
#' @noRd
.egocentric_note <- function(info) {
  if (is.null(info)) return(character(0))

  if (!isTRUE(info[["fitted"]])) {
    return("Model specified for egocentrically sampled data (ergm.ego).")
  }

  popsize <- info[["popsize"]]
  scale <- if (is.null(popsize) || is.na(popsize)) {
    "estimates are scaled by network size"
  } else if (popsize == 1) {
    "estimates are per capita"
  } else {
    sprintf(
      "estimates are scaled to a population of %s nodes",
      format(popsize, big.mark = ",", scientific = FALSE, trim = TRUE)
    )
  }

  paste0(
    "Estimated from egocentrically sampled data with ergm.ego; ", scale,
    ", and the network-size adjustment offset is not shown."
  )
}


# ---- Figure caching ----

#' Get a cached figure or draw a new one
#'
#' Builds a cache key from the MD5 hash of the YAML file, a hash of the
#' active plot function's source, the plot-function generation counter
#' (bumped by [tabulergm_set_plotfun()]), and the directedness flag, then
#' checks whether a corresponding PNG already exists under [tempdir()].
#' If it does, returns its path; otherwise draws a new figure and caches
#' it. Keying on the plot function ensures that [tabulergm_set_plotfun()]
#' takes effect even for figures already rendered with a different
#' function; the generation counter additionally invalidates cached
#' figures for closures whose source is identical but whose captured
#' data differ.
#'
#' @param plot_data List with plot specifications (`edgelist`, `vcolor`,
#'   `ecolor`, `layout`).
#' @param directed Logical. Whether the network is directed.
#' @return Path to the cached PNG file, or `NA_character_` on failure.
#' @noRd
.get_cached_figure <- function(plot_data, directed) {
  key <- paste(
    .object_hash(plot_data),
    .plotfun_hash(tabulergm_get_plotfun()),
    .tabulergm_env$plotfun_generation,
    if (directed) "directed" else "undirected",
    sep = "-"
  )
  cache_path <- file.path(tempdir(), paste0("tabulergm-", key, ".png"))

  if (file.exists(cache_path)) {
    return(cache_path)
  }

  .draw_term_figure(plot_data, directed, cache_path)
}

#' Hash a plot function's source for use in figure cache keys
#'
#' Hashes the deparsed function (formals and body). Uses
#' [tools::md5sum()] on a temporary file to avoid a dependency on a
#' hashing package. Closures that differ only in captured data hash
#' identically; the generation counter bumped by
#' [tabulergm_set_plotfun()] keeps their cache entries separate.
#'
#' @param plotfun A function.
#' @return A 32-character MD5 string.
#' @noRd
.plotfun_hash <- function(plotfun) .object_hash(plotfun)

.object_hash <- function(x) {
  tf <- tempfile()
  on.exit(unlink(tf), add = TRUE)
  writeLines(deparse(x), tf)
  unname(tools::md5sum(tf))
}


# ---- Figure drawing ----

#' Draw a network figure from plot specifications
#'
#' Creates a [network::network] object from the edgelist, prepares
#' colours and layout, and delegates drawing to the active plot function
#' (see [tabulergm_get_plotfun()]).
#'
#' @param plot_data List with `edgelist`, `vcolor`, `ecolor`, and
#'   optionally `layout`.
#' @param directed Logical. Whether the network is directed.
#' @param outfile Character. Path for the output PNG file.
#' @return Path to the PNG file, or `NA_character_` when the finished figure
#'   could not be moved into place. Errors raised by the plot function
#'   propagate to the caller, and no partial figure is left in the cache.
#' @noRd
.draw_term_figure <- function(plot_data, directed, outfile) {
  plotfun <- tabulergm_get_plotfun()

  edges   <- .parse_plot_edgelist(plot_data$edgelist)
  nodes   <- unique(c(edges[, "from"], edges[, "to"], attr(edges, "isolates")))
  n_nodes <- length(nodes)
  n_edges <- nrow(edges)

  nw <- network::network.initialize(n_nodes, directed = directed)
  for (i in seq_len(n_edges)) {
    from_idx <- match(edges[i, "from"], nodes)
    to_idx   <- match(edges[i, "to"], nodes)
    network::add.edge(nw, from_idx, to_idx)
  }
  network::set.edge.attribute(nw, "weight", 1)

  # Vertex colours
  vcolor <- plot_data$vcolor
  if (is.null(vcolor)) vcolor <- rep("black", n_nodes)
  if (length(vcolor) == 1L) vcolor <- rep(vcolor, n_nodes)

  # Edge colours
  ecolor <- plot_data$ecolor
  if (is.null(ecolor)) ecolor <- rep("black", n_edges)
  if (length(ecolor) == 1L) ecolor <- rep(ecolor, n_edges)

  # Layout (optional x/y coordinates)
  layout <- NULL
  if (!is.null(plot_data$layout)) {
    x <- as.numeric(plot_data$layout$x)
    y <- as.numeric(plot_data$layout$y)
    layout <- cbind(x, y)
  }

  # Other params
  vshape    <- plot_data$vshape
  vrotation <- plot_data$vrotation
  vsize     <- plot_data$vsize
  elinetype <- plot_data$elinetype
  if (!length(elinetype)) elinetype <- rep("solid", n_edges)
  if (length(elinetype) != n_edges) {
    elinetype <- rep(elinetype, length.out = n_edges)
  }

  # netplot draws edges in as.edgelist() order (sorted tail/head, with
  # undirected pairs normalized), not insertion order. Permute the
  # per-edge attributes so YAML vectors follow the edgelist as written.
  if (n_edges > 1L) {
    perm <- .edge_draw_order(nw, edges, nodes, directed)
    ecolor    <- ecolor[perm]
    elinetype <- elinetype[perm]
  }

  # Adding transparent nodes to ensure we cover enough space for the layout
  if (!is.null(layout)) {

    r <- cbind(
      x = range(layout[, "x"]),
      y = range(layout[, "y"])
    )

    # Expanding by 5% each side to avoid clipping
    x_expansion <- 0.1 * diff(r[, "x"])
    y_expansion <- 0.1 * diff(r[, "y"])

    # Checking minimum
    if (x_expansion == 0) x_expansion <- y_expansion
    if (y_expansion == 0) y_expansion <- x_expansion

    r[, "x"] <- r[, "x"] + c(-x_expansion, x_expansion)
    r[, "y"] <- r[, "y"] + c(-y_expansion, y_expansion)

    layout <- rbind(layout, r)

    # Adding the transparent nodes to the network object
    nw <- network::add.vertices(nw, 2)
    vcolor <- c(vcolor, "transparent", "transparent")

    # Adding a single transparent edge between the
    # two transparent nodes so that the edge-size
    # scales properly
    nw <- network::add.edge(nw, n_nodes + 1, n_nodes + 2)

    ecolor <- c(ecolor, "transparent")
    elinetype <- c(elinetype, elinetype[1L])
    network::set.edge.attribute(nw, "weight", .5, e = n_edges + 1)

    # Adding the rotation parameter and shape
    # parameter for the transparent nodes
    if (length(vshape) > 1)
      vshape <- c(vshape, vshape[1], vshape[1])
    
    if (length(vrotation) > 1)
      vrotation <- c(vrotation, vrotation[1], vrotation[1])

    if (length(vsize) > 1)
      vsize <- c(vsize, vsize[1], vsize[1])
    
  }

  

  # Draw into a temporary file and move it into place only once the plot
  # function has returned. Drawing straight into `outfile` would leave a
  # blank-but-valid PNG behind whenever the plot function errors or the user
  # interrupts, and .get_cached_figure() would then serve that blank image
  # for the rest of the session.
  tmpfile <- tempfile(fileext = ".png")
  on.exit(unlink(tmpfile), add = TRUE)

  grDevices::png(tmpfile, width = 400, height = 400, bg = "transparent")
  drawing <- TRUE
  on.exit(if (drawing) grDevices::dev.off(), add = TRUE, after = FALSE)
  grid::grid.newpage()

  plotfun(
    netobj    = nw,
    layout    = layout,
    vcolor    = vcolor,
    ecolor    = ecolor,
    directed  = directed,
    vshape    = vshape,
    vrotation = vrotation,
    vsize     = vsize,
    elinetype = elinetype
  )

  grDevices::dev.off()
  drawing <- FALSE

  # file.rename() fails across file systems; fall back to copying.
  if (!file.rename(tmpfile, outfile) &&
        !file.copy(tmpfile, outfile, overwrite = TRUE)) {
    return(NA_character_)
  }

  outfile
}


# ---- Edge drawing order ----

#' Map edgelist insertion order to netplot's drawing order
#'
#' [netplot::nplot()] receives edges via [network::as.edgelist()], which
#' sorts them by tail then head index (normalizing undirected pairs to
#' (min, max)). Per-edge attributes supplied in YAML insertion order must
#' therefore be permuted before drawing.
#'
#' @param nw The [network::network] object with the edges added.
#' @param edges Two-column character matrix of edges in insertion order.
#' @param nodes Character vector of node labels in index order.
#' @param directed Logical. Whether the network is directed.
#' @return An integer vector `perm` such that `attr[perm]` is in drawing
#'   order.
#' @noRd
.edge_draw_order <- function(nw, edges, nodes, directed) {
  drawn <- network::as.edgelist(nw)

  ins_tail <- match(edges[, "from"], nodes)
  ins_head <- match(edges[, "to"], nodes)

  if (directed) {
    key_ins   <- paste(ins_tail, ins_head)
    key_drawn <- paste(drawn[, 1], drawn[, 2])
  } else {
    key_ins <- paste(pmin(ins_tail, ins_head), pmax(ins_tail, ins_head))
    key_drawn <- paste(
      pmin(drawn[, 1], drawn[, 2]),
      pmax(drawn[, 1], drawn[, 2])
    )
  }

  match(key_drawn, key_ins)
}


# ---- Edgelist parsing ----

#' Parse a plot edgelist string into an edge matrix
#'
#' Converts a string like `"0->1->2->0"` into a two-column character
#' matrix of edges: each consecutive pair of nodes connected by `"->"`
#' becomes one row. Comma-separated segments are also supported, e.g.
#' `"0->1, 2->1"`. A segment holding a single node id (e.g. `"1->2, 0"`)
#' declares an isolated node.
#'
#' @param edgelist_str A character string with nodes separated by `"->"`.
#'   Multiple edge chains can be separated by commas.
#' @return A two-column character matrix with columns `from` and `to`. Node
#'   ids declared as isolates (and not used by any edge) are stored in its
#'   `"isolates"` attribute.
#' @noRd
.parse_plot_edgelist <- function(edgelist_str) {
  # Split on comma to support "0->1, 2->1" format
  segments <- strsplit(edgelist_str, ",", fixed = TRUE)[[1L]]
  segments <- trimws(segments)

  all_edges <- list()
  isolates  <- character(0)
  for (seg in segments) {
    nodes <- strsplit(seg, "->", fixed = TRUE)[[1L]]
    nodes <- trimws(nodes)
    n <- length(nodes)

    if (n == 1L && nzchar(nodes)) {
      isolates <- c(isolates, nodes)
      next
    }

    if (n < 2L || any(!nzchar(nodes))) {
      stop(
        "Each edgelist segment must be a single node id or a chain of ",
        "nodes separated by '->'.",
        call. = FALSE
      )
    }

    from <- nodes[seq_len(n - 1L)]
    to   <- nodes[seq.int(2L, n)]

    all_edges[[length(all_edges) + 1L]] <- cbind(from = from, to = to)
  }

  if (length(all_edges) == 0L) {
    stop("The edgelist must contain at least one edge.", call. = FALSE)
  }

  edges <- do.call(rbind, all_edges)
  isolates <- setdiff(unique(isolates), c(edges[, "from"], edges[, "to"]))
  if (length(isolates)) attr(edges, "isolates") <- isolates
  edges
}


# ---- Citations ----

# Identifier fields recognized in a YAML `citation:` entry, in display order.
.tabulergm_citation_ids <- c("doi", "arxiv", "pmid", "url")

# Field names a single citation entry may carry.
.tabulergm_citation_fields <- c("key", "text", .tabulergm_citation_ids)


#' Render a citation identifier as human-readable text
#'
#' @param field One of `"doi"`, `"arxiv"`, `"pmid"`, `"url"`.
#' @param value The identifier value.
#' @return A character scalar such as `"doi:10.1016/j.socnet.2006.08.002"`.
#' @noRd
.citation_id_label <- function(field, value) {
  switch(field,
    doi   = paste0("doi:", value),
    arxiv = paste0("arXiv:", sub("^arxiv:", "", value, ignore.case = TRUE)),
    pmid  = paste0("PMID:", sub("^pmid:", "", value, ignore.case = TRUE)),
    value
  )
}

#' Build a resolvable URL for a citation identifier
#'
#' @param field One of `"doi"`, `"arxiv"`, `"pmid"`, `"url"`.
#' @param value The identifier value.
#' @return A character scalar URL.
#' @noRd
.citation_id_url <- function(field, value) {
  switch(field,
    doi   = paste0("https://doi.org/", value),
    arxiv = paste0(
      "https://arxiv.org/abs/",
      sub("^arxiv:", "", value, ignore.case = TRUE)
    ),
    pmid  = paste0(
      "https://pubmed.ncbi.nlm.nih.gov/",
      sub("^pmid:", "", value, ignore.case = TRUE), "/"
    ),
    value
  )
}

#' Test whether a list looks like a single citation entry
#'
#' A list of entries (`citation:` holding several references) is
#' distinguished from a single entry by its names: a single entry uses only
#' the recognized field names, while a list of entries is unnamed.
#'
#' @param x A list.
#' @return Logical scalar.
#' @noRd
.is_citation_entry <- function(x) {
  nms <- names(x)
  length(nms) > 0L && all(nzchar(nms)) && all(nms %in% .tabulergm_citation_fields)
}

#' Coerce one citation entry into normalized form
#'
#' @param e A list with any of `key`, `text`, `doi`, `arxiv`, `pmid`, `url`.
#' @return A list with elements `key`, `text`, and `ids` (a list of
#'   `label`/`url` pairs), or `NULL` when the entry carries nothing usable.
#' @noRd
.citation_entry <- function(e) {
  if (!is.list(e) || is.null(names(e))) return(NULL)

  ids <- list()
  for (field in .tabulergm_citation_ids) {
    value <- e[[field]]
    if (is.null(value)) next
    value <- trimws(as.character(value)[[1L]])
    if (is.na(value) || !nzchar(value)) next
    ids[[length(ids) + 1L]] <- list(
      label = .citation_id_label(field, value),
      url   = .citation_id_url(field, value)
    )
  }

  key <- e[["key"]]
  key <- if (is.null(key)) NA_character_ else trimws(as.character(key)[[1L]])
  if (is.na(key) || !nzchar(key)) {
    key <- if (length(ids) > 0L) ids[[1L]][["label"]] else NA_character_
  }
  if (is.na(key)) return(NULL)

  text <- e[["text"]]
  text <- if (is.null(text)) {
    ""
  } else {
    trimws(gsub("[[:space:]]+", " ", paste(as.character(text), collapse = " ")))
  }

  list(key = key, text = text, ids = ids)
}

#' Coerce a bare citation string into normalized form
#'
#' Accepts either a plain key (`"hunter2007"`), a prefixed identifier
#' (`"doi:10.1016/j.socnet.2006.08.002"`), or a URL.
#'
#' @param s A character scalar.
#' @return A normalized citation entry, or `NULL`.
#' @noRd
.citation_from_string <- function(s) {
  s <- trimws(as.character(s)[[1L]])
  if (is.na(s) || !nzchar(s)) return(NULL)

  for (field in .tabulergm_citation_ids) {
    if (startsWith(tolower(s), paste0(field, ":"))) {
      value <- sub("^[^:]+:", "", s)
      entry <- list(key = value)
      entry[[field]] <- value
      return(.citation_entry(entry))
    }
  }

  if (grepl("^https?://", s, ignore.case = TRUE)) {
    return(.citation_entry(list(key = s, url = s)))
  }

  .citation_entry(list(key = s))
}

#' Normalize the `citation` field of a term definition
#'
#' Accepts a bare string, a character vector, a single entry list, or a list
#' of entry lists, and returns a list of normalized entries.
#'
#' @param x The raw `citation` value from YAML or from an override.
#' @return A list of normalized citation entries (possibly empty).
#' @noRd
.normalize_citations <- function(x) {
  if (is.null(x) || (length(x) == 1L && !is.list(x) && is.na(x))) {
    return(list())
  }

  if (is.character(x)) {
    return(Filter(Negate(is.null), lapply(unname(x), .citation_from_string)))
  }

  if (!is.list(x)) {
    stop(
      "'citation' must be a string or a list of citation entries.",
      call. = FALSE
    )
  }

  entries <- if (.is_citation_entry(x)) list(x) else x

  normalized <- lapply(entries, function(e) {
    if (is.character(e)) .citation_from_string(e) else .citation_entry(e)
  })

  Filter(Negate(is.null), normalized)
}

#' Collapse citation entries into a bibliography keyed by citation key
#'
#' @param entry_lists A list whose elements are lists of normalized entries.
#' @return A list of unique entries, in first-seen order.
#' @noRd
.citation_bibliography <- function(entry_lists) {
  bib <- list()
  seen <- character(0)

  for (entries in entry_lists) {
    for (e in entries) {
      if (e[["key"]] %in% seen) next
      seen <- c(seen, e[["key"]])
      bib[[length(bib) + 1L]] <- e
    }
  }

  bib
}

#' Format one citation identifier for a given output format
#'
#' @param id A list with `label` and `url`.
#' @param format One of `"html"`, `"markdown"`, or `"latex"`.
#' @return A character scalar.
#' @noRd
.format_citation_id <- function(id, format) {
  switch(format,
    html = sprintf(
      '<a href="%s">%s</a>',
      .escape_html_text(id[["url"]]),
      .escape_html_text(id[["label"]])
    ),
    markdown = sprintf("[%s](%s)", id[["label"]], id[["url"]]),
    id[["label"]]
  )
}

#' Build footnote lines for a bibliography
#'
#' Each line reads `[key] text identifier(s)`, mirroring the marker
#' appended next to the term description.
#'
#' @param bib A list of normalized citation entries.
#' @param format One of `"html"`, `"markdown"`, or `"latex"`.
#' @return A character vector of footnote lines (possibly empty).
#' @noRd
.render_citation_notes <- function(bib, format) {
  if (length(bib) == 0L) return(character(0))

  vapply(bib, function(e) {
    parts <- character(0)
    if (nzchar(e[["text"]])) {
      parts <- c(parts, switch(format,
        html  = .escape_html_text(e[["text"]]),
        latex = .escape_latex_text(e[["text"]]),
        e[["text"]]
      ))
    }
    if (length(e[["ids"]]) > 0L) {
      parts <- c(parts, paste(
        vapply(e[["ids"]], .format_citation_id, character(1), format = format),
        collapse = " "
      ))
    }

    body <- paste(parts, collapse = " ")
    key <- switch(format,
      html     = .escape_html_text(e[["key"]]),
      markdown = .escape_markdown_brackets(e[["key"]]),
      latex    = .escape_latex_text(e[["key"]]),
      e[["key"]]
    )

    # Markdown reads a bare [key] as a shortcut reference link; escaping the
    # brackets keeps the marker literal regardless of the surrounding document.
    label <- if (identical(format, "markdown")) {
      sprintf("\\[%s\\]", key)
    } else {
      sprintf("[%s]", key)
    }

    if (!nzchar(body)) label else paste(label, body)
  }, character(1), USE.NAMES = FALSE)
}

#' Escape HTML-sensitive characters in plain text
#' @param x A character vector.
#' @return The escaped vector.
#' @noRd
.escape_html_text <- function(x) {
  x <- gsub("&", "&amp;", x, fixed = TRUE)
  x <- gsub("<", "&lt;", x, fixed = TRUE)
  x <- gsub(">", "&gt;", x, fixed = TRUE)
  gsub("\"", "&quot;", x, fixed = TRUE)
}

#' Escape square brackets so Markdown does not read them as a reference link
#' @param x A character vector.
#' @return The escaped vector.
#' @noRd
.escape_markdown_brackets <- function(x) {
  x <- gsub("[", "\\[", x, fixed = TRUE)
  gsub("]", "\\]", x, fixed = TRUE)
}
