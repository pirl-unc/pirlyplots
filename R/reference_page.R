#' References page for a report PDF
#'
#' Copied 2026-11-16 from SingleCell_Pleural_Analysis (workflow/rscripts/helpers/reference_page.R), unchanged; that
#' project still holds its own copy until its session switches to this file. Usage: source(".../reference_page.R").
#' References page for a report PDF, built from the project's reference record (workflow/docs/references.md) at plot
#' time, so a report never carries its own copy of a citation (one canonical source per citation).
#' Selection follows the literature-references skill's citation-list rules: every entry with at least one current
#' bullet tagged with the report's area; a bullet reading "not used" (read but not used) or wholly superseded
#' ("Superseded YYYY-MM-DD", not "Superseded in part") does not count. Citations are listed alphabetically by key
#' (first author's family name + year), with the record's internal bookkeeping (PMID / PMCID, "DOI none checked")
#' removed (markdown italics are dropped at drawing time).
#' 
#' reference_page$load(record, area)   data.frame: key, citation, verified (TRUE when the record marks it verified);
#'                                      area may name several tags (an entry counts if any of them has a current bullet)
#' reference_page$page(refs, ...)       grob list: interpretation text (left half) and citations (right half)
#' reference_page$columns(left, right, ...)  grob list: any two titled columns of paragraphs (e.g. a summary page, or
#'                                      citations split over both halves); page() is columns() with citations on the right
#'
#' @format A list of functions: `load`, `page`, `columns`.
#' @export
reference_page <- local({

  # parse the record into one row per entry: key, citation text, verification flag, the "Used for" bullets
  parse_record <- function(record) {
    stopifnot(file.exists(record))
    lines <- readLines(record, encoding = "UTF-8", warn = FALSE)
    starts <- grep("^### ", lines)
    stopifnot(length(starts) > 0L)
    ends <- c(starts[-1] - 1L, length(lines))
    do.call(rbind, lapply(seq_along(starts), function(i) {
      body <- lines[ starts[i]:ends[i] ]
      # a field or bullet runs from its "- " line to the next line that is not an indented continuation
      item_at <- grep("^\\s*- ", body)
      item_end <- c(item_at[-1] - 1L, length(body))
      items <- vapply(seq_along(item_at), function(j)
        trimws(paste(trimws(body[ item_at[j]:item_end[j] ]), collapse = " ")), "")
      items <- sub("^- ", "", items)
      cit <- items[ startsWith(items, "**Citation:**") ]
      ver <- items[ startsWith(items, "**Verified:**") ]
      if (length(cit) != 1L) stop("reference entry without exactly one Citation field: ", body[1])
      data.frame(key      = sub("^### ", "", body[1]),
                 citation = trimws(sub("^\\*\\*Citation:\\*\\*", "", cit)),
                 verified = length(ver) == 1L && grepl("^\\*\\*Verified:\\*\\*\\s*(verified\\s*)?[0-9]{4}-", ver),
                 bullets  = I(list(items[ grepl("^\\[[A-Za-z_ -]+\\] [0-9]{4}-", items) ])),
                 stringsAsFactors = FALSE)
    }))
  }

  # entries with at least one current bullet tagged with any of the areas (a report spanning several analyses passes
  # several, e.g. c("DE", "GSEA"))
  load <- function(record, area) {
    stopifnot(is.character(area), length(area) >= 1L, all(nzchar(area)))
    rec <- parse_record(record)
    tag <- paste0("[", area, "] ")
    current <- vapply(rec$bullets, function(b) {
      b <- b[ Reduce(`|`, lapply(tag, function(t) startsWith(b, t))) ]
      b <- b[ !grepl("^\\[[^]]+\\] [0-9-]+: [^\u2014]*\u2014 not used", b) & !grepl("^\\[[^]]+\\] [0-9-]+: not used", b) ]
      b <- b[ !grepl("Superseded [0-9]{4}-", b) ]
      length(b) > 0L
    }, logical(1))
    if (!any(current)) stop("no current reference bullets tagged ", paste(tag, collapse = "/ "))
    out <- rec[ current, c("key", "citation", "verified") ]
    out$citation <- gsub("\\s*(PMID|PMCID|DOI none)[^.]*\\.", "", out$citation)       # record bookkeeping
    out$citation <- trimws(gsub("\\s+", " ", out$citation))
    # the report PDFs use the WinAnsi (CP1252) device encoding, which has no glyph for e.g. ů / ž (Bůžková): transliterate
    # only those characters, keeping every CP1252 one (é, ü, …) as written
    out$citation <- vapply(out$citation, function(x) {
      ch <- strsplit(x, "")[[1]]
      bad <- is.na(iconv(ch, "UTF-8", "CP1252"))
      ch[bad] <- iconv(ch[bad], "UTF-8", "ASCII//TRANSLIT")
      paste(ch, collapse = "")
    }, "", USE.NAMES = FALSE)
    out[ order(tolower(out$key)), , drop = FALSE ]
  }

  # one page, two columns of equal width, as a grob list drawn with grid::grid.newpage(); grid::grid.draw(). Each column
  # is a character vector of paragraphs (NULL leaves it empty) under its own title; a paragraph may open with a **bold
  # heading**, drawn on its own line; other markdown italics are dropped. exdent indents a paragraph's continuation
  # lines (4 for citations). Plain grid text wrapped by strwrap(), not gridtext: gridtext 0.1.5 wraps one word per
  # line after any inline tag, and its markdown pass turns URLs into <a> tags it cannot draw. Characters per line come
  # from the column width and font size (0.5 em, the mean glyph width of the default sans face). Heights are measured
  # on the open device, so call this after opening the PDF; a column that overflows the page stops the run.
  columns <- function(left, right, page_width_in, page_height_in, title_left = "", title_right = "", exdent_left = 0,
                      exdent_right = 0, size_pt = 11, margin_in = 0.4, lineheight = 1.2) {
    stopifnot(!is.null(left) || !is.null(right), page_width_in > 4 * margin_in)
    col_in  <- page_width_in / 2 - 2 * margin_in
    width_chars <- floor(col_in * 72 / (size_pt * 0.5))
    h_in <- function(g) grid::convertHeight(grid::grobHeight(g), "in", valueOnly = TRUE)
    gap_in <- 0.8 * size_pt * lineheight / 72
    column <- function(paras, title, x_in, exdent) {
      y <- page_height_in - margin_in
      grobs <- list(grid::textGrob(title, x = grid::unit(x_in, "in"), y = grid::unit(y, "in"), hjust = 0, vjust = 1,
                                   gp = grid::gpar(fontsize = 16, fontface = "bold")))
      # an empty title is measured as one capital, so the two columns' first paragraphs stay level
      title_h <- h_in(grid::textGrob(if (nzchar(title)) title else "X", gp = grid::gpar(fontsize = 16, fontface = "bold")))
      y <- y - title_h - 2 * gap_in
      for (p in paras) {
        head <- if (grepl("^\\*\\*[^*]+\\*\\*", p)) sub("^\\*\\*([^*]+)\\*\\*.*$", "\\1", p) else NULL
        body <- gsub("\\*", "", trimws(sub("^\\*\\*[^*]+\\*\\*", "", p)))
        if (!is.null(head)) {
          grobs[[ length(grobs) + 1L ]] <- grid::textGrob(head, x = grid::unit(x_in, "in"), y = grid::unit(y, "in"),
                                                         hjust = 0, vjust = 1, gp = grid::gpar(fontsize = size_pt, fontface = "bold"))
          y <- y - h_in(grobs[[ length(grobs) ]]) - 0.4 * gap_in
        }
        if (nzchar(body)) {
          lines <- strwrap(body, width = width_chars, exdent = exdent)
          grobs[[ length(grobs) + 1L ]] <- grid::textGrob(paste(lines, collapse = "\n"), x = grid::unit(x_in, "in"),
                                                         y = grid::unit(y, "in"), hjust = 0, vjust = 1,
                                                         gp = grid::gpar(fontsize = size_pt, lineheight = lineheight))
          y <- y - h_in(grobs[[ length(grobs) ]])
        }
        y <- y - gap_in
      }
      if (y < margin_in) stop("reference_page: the '", title, "' column runs past the bottom of the page")
      grobs
    }
    l <- if (is.null(left))  list() else column(left,  title_left,  margin_in, exdent_left)
    r <- if (is.null(right)) list() else column(right, title_right, page_width_in / 2 + margin_in, exdent_right)
    do.call(grid::gList, c(l, r))
  }

  # the report's interpretation text (discussion: paragraphs separated by "<br><br>"; NULL leaves the left column
  # empty) beside its citations, so citations wrap at half the page width either way
  page <- function(refs, page_width_in, page_height_in, discussion = NULL, title_refs = "References",
                   title_disc = "Reading These Results", size_pt = 11, margin_in = 0.4, lineheight = 1.2) {
    stopifnot(nrow(refs) > 0L)
    columns(left = if (is.null(discussion)) NULL else strsplit(discussion, "<br><br>", fixed = TRUE)[[1]],
            right = refs$citation, page_width_in = page_width_in, page_height_in = page_height_in,
            title_left = title_disc, title_right = title_refs, exdent_left = 0, exdent_right = 4,
            size_pt = size_pt, margin_in = margin_in, lineheight = lineheight)
  }

  list(load = load, page = page, columns = columns)
})
