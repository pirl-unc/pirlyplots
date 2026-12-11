#' Pages of fixed-size panels
#'
#' Lays out a variable number of plots as pages of fixed-size panels: every panel has the same plotted size on every
#' page, a page holds as many panels as fit inside the maximum page size (and inside `max_ncol` x `max_nrow`), and a
#' short last page keeps that panel size instead of stretching to fill the page.
#'
#' With `balance = TRUE` the panels are spread evenly over the fewest pages that hold them, and every page uses the
#' smallest grid within the limits that holds that share (7 panels with a 2 x 3 limit: two pages of 4 and 3 on a
#' 2 x 2 grid, not 6 and 1). Wider grids are preferred among grids of equal size.
#'
#' Origin: the lab's shared plotting folder (`paginate_panels.R`, 2026-11-17); `max_ncol`, `max_nrow`, `balance` and
#' `legend_w` added 2026-12-10.
#'
#' @param plots List of ggplots, one per panel.
#' @param panel_w,panel_h Plotted panel size in inches.
#' @param page_w,page_h Maximum page size in inches.
#' @param margin_w,margin_h Space per panel for axis labels, strips and titles, in inches.
#' @param ncol Panels per row; `NULL` fits as many as the page width (and `max_ncol`) allows.
#' @param guides Passed to [patchwork::wrap_plots()].
#' @param max_ncol,max_nrow Most panel columns and rows per page.
#' @param balance Spread panels evenly over the pages (see above).
#' @param legend_w Width in inches kept beside the panels for a collected legend.
#' @return A list: `pages` (patchwork pages), `width` and `height` (the size to save every page at), `ncol`, `nrow`,
#'   `per_page` (cells per page, `ncol * nrow`), `counts` (panels on each page).
#' @export
#' @examples
#' \dontrun{
#' pg <- paginate_panels(plots, panel_w = 3, panel_h = 3, page_w = 8.5, page_h = 11)
#' pdf("out.pdf", width = pg$width, height = pg$height); for (p in pg$pages) print(p); dev.off()
#' }
paginate_panels <- function(plots, panel_w, panel_h, page_w, page_h, margin_w = 0.9, margin_h = 0.9,
                            ncol = NULL, guides = "collect", max_ncol = Inf, max_nrow = Inf, balance = FALSE,
                            legend_w = 0) {
  stopifnot(length(plots) > 0, panel_w > 0, panel_h > 0, max_ncol >= 1, max_nrow >= 1, legend_w >= 0)
  if (!is.null(ncol)) stopifnot(ncol >= 1)
  need_pkgs("patchwork", "paginate_panels")
  cell_w <- panel_w + margin_w; cell_h <- panel_h + margin_h
  max_col <- max(1L, min(max_ncol, floor((page_w - legend_w) / cell_w + 1e-9)))
  max_row <- max(1L, min(max_nrow, floor(page_h / cell_h + 1e-9)))
  if (!is.null(ncol)) max_col <- min(ncol, max_col)
  n <- length(plots)
  if (balance) {
    n_pages <- ceiling(n / (max_col * max_row))
    grid <- page_grid(ceiling(n / n_pages), max_col, max_row)
    ncol <- grid[["ncol"]]; nrow <- grid[["nrow"]]
    counts <- rep(n %/% n_pages, n_pages) + c(rep(1L, n %% n_pages), rep(0L, n_pages - n %% n_pages))
  } else {
    ncol <- if (is.null(ncol)) min(max_col, n) else max_col
    nrow <- min(max_row, ceiling(n / ncol))
    counts <- rep(ncol * nrow, ceiling(n / (ncol * nrow)))
    counts[length(counts)] <- n - sum(counts[-length(counts)])
  }
  per_page <- ncol * nrow
  chunks <- split(plots, rep(seq_along(counts), counts))
  pages <- lapply(chunks, function(ch) {
    # pad a short page with empty cells so its panels keep the full-page size and position
    filled <- c(ch, rep(list(patchwork::plot_spacer()), per_page - length(ch)))
    patchwork::wrap_plots(filled, ncol = ncol, nrow = nrow,
                          widths = grid::unit(rep(panel_w, ncol), "in"),
                          heights = grid::unit(rep(panel_h, nrow), "in"), guides = guides)
  })
  list(pages = unname(pages), width = ncol * cell_w + legend_w, height = nrow * cell_h, ncol = ncol, nrow = nrow,
       per_page = per_page, counts = counts)
}

# Smallest grid within max_col x max_row holding k panels, with at most max_col_excess more columns than rows (so 3
# panels take 2 x 2, not 1 x 3, at the default 1); among grids of equal size the wider one.
page_grid <- function(k, max_col, max_row, max_col_excess = Inf) {
  g <- expand.grid(ncol = seq_len(max_col), nrow = seq_len(max_row))
  g <- g[g$ncol * g$nrow >= k & g$ncol - g$nrow <= max_col_excess, ]
  if (!nrow(g)) stop("page_grid(): no grid within the limits holds ", k, " panels")
  g <- g[order(g$ncol * g$nrow, -g$ncol), ]
  c(ncol = g$ncol[1], nrow = g$nrow[1])
}

#' Pages of embedding panels, saved as a PDF
#'
#' The lab's layout for figures of embedding (UMAP) panels, chosen from the number of panels:
#' * up to 4 panels: letter landscape pages, at most 2 x 2 (3 panels on 2 x 2, never 1 x 3);
#' * 5 or 6 panels: one legal landscape page, 2 x 3;
#' * 7 or more: spread evenly over the fewest letter landscape pages of at most 2 x 2 (7: 4 then 3).
#' Square panels as large as the page allows for the grid chosen, every page saved at the full page size, and every
#' point layer drawn as a raster image (`ggrastr::rasterise()`) so the PDF stays small while text, axes and legends
#' stay vector. `page_size`, `max_ncol` and `max_nrow` override the rule when given.
#'
#' @param plots List of ggplots, one per panel (for example from [umap_label_panel()]).
#' @param file PDF path; every page goes into this one file.
#' @param page_size Page size in inches, portrait (width, height); `NULL` follows the rule above.
#' @param landscape Swap the page's width and height.
#' @param max_ncol,max_nrow Most panel columns and rows per page; `NULL` follows the rule above.
#' @param margin_w,margin_h Space per panel for titles and axis labels, in inches.
#' @param legend_w Width in inches kept for a collected legend (0 when panels carry no legend).
#' @param raster_dpi Resolution of the rasterised point layers; `NULL` draws them as vectors.
#' @param guides Passed to [patchwork::wrap_plots()].
#' @param max_col_excess Most columns beyond the row count in a page's grid (1: 3 panels go on 2 x 2, not 1 x 3).
#' @param caption Optional caption printed under the panels on every page (sentence case; wrapped to the page width).
#' @param letter_size,legal_size Page sizes of the rule, portrait (width, height) in inches.
#' @return Invisibly, the [paginate_panels()] result (`pages`, `width`, `height`, `ncol`, `nrow`, `per_page`, `counts`).
#' @export
#' @examples
#' \dontrun{
#' umap_pages(panels, "figures/tnk_subtypes.pdf")
#' }
umap_pages <- function(plots, file, page_size = NULL, landscape = TRUE, max_ncol = NULL, max_nrow = NULL,
                       margin_w = 0.6, margin_h = 0.8, legend_w = 0, raster_dpi = 300, guides = "collect",
                       max_col_excess = 1L, caption = NULL, letter_size = c(8.5, 11), legal_size = c(8.5, 14)) {
  stopifnot(length(plots) > 0)
  need_pkgs("patchwork", "umap_pages")
  if (!is.null(raster_dpi)) need_pkgs("ggrastr", "umap_pages")
  n <- length(plots)
  # the rule: 5-6 panels on one legal page (2 x 3); otherwise letter pages of at most 2 x 2
  one_legal <- n %in% 5:6
  if (is.null(page_size)) page_size <- if (one_legal) legal_size else letter_size
  if (is.null(max_ncol)) max_ncol <- if (one_legal) 3L else 2L
  if (is.null(max_nrow)) max_nrow <- 2L
  stopifnot(length(page_size) == 2)
  page_w <- if (landscape) max(page_size) else min(page_size)
  page_h <- if (landscape) min(page_size) else max(page_size)
  n_pages <- ceiling(n / (max_ncol * max_nrow))
  grid <- page_grid(ceiling(n / n_pages), max_ncol, max_nrow, max_col_excess)
  # caption: wrapped at ~13 characters per inch of page width, 0.17 in per line taken from the panels' height
  if (!is.null(caption)) caption <- paste(strwrap(caption, floor(13 * page_w)), collapse = "\n")
  cap_h <- if (is.null(caption)) 0 else 0.17 * (length(strsplit(caption, "\n")[[1]]) + 1)
  # square panels: the largest that lets this grid (and the legend) fit the page
  side <- min((page_w - legend_w) / grid[["ncol"]] - margin_w, (page_h - cap_h) / grid[["nrow"]] - margin_h)
  if (side <= 0) stop("umap_pages(): no room for panels; reduce the margins, legend_w or the grid")
  if (!is.null(raster_dpi)) plots <- lapply(plots, function(p) ggrastr::rasterise(p, layers = "Point", dpi = raster_dpi))
  pg <- paginate_panels(plots, panel_w = side, panel_h = side, page_w = page_w, page_h = page_h,
                        margin_w = margin_w, margin_h = margin_h, ncol = grid[["ncol"]], guides = guides,
                        max_ncol = grid[["ncol"]], max_nrow = grid[["nrow"]], balance = TRUE, legend_w = legend_w)
  # every page at the full landscape (or portrait) page size; fixed-size panels sit centred on it
  pg$width <- page_w; pg$height <- page_h
  grDevices::pdf(file, width = page_w, height = page_h)
  on.exit(grDevices::dev.off())
  for (p in pg$pages) {
    if (!is.null(caption)) p <- p + patchwork::plot_annotation(
      caption = caption, theme = ggplot2::theme(plot.caption = ggplot2::element_text(hjust = 0, size = 8)))
    print(p)
  }
  invisible(pg)
}
