#' Pages of fixed-size panels
#'
#' Lays out a variable number of plots as pages of fixed-size panels: every panel has the same plotted size on every
#' page, a page holds as many panels as fit inside the maximum page size, and a short last page keeps that panel size
#' instead of stretching to fill the page.
#'
#' Origin: the lab's shared plotting folder (`paginate_panels.R`, 2026-11-17).
#'
#' @param plots List of ggplots, one per panel.
#' @param panel_w,panel_h Plotted panel size in inches.
#' @param page_w,page_h Maximum page size in inches.
#' @param margin_w,margin_h Space per panel for axis labels, strips and titles, in inches.
#' @param ncol Panels per row; `NULL` fits as many as the page width allows.
#' @param guides Passed to [patchwork::wrap_plots()].
#' @return A list: `pages` (patchwork pages), `width` and `height` (the size to save every page at), `ncol`, `nrow`,
#'   `per_page`.
#' @export
#' @examples
#' \dontrun{
#' pg <- paginate_panels(plots, panel_w = 3, panel_h = 3, page_w = 8.5, page_h = 11)
#' pdf("out.pdf", width = pg$width, height = pg$height); for (p in pg$pages) print(p); dev.off()
#' }
paginate_panels <- function(plots, panel_w, panel_h, page_w, page_h, margin_w = 0.9, margin_h = 0.9,
                            ncol = NULL, guides = "collect") {
  stopifnot(length(plots) > 0, panel_w > 0, panel_h > 0)
  if (!requireNamespace("patchwork", quietly = TRUE)) stop("paginate_panels() needs the patchwork package")
  cell_w <- panel_w + margin_w; cell_h <- panel_h + margin_h
  max_col <- max(1L, floor(page_w / cell_w)); max_row <- max(1L, floor(page_h / cell_h))
  ncol <- if (is.null(ncol)) min(max_col, length(plots)) else min(ncol, max_col)
  nrow <- min(max_row, ceiling(length(plots) / ncol))
  per_page <- ncol * nrow
  chunks <- split(plots, ceiling(seq_along(plots) / per_page))
  pages <- lapply(chunks, function(ch) {
    # pad a short page with empty cells so its panels keep the full-page size and position
    filled <- c(ch, rep(list(patchwork::plot_spacer()), per_page - length(ch)))
    patchwork::wrap_plots(filled, ncol = ncol, nrow = nrow,
                          widths = grid::unit(rep(panel_w, ncol), "in"),
                          heights = grid::unit(rep(panel_h, nrow), "in"), guides = guides)
  })
  list(pages = unname(pages), width = ncol * cell_w, height = nrow * cell_h, ncol = ncol, nrow = nrow,
       per_page = per_page)
}
