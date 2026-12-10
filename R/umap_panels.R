#' Reference background styles for embedding panels
#'
#' `sand`: a pale non-grey tint, so reference cells are not confused with grey label tiers; `faint`: faint grey.
#'
#' @format A named list of `list(colour, alpha)`.
#' @export
umap_backgrounds <- list(sand = list(colour = "#D8CFC0", alpha = 0.3), faint = list(colour = "#BDBDBD", alpha = 0.15))

#' Point size for a panel by its number of cells
#'
#' `base` at `n_full` cells or more, larger for fewer cells (by the square root of the ratio), at most `max_mult`
#' times `base`. One size per panel, not per label.
#'
#' @param n Cells in the panel.
#' @param base Point size at `n_full` cells or more.
#' @param n_full Cell count at which `base` applies.
#' @param max_mult Largest multiple of `base`.
#' @return A point size.
#' @export
#' @examples
#' point_size_for(c(30000, 10000, 2000))
point_size_for <- function(n, base = 0.5, n_full = 20000, max_mult = 1.5) {
  base * pmin(max_mult, pmax(1, sqrt(n_full / n)))
}

#' Median position and count of each label
#'
#' @param d Data frame with `umap_1`, `umap_2` and the label column.
#' @param label_clm Name of the label column.
#' @return Data frame: `label`, `umap_1`, `umap_2`, `n`.
#' @export
label_medians <- function(d, label_clm) {
  do.call(rbind, lapply(split(d, d[[label_clm]], drop = TRUE), function(x) data.frame(label = as.character(x[[label_clm]][1]),
    umap_1 = stats::median(x$umap_1), umap_2 = stats::median(x$umap_2), n = nrow(x))))
}

#' Text as a plotmath string
#'
#' Wraps text in quotes so it can share a `parse = TRUE` label layer with plotmath expressions (such as tags with
#' subscripts). Double quotes in the text become single quotes.
#'
#' @param x Text.
#' @return Plotmath strings.
#' @export
plotmath_string <- function(x) paste0('"', gsub('"', "'", x, fixed = TRUE), '"')

#' On-plot labels in one repelled layer
#'
#' One [ggrepel::geom_label_repel()] layer for every on-plot name of a panel (sample labels and reference-cluster
#' tags), so none overlap. Labels are plotmath (see [plotmath_string()]); colour and size are per label. No leader
#' lines: boxes stay close to their point instead.
#'
#' @param x,y Label positions.
#' @param label Plotmath labels.
#' @param colour,size Text colour and size per label.
#' @return A ggplot2 layer.
#' @export
on_plot_labels <- function(x, y, label, colour, size) {
  d <- data.frame(umap_1 = x, umap_2 = y, label = label)
  ggrepel::geom_label_repel(data = d, ggplot2::aes(.data$umap_1, .data$umap_2, label = .data$label), inherit.aes = FALSE,
                            parse = TRUE, colour = colour, size = size, alpha = 0.9, label.size = 0.08,
                            label.padding = grid::unit(0.125, "lines"), min.segment.length = Inf,
                            box.padding = 0.1, point.padding = 0, force_pull = 2, max.overlaps = 30,
                            show.legend = FALSE, seed = 1)
}

#' Embedding panel coloured by label
#'
#' One embedding (UMAP) panel: optional reference cells as a background, the data's cells coloured by a label column
#' with a label style table, each label named at its median with its cell count, and a legend in style order.
#'
#' * Cells are drawn by the style table's `draw_layer` (lower first), in random order within a layer, or with
#'   `order = "size"` larger labels first so rare labels are drawn on top.
#' * `faint_labels` are drawn at alpha 0.3 (others 0.7); `unnamed_labels` get no on-plot name.
#' * The background is drawn with `bg_style` (see [umap_backgrounds]) and has its own legend entry.
#' * The legend comes from an invisible layer holding every level, so each panel of a figure built with the same
#'   `all_labels` has an identical legend (patchwork then collects one).
#' * On-plot names use [on_plot_labels()], text darkened where a colour is too light ([readable_text_colour()]).
#'
#' @param d Data frame with `umap_1`, `umap_2` and the label column.
#' @param label_clm Name of the label column.
#' @param style A table from [read_label_style()].
#' @param title Panel title.
#' @param theme_obj Theme added to the panel.
#' @param bg Optional data frame of background cells (`umap_1`, `umap_2`).
#' @param show_counts Add cell counts to on-plot names.
#' @param limits Optional `list(x = c(lo, hi), y = c(lo, hi))` to zoom without changing coordinates.
#' @param point_size Point size (see [point_size_for()]).
#' @param min_label_cells Labels with fewer cells get no on-plot name.
#' @param all_labels Labels of every panel of the figure (for one shared legend); default the panel's own.
#' @param bg_style Background style, `list(colour, alpha)`.
#' @param order `"random"` or `"size"` (see above).
#' @param bg_size Background point size.
#' @param label_text_size On-plot text size (ggplot2 size units).
#' @param faint_labels,unnamed_labels Labels drawn faint, and labels without on-plot names.
#' @param legend_title,reference_name Legend title, and the legend name of the background.
#' @return A ggplot; its attribute `on_plot_labels` holds the on-plot names, so [add_island_tags()] can place tags
#'   in the same repelled layer.
#' @export
umap_label_panel <- function(d, label_clm, style, title, theme_obj = standard_theme(), bg = NULL, show_counts = TRUE,
                             limits = NULL, point_size = 0.3, min_label_cells = 20L, all_labels = NULL,
                             bg_style = umap_backgrounds$sand, order = c("random", "size"), bg_size = 0.35,
                             label_text_size = (2.3 * ggplot2::.pt - 1) / ggplot2::.pt,
                             faint_labels = c("QC_removed", "Excluded"),
                             unnamed_labels = c("QC_removed", "Suspect", "Excluded"),
                             legend_title = "Label", reference_name = "Reference Cells") {
  order <- match.arg(order)
  st <- style_for(style, if (is.null(all_labels)) d[[label_clm]] else all_labels)
  d$.lab <- factor(as.character(d[[label_clm]]), levels = st$label)
  d$.alpha <- ifelse(d$.lab %in% faint_labels, 0.3, 0.7)
  d <- d[sample(nrow(d)), ]
  n_lab <- as.numeric(table(d$.lab)[as.character(d$.lab)])
  d <- d[order(st$draw_layer[match(as.character(d$.lab), st$label)],
               if (order == "size") -n_lab else rep(0, nrow(d))), ]
  med <- label_medians(d, ".lab")
  med <- med[med$n >= min_label_cells & !med$label %in% unnamed_labels, ]
  med$text <- paste0(st$display[match(med$label, st$label)],
                     if (show_counts) paste0(" (", trimws(format(med$n, big.mark = ",")), ")") else "")
  med$text_colour <- readable_text_colour(st$colour[match(med$label, st$label)])
  values <- stats::setNames(st$colour, st$label); breaks <- st$label; disp <- st$display
  g <- ggplot2::ggplot(d, ggplot2::aes(.data$umap_1, .data$umap_2))
  if (!is.null(bg)) {
    bg$.lab <- ".reference"
    g <- g + ggplot2::geom_point(data = bg, ggplot2::aes(colour = .data$.lab), size = bg_size, alpha = bg_style$alpha,
                                 stroke = 0, show.legend = FALSE)
    values <- c(values, .reference = bg_style$colour); breaks <- c(breaks, ".reference"); disp <- c(disp, reference_name)
  }
  keys <- data.frame(umap_1 = d$umap_1[1], umap_2 = d$umap_2[1], .lab = factor(breaks, levels = breaks))
  g <- g + ggplot2::geom_point(ggplot2::aes(colour = .data$.lab, alpha = .data$.alpha), size = point_size, stroke = 0,
                               show.legend = FALSE) +
    ggplot2::geom_point(data = keys, ggplot2::aes(colour = .data$.lab), alpha = 0, size = 1) +
    ggplot2::scale_alpha_identity() +
    on_plot_labels(med$umap_1, med$umap_2, plotmath_string(med$text), med$text_colour, label_text_size) +
    ggplot2::scale_colour_manual(values = values, breaks = breaks, labels = disp, limits = breaks, name = legend_title,
                                 drop = FALSE) +
    ggplot2::guides(colour = ggplot2::guide_legend(override.aes = list(size = 2.5, alpha = 1))) +
    ggplot2::labs(title = title, x = "UMAP 1", y = "UMAP 2") + theme_obj +
    ggplot2::theme(axis.text = ggplot2::element_blank(), axis.ticks = ggplot2::element_blank(),
                   panel.grid = ggplot2::element_blank(), plot.title = ggplot2::element_text(size = 10))
  if (!is.null(limits)) g <- g + ggplot2::coord_cartesian(xlim = limits$x, ylim = limits$y)
  attr(g, "on_plot_labels") <- data.frame(umap_1 = med$umap_1, umap_2 = med$umap_2, label = plotmath_string(med$text),
                                          colour = med$text_colour, size = rep(label_text_size, nrow(med)))
  g
}

#' Embedding panel coloured by group
#'
#' One embedding panel coloured by a grouping column (for example library or sample) with given colours, cells in
#' random order, optional background as in [umap_label_panel()].
#'
#' @inheritParams umap_label_panel
#' @param group_clm Name of the grouping column.
#' @param colours Named colours, one per group.
#' @return A ggplot.
#' @export
umap_group_panel <- function(d, group_clm, colours, title, theme_obj = standard_theme(), bg = NULL, point_size = 0.3,
                             legend_title = "Library", bg_style = umap_backgrounds$sand, bg_size = 0.35,
                             reference_name = "Reference Cells") {
  g <- ggplot2::ggplot(d[sample(nrow(d)), ], ggplot2::aes(.data$umap_1, .data$umap_2))
  if (!is.null(bg)) {
    bg[[group_clm]] <- reference_name
    g <- g + ggplot2::geom_point(data = bg, ggplot2::aes(colour = .data[[group_clm]]), size = bg_size,
                                 alpha = bg_style$alpha, stroke = 0)
    colours <- c(colours, stats::setNames(bg_style$colour, reference_name))
  }
  g + ggplot2::geom_point(ggplot2::aes(colour = .data[[group_clm]]), size = point_size, alpha = 0.6, stroke = 0) +
    ggplot2::scale_colour_manual(values = colours, breaks = names(colours), name = legend_title) +
    ggplot2::guides(colour = ggplot2::guide_legend(override.aes = list(size = 2.5, alpha = 1))) +
    ggplot2::labs(title = title, x = "UMAP 1", y = "UMAP 2") + theme_obj +
    ggplot2::theme(axis.text = ggplot2::element_blank(), axis.ticks = ggplot2::element_blank(),
                   panel.grid = ggplot2::element_blank(), plot.title = ggplot2::element_text(size = 10))
}
