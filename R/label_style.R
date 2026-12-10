#' Read a label style table
#'
#' A label style table gives each label of a categorical variable (for example a cell type) its display name, legend
#' order, colour and drawing layer, so every figure that shows those labels looks the same. Tab-separated; lines
#' starting with `#` are comments (hex colours are not, so `comment.char` is not used). Columns:
#' * `label`: the value in the data;
#' * `display`: the name shown in legends and on-plot labels;
#' * `lineage`: a grouping of labels (for example lymphoid, myeloid); labels in no group use `other`;
#' * `order`: legend order (integer);
#' * `colour_multi`: colour when labels of several lineages share a plot;
#' * `colour_single`: colour when one lineage fills the plot;
#' * `draw_layer` (optional): drawing order, lower layers first (underneath), random order within a layer. When
#'   absent: 1 for `QC_removed`, 2 for other `other`-lineage labels, 3 for the rest.
#'
#' An example table is in `system.file("extdata", "label_style_example.tsv", package = "pirlyplots")`.
#'
#' @param path Path to the table.
#' @return A data frame with the columns above (`order` and `draw_layer` integer).
#' @export
#' @examples
#' st <- read_label_style(system.file("extdata", "label_style_example.tsv", package = "pirlyplots"))
#' head(st)
read_label_style <- function(path) {
  lines <- readLines(path)
  st <- utils::read.delim(text = lines[!startsWith(lines, "#")], colClasses = "character")
  need <- c("label", "display", "lineage", "order", "colour_multi", "colour_single")
  if (!all(need %in% names(st))) stop("label style table lacks columns: ", paste(setdiff(need, names(st)), collapse = ", "))
  if (anyDuplicated(st$label)) stop("label style table has duplicated labels")
  st$order <- as.integer(st$order)
  if (!"draw_layer" %in% names(st)) st$draw_layer <- ifelse(st$label == "QC_removed", 1L, ifelse(st$lineage == "other", 2L, 3L))
  st$draw_layer <- as.integer(st$draw_layer)
  st
}

#' Style rows for the labels a figure shows
#'
#' Listed labels in table order; labels missing from the table are appended with their name (underscores as spaces),
#' a grey and drawing layer 3, so a new label never stops a figure. The `colour` column is `colour_single` when every
#' listed label shown belongs to one lineage group, otherwise `colour_multi`.
#'
#' @param style A table from [read_label_style()].
#' @param labels The labels shown.
#' @param lineage_groups Named list of lineages counted as one group when choosing the colour column (default: T/NK
#'   and B/plasma lineages, `tnk` and `bcell`, as one lymphoid group).
#' @return The style rows, in legend order, with a `colour` column.
#' @export
style_for <- function(style, labels, lineage_groups = list(lymphoid = c("tnk", "bcell"))) {
  present <- unique(as.character(labels))
  known <- style[style$label %in% present, ]
  extra <- setdiff(present, style$label)
  if (length(extra)) known <- rbind(known, data.frame(label = extra, display = gsub("_", " ", extra), lineage = "other",
                                    order = 1000L + seq_along(extra), colour_multi = "#9E9E9E", colour_single = "#9E9E9E",
                                    draw_layer = 3L)[, names(known)])
  known <- known[order(known$order), ]
  grp <- known$lineage
  for (g in names(lineage_groups)) grp[grp %in% lineage_groups[[g]]] <- g
  lin <- unique(grp[known$lineage != "other"])
  known$colour <- if (length(lin) == 1) known$colour_single else known$colour_multi
  known
}

#' Readable text colours
#'
#' Each colour darkened until its contrast with white is at least `min_contrast` (WCAG contrast ratio), so text in a
#' light colour stays readable on a white label box while points keep the original colour.
#'
#' @param hex Colours.
#' @param min_contrast Minimum contrast ratio against white.
#' @return Colours, darkened where needed.
#' @export
#' @examples
#' readable_text_colour(c("#F0E442", "#0072B2"))
readable_text_colour <- function(hex, min_contrast = 4.5) {
  if (!requireNamespace("colorspace", quietly = TRUE)) stop("readable_text_colour() needs the colorspace package")
  lum <- function(h) {
    v <- grDevices::col2rgb(h)[, 1] / 255
    v <- ifelse(v <= 0.03928, v / 12.92, ((v + 0.055) / 1.055)^2.4)
    sum(c(0.2126, 0.7152, 0.0722) * v)
  }
  vapply(hex, function(h0) {
    h <- h0; a <- 0
    while (1.05 / (lum(h) + 0.05) < min_contrast && a < 0.95) { a <- a + 0.05; h <- colorspace::darken(h0, a) }
    h
  }, character(1), USE.NAMES = FALSE)
}
