# Island ids are "<label>#<k>" (reference_islands()). The label is everything before the final "#<k>", so labels may
# themselves contain "#".
island_label <- function(id) sub("#[0-9]+$", "", id)

# Unique non-NA island ids of the given labels, in order of appearance.
islands_of <- function(islands, labels) unique(stats::na.omit(islands[island_label(islands) %in% labels]))

#' Density groups of points
#'
#' A DBSCAN-style grouping without the dbscan package: core points have at least `min_pts` neighbours within `eps`;
#' cores within `eps` of each other join one group (graph components); other points take the group of a core within
#' `eps`, else 0 (noise).
#'
#' @param xy Numeric matrix, one row per point (two columns for a layout).
#' @param eps Neighbourhood radius.
#' @param min_pts Neighbours a core point needs.
#' @return Integer group per point, 0 = noise, groups numbered in order of appearance.
#' @export
density_groups <- function(xy, eps, min_pts) {
  need_pkgs(c("RANN", "igraph"), "density_groups")
  k <- min(nrow(xy), 50L)
  nn <- RANN::nn2(xy, xy, k = k, searchtype = "radius", radius = eps)
  idx <- nn$nn.idx; idx[idx == 0] <- NA
  core <- rowSums(!is.na(idx)) >= min_pts
  e <- cbind(rep(seq_len(nrow(xy)), k), as.vector(idx))
  e <- e[!is.na(e[, 2]) & core[e[, 1]] & core[e[, 2]], , drop = FALSE]
  g <- igraph::make_graph(t(e), n = nrow(xy), directed = FALSE)
  comp <- igraph::components(g)$membership
  out <- ifelse(core, comp, 0L)
  # border points join the group of their nearest core neighbour (neighbours come sorted by distance)
  nb_core <- matrix(core[idx] %in% TRUE, nrow = nrow(idx))
  border <- !core & rowSums(nb_core) > 0
  first <- max.col(nb_core + 0, ties.method = "first")
  out[border] <- comp[idx[cbind(which(border), first[border])]]
  match(out, unique(out[out > 0]), nomatch = 0L)
}

#' Islands of a reference layout
#'
#' Splits each label's reference cells into spatially separate groups on the 2D layout ([density_groups()]).
#'
#' @param ref Data frame with `umap_1`, `umap_2` and `label_main`.
#' @param eps,min_pts Passed to [density_groups()] (eps in layout units).
#' @param min_island Smallest group kept as an island.
#' @return Island id per reference cell, `"<label>#<k>"` with 1 the label's largest island; `NA` for cells in no
#'   island.
#' @export
reference_islands <- function(ref, eps = 1, min_pts = 10, min_island = 30) {
  isl <- rep(NA_character_, nrow(ref))
  for (l in unique(ref$label_main)) {
    i <- which(ref$label_main == l)
    if (length(i) < min_pts) next
    cl <- density_groups(as.matrix(ref[i, c("umap_1", "umap_2")]), eps, min_pts)
    sz <- table(cl[cl > 0]); keep <- as.integer(names(sz)[sz >= min_island])
    k <- match(cl, keep[order(-sz[as.character(keep)])])
    isl[i] <- ifelse(is.na(k), NA_character_, paste0(l, "#", k))
  }
  isl
}

#' Island each data cell lands on
#'
#' The island holding at least `min_share` of a cell's `k` nearest reference cells on the layout, else `NA`; a cell
#' between islands, in a trail or scattered off any cluster, counts for no island.
#'
#' @param query Data frame of data cells with `umap_1`, `umap_2`.
#' @param ref Reference cells, as in [reference_islands()].
#' @param islands Output of [reference_islands()].
#' @param k,min_share Nearest reference cells considered, and the share that must belong to one island.
#' @return Island id per data cell, or `NA`.
#' @export
query_islands <- function(query, ref, islands, k = 10L, min_share = 0.6) {
  need_pkgs("RANN", "query_islands")
  nn <- RANN::nn2(as.matrix(ref[, c("umap_1", "umap_2")]), as.matrix(query[, c("umap_1", "umap_2")]), k = k)$nn.idx
  # majority island per cell, vectorised over cells: count each neighbour's island along its row, keep the largest
  # count, and among tied islands the alphabetically first (levels sorted as table() sorts them)
  lev <- levels(factor(islands))
  code <- matrix(match(islands[nn], lev), nrow = nrow(nn))
  cnt <- matrix(vapply(seq_len(k), function(j) rowSums(code == code[, j], na.rm = TRUE), numeric(nrow(nn))),
                nrow = nrow(nn))
  best <- do.call(pmax, as.data.frame(cnt))
  code[cnt < best] <- NA
  win <- suppressWarnings(do.call(pmin, c(as.data.frame(code), na.rm = TRUE)))
  ifelse(best > 0 & best >= min_share * k, lev[win], NA_character_)
}

#' Reference islands to tag in one panel
#'
#' `mode`: `"none"`, `"auto"`, reference labels, or `"auto"` plus labels.
#'
#' * `auto`: only data cells in a dense patch of their own label count (at least `dense_n` cells of the label within
#'   `dense_r`), and grey tiers of the style table (lineage `other`) never count. A label's chunks are the islands
#'   holding at least `max(min_cells, min_share x its cells)` such cells. When a chunk of at least `trigger_share` of
#'   the label's cells sits on an island of another lineage (one colour landing somewhere clearly different from the
#'   rest), that island and every reference island of the label's own type are tagged. Chunks within a lineage do not
#'   trigger, nor do islands embedded in one of the label's own islands (see below).
#' * Named labels: every island of that label holding at least `min_cells` data cells, or its largest island.
#'
#' An island is embedded in an island of the data label's own type when it is smaller than `embed_size` times that
#' island and at least `embed_share` of its cells lie within `embed_r` of it: data cells landing there sit inside
#' their own type's cluster, so they are not "somewhere clearly different".
#'
#' @param query Data cells with `umap_1`, `umap_2` and the label column.
#' @param label_clm Name of the label column.
#' @param ref Reference cells (`umap_1`, `umap_2`, `label_main`).
#' @param islands Output of [reference_islands()] for `ref`.
#' @param style A table from [read_label_style()] (lineages and grey tiers).
#' @param mode See above.
#' @param min_cells,min_share,trigger_share,dense_n,dense_r Thresholds (see above).
#' @param embed_size,embed_share,embed_r Embedded-island test (see above).
#' @return Island ids to tag.
#' @export
choose_islands <- function(query, label_clm, ref, islands, style, mode = "none", min_cells = 20L, min_share = 0.02,
                           trigger_share = 0.05, dense_n = 10L, dense_r = 1, embed_size = 0.1, embed_share = 0.5,
                           embed_r = 1) {
  if (identical(mode, "none") || !length(mode)) return(character(0))
  need_pkgs("RANN", "choose_islands")
  labs <- query[[label_clm]]
  q_islands <- query_islands(query, ref, islands)
  dense <- rep(FALSE, nrow(query))
  for (l in unique(labs)) {
    i <- which(labs == l); if (length(i) <= dense_n) next
    xy <- as.matrix(query[i, c("umap_1", "umap_2")])
    # dense: the (dense_n + 1)-th nearest cell of the label (self included) lies within dense_r
    dense[i] <- RANN::nn2(xy, xy, k = dense_n + 1L)$nn.dists[, dense_n + 1L] <= dense_r
  }
  keep <- !labs %in% grey_labels(style) & !is.na(q_islands) & dense
  tab <- table(labs[keep], q_islands[keep])
  n_all <- table(labs)
  lineage <- stats::setNames(style$lineage, style$label)
  lin_of <- function(x) if (is.na(lineage[x])) x else lineage[[x]]
  xy_of <- function(id) as.matrix(ref[islands %in% id, c("umap_1", "umap_2")])
  embedded <- function(id, own) any(vapply(own, function(w) {
    a <- xy_of(id); b <- xy_of(w)
    nrow(a) < embed_size * nrow(b) && mean(RANN::nn2(b, a, k = 1)$nn.dists[, 1] <= embed_r) >= embed_share
  }, logical(1)))
  out <- character(0)
  if ("auto" %in% mode) for (l in rownames(tab)) {
    n_l <- n_all[[l]]
    cnt <- tab[l, ]; hit <- names(cnt)[cnt >= max(min_cells, min_share * n_l)]
    off <- hit[vapply(island_label(hit), lin_of, "") != lin_of(l) & cnt[hit] >= trigger_share * n_l]
    own <- islands_of(islands, l)
    off <- off[!vapply(off, embedded, logical(1), own = own)]
    if (length(off)) out <- c(out, off, own)
  }
  for (l in setdiff(mode, "auto")) {
    own <- islands_of(islands, l)
    if (!length(own)) next
    n_on <- if (ncol(tab)) colSums(tab[, intersect(own, colnames(tab)), drop = FALSE]) else integer(0)
    hit <- names(n_on)[n_on >= min_cells]
    out <- c(out, if (length(hit)) hit else paste0(l, "#1"))
  }
  unique(out)
}

#' Tags and caption key for chosen islands
#'
#' One letter per reference label, in style order, shared across a figure's panels; a subscript when one label has
#' several tagged islands (A1, A2).
#'
#' @param chosen Island ids from [choose_islands()], across all panels of the figure.
#' @param style A table from [read_label_style()].
#' @param key_prefix Text before the key; `NULL` builds it from `mode` and `trigger_share`, stating the automatic
#'   rule when `mode` includes `"auto"`.
#' @param mode,trigger_share As passed to [choose_islands()], for the default `key_prefix`.
#' @param highlight_name How the caption names the highlight colour of tagged clusters.
#' @return `list(tags = data frame (island, label, tag as plotmath), key = caption text or "")`. With the default
#'   prefix the key has two lines (rule, then letters); wrap each line separately.
#' @export
island_tags <- function(chosen, style, key_prefix = NULL, mode = "auto", trigger_share = 0.05,
                        highlight_name = "darker sand") {
  if (is.null(key_prefix)) key_prefix <- paste0(if ("auto" %in% mode) sprintf(paste0(
    "The reference clusters in %s color are labelled because %s%% or more of the sample's cells of that type ",
    "fall on a reference cluster from another lineage.\n"), highlight_name, format(100 * trigger_share)), "Cell types - ")
  if (!length(chosen)) return(list(tags = data.frame(island = character(0), label = character(0), tag = character(0)), key = ""))
  lab <- island_label(chosen); k <- as.integer(sub("^.*#", "", chosen))
  st <- style_for(style, lab); st <- st[st$label %in% lab, ]; labs <- st$label
  if (length(labs) > 26) stop("more than 26 reference labels to tag")
  letter <- stats::setNames(LETTERS[seq_along(labs)], labs)
  multi <- names(which(table(lab) > 1))
  d <- data.frame(island = chosen, label = lab, k = k)
  d <- d[order(match(d$label, labs), d$k), ]
  d$sub <- stats::ave(d$k, d$label, FUN = rank)
  d$tag <- ifelse(d$label %in% multi, sprintf("bold(%s)[%d]", letter[d$label], d$sub), sprintf("bold(%s)", letter[d$label]))
  key <- paste(sprintf("%s: %s", letter[labs], st$display), collapse = ", ")
  list(tags = d[, c("island", "label", "tag")], key = paste0(key_prefix, key, "."))
}

#' Add reference-cluster tags to a panel
#'
#' Redraws the tagged islands' reference cells in a darker colour (under the data cells) and places each tag on the
#' island cell nearest the upper-left corner of its bulk (15th percentile of x, 85th of y), in the same repelled
#' layer as the panel's on-plot names.
#'
#' @param g A panel from [umap_label_panel()].
#' @param ref,islands Reference cells and their islands.
#' @param tags Rows of [island_tags()]`$tags` for this panel.
#' @param bg_size,alpha,highlight_colour Point size, alpha and colour of highlighted reference cells.
#' @param tag_size,tag_colour Tag text size and colour.
#' @return The panel with tags.
#' @export
add_island_tags <- function(g, ref, islands, tags, bg_size = 0.35, alpha = 0.6,
                            tag_size = 3.2, highlight_colour = "#B5A68C", tag_colour = "grey20") {
  if (!nrow(tags)) return(g)
  hi <- ref[islands %in% tags$island, c("umap_1", "umap_2")]
  pos <- do.call(rbind, lapply(seq_len(nrow(tags)), function(j) {
    p <- ref[islands %in% tags$island[j], ]
    cx <- stats::quantile(p$umap_1, 0.15); cy <- stats::quantile(p$umap_2, 0.85)
    q <- p[which.min((p$umap_1 - cx)^2 + (p$umap_2 - cy)^2), ]
    data.frame(umap_1 = q$umap_1, umap_2 = q$umap_2, label = tags$tag[j], colour = tag_colour, size = tag_size)
  }))
  highlight <- ggplot2::geom_point(data = hi, ggplot2::aes(.data$umap_1, .data$umap_2), inherit.aes = FALSE,
                                   colour = highlight_colour, alpha = alpha, size = bg_size, stroke = 0,
                                   show.legend = FALSE)
  old <- attr(g, "on_plot_labels")
  if (is.null(old)) old <- pos[0, ]
  is_lab <- vapply(g$layers, function(l) inherits(l$geom, "GeomLabelRepel"), logical(1))
  g$layers <- g$layers[!is_lab]
  # under the data cells: before the first layer drawing the plot's own data (after the background, if any)
  first_data <- which(vapply(g$layers, function(l) inherits(l$data, "waiver"), logical(1)))[1]
  g$layers <- append(g$layers, list(highlight), after = if (is.na(first_data)) 0L else first_data - 1L)
  all <- rbind(old, pos)
  g + on_plot_labels(all$umap_1, all$umap_2, all$label, all$colour, all$size)
}

#' Tag a figure's panels
#'
#' Finds islands per panel's reference layout and chooses islands per panel ([choose_islands()]). Every reference
#' label chosen in any panel is then tagged in every panel, on all of that panel's islands of the label, so each
#' panel shows the same set of letters; letters are shared across panels ([island_tags()]) and tags are added with
#' [add_island_tags()].
#'
#' @param panels List of `list(g = panel from umap_label_panel(), ref = reference cells (umap_1, umap_2, label_main),
#'   query = data cells, label_clm = label column name)`.
#' @param style A table from [read_label_style()].
#' @param mode,min_cells,trigger_share Passed to [choose_islands()].
#' @param highlight_colour,highlight_name Colour of tagged clusters ([add_island_tags()]) and its name in the caption
#'   ([island_tags()]).
#' @return `list(panels = tagged ggplots, key = caption key or "")`.
#' @export
tag_figure <- function(panels, style, mode = "none", min_cells = 20L, trigger_share = 0.05,
                       highlight_colour = "#B5A68C", highlight_name = "darker sand") {
  if (identical(mode, "none")) return(list(panels = lapply(panels, `[[`, "g"), key = ""))
  isl <- lapply(panels, function(p) reference_islands(p$ref))
  chosen <- lapply(seq_along(panels), function(j) {
    p <- panels[[j]]
    choose_islands(p$query, p$label_clm, p$ref, isl[[j]], style, mode, min_cells, trigger_share = trigger_share)
  })
  labs <- unique(island_label(unlist(chosen)))
  chosen <- lapply(isl, islands_of, labels = labs)
  tg <- island_tags(unique(unlist(chosen)), style, mode = mode, trigger_share = trigger_share,
                    highlight_name = highlight_name)
  out <- lapply(seq_along(panels), function(j) add_island_tags(panels[[j]]$g, panels[[j]]$ref, isl[[j]],
                                                               tg$tags[tg$tags$island %in% chosen[[j]], ],
                                                               highlight_colour = highlight_colour))
  list(panels = out, key = tg$key)
}
