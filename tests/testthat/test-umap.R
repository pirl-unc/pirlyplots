make_cells <- function(n, centre, label) data.frame(umap_1 = stats::rnorm(n, centre[1], 0.3),
                                                     umap_2 = stats::rnorm(n, centre[2], 0.3), label = label)

test_that("umap_label_panel builds and keeps a shared legend", {
  skip_if_not_installed("colorspace")
  set.seed(1)
  st <- read_label_style(system.file("extdata", "label_style_example.tsv", package = "pirlyplots"))
  d <- rbind(make_cells(200, c(0, 0), "T_cells"), make_cells(100, c(5, 5), "Mesothelial_cells"),
             make_cells(50, c(-5, 5), "Excluded"))
  bg <- make_cells(500, c(2, 2), "ref")[, 1:2]
  g <- umap_label_panel(d, "label", st, "Test", bg = bg, all_labels = c(d$label, "B_cells"))
  expect_s3_class(ggplot2::ggplot_build(g)$plot, "ggplot")
  lab <- attr(g, "on_plot_labels")
  expect_equal(nrow(lab), 2)                      # "Excluded" gets no on-plot name
  expect_true(any(grepl("Mesothelial Cells \\(100\\)", lab$label)))
})

test_that("density_groups separates two blobs and marks noise", {
  skip_if_not_installed("RANN"); skip_if_not_installed("igraph")
  set.seed(2)
  xy <- rbind(cbind(stats::rnorm(100, 0, 0.2), stats::rnorm(100, 0, 0.2)),
              cbind(stats::rnorm(100, 10, 0.2), stats::rnorm(100, 10, 0.2)), c(50, 50))
  g <- density_groups(xy, eps = 1, min_pts = 5)
  expect_equal(length(unique(g[1:100])), 1)
  expect_false(g[1] == g[150])
  expect_equal(g[201], 0L)
})

test_that("auto tags fire on a chunk on another lineage's island, not on a trail", {
  skip_if_not_installed("RANN"); skip_if_not_installed("igraph"); skip_if_not_installed("colorspace")
  set.seed(3)
  st <- read_label_style(system.file("extdata", "label_style_example.tsv", package = "pirlyplots"))
  ref <- rbind(transform(make_cells(400, c(0, 0), "x"), label_main = "Mesothelial_cells"),
               transform(make_cells(400, c(8, 0), "x"), label_main = "Carcinoma_cells"),
               transform(make_cells(400, c(0, 8), "x"), label_main = "Mast_cells"))[, c("umap_1", "umap_2", "label_main")]
  q <- rbind(make_cells(900, c(0, 0), "Mesothelial_cells"), make_cells(100, c(8, 0), "Mesothelial_cells"))
  trail <- data.frame(umap_1 = seq(-1, 1, length.out = 15), umap_2 = rep(8, 15), label = "Mesothelial_cells")
  q <- rbind(q, trail)
  isl <- reference_islands(ref)
  ch <- choose_islands(q, "label", ref, isl, st, mode = "auto")
  expect_setequal(ch, c("Carcinoma_cells#1", "Mesothelial_cells#1"))
  tg <- island_tags(ch, st)
  expect_match(tg$key, "5% or more.*another lineage\\.\nCell types - A: Mesothelial Cells, B: Carcinoma Cells\\.$")
  expect_equal(island_tags(ch, st, mode = "Mast_cells")$key, "Cell types - A: Mesothelial Cells, B: Carcinoma Cells.")
})

test_that("plotmath_string keeps backslashes and quotes parseable", {
  x <- plotmath_string(c("CD4\\CD8", 'say "hi"', "plain"))
  expect_silent(for (s in x) parse(text = s))
  expect_equal(eval(parse(text = x[1])[[1]]), "CD4\\CD8")
  expect_equal(x[2:3], c("\"say 'hi'\"", "\"plain\""))
})

test_that("add_island_tags draws highlights under the data cells and keeps on-plot names", {
  skip_if_not_installed("colorspace")
  set.seed(4)
  st <- read_label_style(system.file("extdata", "label_style_example.tsv", package = "pirlyplots"))
  d <- make_cells(100, c(0, 0), "T_cells")
  ref <- transform(make_cells(100, c(3, 3), "x"), label_main = "Mast_cells")
  tags <- data.frame(island = "Mast_cells#1", label = "Mast_cells", tag = "bold(A)")
  highlight_pos <- function(g) which(vapply(g$layers, function(l) identical(l$aes_params$colour, "#B5A68C"), logical(1)))
  data_pos <- function(g) which(vapply(g$layers, function(l) inherits(l$data, "waiver"), logical(1)))
  for (bg in list(NULL, ref[, c("umap_1", "umap_2")])) {
    g <- add_island_tags(umap_label_panel(d, "label", st, "T", bg = bg) + ggplot2::theme(legend.position = "none"),
                         ref, rep("Mast_cells#1", 100), tags)
    expect_lt(highlight_pos(g), data_pos(g))
    lab <- Filter(function(l) inherits(l$geom, "GeomLabelRepel"), g$layers)
    expect_length(lab, 1)
    expect_equal(lab[[1]]$data$label, c("\"T Cells (100)\"", "bold(A)"))
  }
})

test_that("island ids may contain '#' in the label", {
  isl <- c("CD4#hi#1", "CD4#hi#2", "CD4#1", NA, "CD4#hi#1")
  expect_equal(island_label(isl), c("CD4#hi", "CD4#hi", "CD4", NA, "CD4#hi"))
  expect_equal(islands_of(isl, "CD4#hi"), c("CD4#hi#1", "CD4#hi#2"))
  expect_equal(islands_of(isl, "CD4"), "CD4#1")
})

test_that("query_islands takes the majority island or NA", {
  skip_if_not_installed("RANN")
  ref <- data.frame(umap_1 = c(0, 0.1, 0.2, 5, 5.1, 5.2, 10, 10.1, 10.2), umap_2 = 0)
  islands <- c(rep("A#1", 3), rep("B#1", 3), NA, NA, NA)
  q <- data.frame(umap_1 = c(0.1, 5.1, 10.1), umap_2 = 0)
  expect_equal(query_islands(q, ref, islands, k = 3), c("A#1", "B#1", NA))
  # halfway between A and B: no island holds 60%; at a 50% share the tie goes to the alphabetically first
  mid <- data.frame(umap_1 = 2.6, umap_2 = 0)
  expect_equal(query_islands(mid, ref, islands, k = 6), NA_character_)
  expect_equal(query_islands(mid, ref, islands, k = 6, min_share = 0.5), "A#1")
})

test_that("choose_islands copes with NA labels", {
  skip_if_not_installed("RANN"); skip_if_not_installed("igraph")
  set.seed(5)
  ref <- rbind(transform(make_cells(400, c(0, 0), "x"), label_main = "Mesothelial_cells"),
               transform(make_cells(400, c(8, 0), "x"), label_main = "Carcinoma_cells"))[, c("umap_1", "umap_2", "label_main")]
  q <- rbind(make_cells(900, c(0, 0), "Mesothelial_cells"), make_cells(100, c(8, 0), "Mesothelial_cells"),
             make_cells(50, c(8, 0), NA))
  isl <- reference_islands(ref)
  st <- read_label_style(system.file("extdata", "label_style_example.tsv", package = "pirlyplots"))
  expect_setequal(choose_islands(q, "label", ref, isl, st, mode = "auto"),
                  c("Carcinoma_cells#1", "Mesothelial_cells#1"))
})

test_that("density_groups gives a border point its nearest core's group", {
  skip_if_not_installed("RANN"); skip_if_not_installed("igraph")
  set.seed(6)
  xy <- rbind(cbind(stats::rnorm(50, 0, 0.1), stats::rnorm(50, 0, 0.1)), c(0.98, 0))
  g <- density_groups(xy, eps = 1, min_pts = 40)
  expect_equal(g[51], g[1])
  expect_true(g[1] > 0)
})

test_that("an island embedded in the label's own island does not trigger; grey tiers never do", {
  skip_if_not_installed("RANN"); skip_if_not_installed("igraph")
  set.seed(6)
  st <- read_label_style(system.file("extdata", "label_style_example.tsv", package = "pirlyplots"))
  big <- transform(make_cells(2000, c(0, 0), "x"), umap_1 = stats::runif(2000, -4, 4), umap_2 = stats::runif(2000, -4, 4),
                   label_main = "Carcinoma_cells")
  small <- transform(make_cells(100, c(1, 1), "x"), label_main = "Mesothelial_cells")
  ref <- rbind(big, small)[, c("umap_1", "umap_2", "label_main")]
  isl <- reference_islands(ref)
  q <- rbind(make_cells(900, c(-2, -2), "Carcinoma_cells"), make_cells(200, c(1, 1), "Carcinoma_cells"),
             make_cells(300, c(1, 1), "Excluded"))
  expect_length(choose_islands(q, "label", ref, isl, st, mode = "auto"), 0)
  expect_true(length(choose_islands(q, "label", ref, isl, st, mode = "auto", embed_size = 0)) > 0)
})
