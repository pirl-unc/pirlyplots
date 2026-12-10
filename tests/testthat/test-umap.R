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
  ch <- choose_islands(q, "label", query_islands(q, ref, isl), isl, mode = "auto",
                       lineage = stats::setNames(st$lineage, st$label))
  expect_setequal(ch, c("Carcinoma_cells#1", "Mesothelial_cells#1"))
  tg <- island_tags(ch, st)
  expect_match(tg$key, "5% or more.*another lineage\\.\nCell types - A: Mesothelial Cells, B: Carcinoma Cells\\.$")
  expect_equal(island_tags(ch, st, mode = "Mast_cells")$key, "Cell types - A: Mesothelial Cells, B: Carcinoma Cells.")
})
