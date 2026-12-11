example_style <- function() read_label_style(system.file("extdata", "label_style_example.tsv", package = "pirlyplots"))

test_that("label style table reads with integer order and draw layers", {
  st <- example_style()
  expect_true(all(c("label", "display", "colour_multi", "colour_single", "draw_layer") %in% names(st)))
  expect_type(st$order, "integer")
  expect_type(st$draw_layer, "integer")
})

test_that("style_for orders labels, appends unknown ones, picks the colour column", {
  st <- example_style()
  s <- style_for(st, c("Monocytes", "T_cells", "Unknown_type"))
  expect_equal(s$label, c("T_cells", "Monocytes", "Unknown_type"))
  expect_equal(s$display[3], "Unknown type")
  expect_equal(s$colour[1], st$colour_multi[st$label == "T_cells"])
  one <- style_for(st, c("T_cells", "NK_cells", "B_cells"))   # one lymphoid group: single-lineage colours
  expect_equal(one$colour, one$colour_single)
})

test_that("readable_text_colour darkens light colours only", {
  skip_if_not_installed("colorspace")
  out <- readable_text_colour(c("#F0E442", "#000000"))
  expect_false(out[1] == "#F0E442")
  expect_equal(out[2], "#000000")
})

test_that("point_size_for scales by count with a cap", {
  expect_equal(point_size_for(40000), 0.5)
  expect_equal(point_size_for(100), 0.75)
  expect_equal(point_size_for(c(20000, 5000)), c(0.5, 0.75))
})

test_that("style_for appends unknown labels to a table with extra columns", {
  st <- example_style()
  st$note <- "x"
  s <- style_for(st, c("T_cells", "New_type"))
  expect_equal(s$label, c("T_cells", "New_type"))
  expect_true(is.na(s$note[2]))
  expect_equal(s$colour[2], "#9E9E9E")
})

test_that("tile_text_color picks black on light fills and white on dark ones", {
  expect_equal(shared_colors$tile_text_color(c("#000000", "#FFFFFF", "#7a0610")), c("white", "black", "white"))
  expect_equal(shared_colors$tile_text_color(c("#E69F00", "#56B4E9")), c("black", "black"))   # mid-tones: black
  expect_equal(shared_colors$tile_text_color("#E69F00", threshold = 0.5), "white")
})

test_that("paginate_panels sizes pages from the panel size", {
  skip_if_not_installed("patchwork")
  plots <- lapply(1:7, function(k) ggplot2::ggplot())
  pg <- paginate_panels(plots, panel_w = 2.5, panel_h = 2, page_w = 8.5, page_h = 7)
  expect_equal(c(pg$ncol, pg$nrow, pg$per_page, length(pg$pages)), c(2, 2, 4, 2))
  expect_equal(c(pg$width, pg$height), c(2 * 3.4, 2 * 2.9))
})

test_that("reference_page loads current bullets for any area tag and keeps every discussion paragraph", {
  rec <- tempfile(fileext = ".md")
  writeLines(c("### Zed2020", "- **Citation:** Zed A. Title. *J* 1 (2020). PMID 123.",
               "- [UMAP2] 2026-12-10: used for layout.",
               "### Old2019", "- **Citation:** Old B. Title. *J* 2 (2019).",
               "- [UMAP2] 2026-12-10: not used",
               "### Gone2018", "- **Citation:** Gone C. Title. *J* 3 (2018).",
               "- [UMAP2] 2026-12-01: layout. Superseded 2026-12-05."), rec)
  refs <- reference_page$load(rec, "UMAP2")
  expect_equal(refs$key, "Zed2020")
  expect_equal(refs$citation, "Zed A. Title. *J* 1 (2020).")
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  one <- reference_page$page(refs, 11, 8.5, discussion = "A.<br><br>B.")
  two <- reference_page$page(refs, 11, 8.5, discussion = c("A.<br><br>B.", "C."))
  expect_equal(length(two), length(one) + 1L)
})

test_that("grey tiers come from lineage other; unlisted labels are not grey tiers", {
  st <- read_label_style(system.file("extdata", "label_style_example.tsv", package = "pirlyplots"))
  expect_true(all(c("Excluded", "QC_removed") %in% pirlyplots:::grey_labels(st)))
  s <- style_for(st, c("T_cells", "New_type"))
  expect_equal(s$lineage[s$label == "New_type"], "unlisted")
})

test_that("paginate_panels balances panels over pages within the grid limits", {
  skip_if_not_installed("patchwork")
  plots <- lapply(1:7, function(i) ggplot2::ggplot())
  pg <- paginate_panels(plots, panel_w = 2.5, panel_h = 2.5, page_w = 11, page_h = 8.5, max_ncol = 3, max_nrow = 2,
                        balance = TRUE)
  expect_equal(length(pg$pages), 2)
  expect_equal(pg$counts, c(4, 3))
  expect_equal(c(pg$ncol, pg$nrow), c(2, 2))
  expect_equal(pg$per_page, 4)
  # unbalanced keeps the old behaviour: full pages first
  pg2 <- paginate_panels(plots, panel_w = 2.5, panel_h = 2.5, page_w = 11, page_h = 8.5, max_ncol = 3, max_nrow = 2)
  expect_equal(pg2$counts, c(6, 1))
})

test_that("page_grid picks the smallest, widest grid within the limits", {
  expect_equal(unname(page_grid(4, 3, 2)), c(2, 2))
  expect_equal(unname(page_grid(3, 3, 2)), c(3, 1))
  expect_equal(unname(page_grid(5, 3, 2)), c(3, 2))
  expect_equal(unname(page_grid(1, 3, 2)), c(1, 1))
})

test_that("umap_pages writes one PDF page per balanced page", {
  skip_if_not_installed("patchwork"); skip_if_not_installed("ggrastr")
  d <- data.frame(umap_1 = rnorm(50), umap_2 = rnorm(50))
  plots <- lapply(1:7, function(i) ggplot2::ggplot(d, ggplot2::aes(umap_1, umap_2)) + ggplot2::geom_point())
  f <- tempfile(fileext = ".pdf")
  pg <- umap_pages(plots, f)
  expect_true(file.exists(f))
  expect_equal(pg$counts, c(4, 3))
  expect_gt(pg$width, pg$height)   # landscape
})

test_that("umap_pages keeps the page size with a caption", {
  skip_if_not_installed("patchwork"); skip_if_not_installed("ggrastr")
  d <- data.frame(umap_1 = rnorm(20), umap_2 = rnorm(20))
  plots <- lapply(1:3, function(i) ggplot2::ggplot(d, ggplot2::aes(umap_1, umap_2)) + ggplot2::geom_point())
  pg <- umap_pages(plots, tempfile(fileext = ".pdf"), caption = paste(rep("word", 80), collapse = " "))
  expect_equal(c(pg$width, pg$height), c(11, 8.5))
  expect_equal(c(pg$ncol, pg$nrow), c(2, 2))   # 3 panels on 2 x 2, never 1 x 3
})

test_that("umap_pages puts 5-6 panels on one legal page and others on letter pages of at most 2 x 2", {
  skip_if_not_installed("patchwork"); skip_if_not_installed("ggrastr")
  d <- data.frame(umap_1 = rnorm(20), umap_2 = rnorm(20))
  mk <- function(k) lapply(seq_len(k), function(i) ggplot2::ggplot(d, ggplot2::aes(umap_1, umap_2)) + ggplot2::geom_point())
  p6 <- umap_pages(mk(6), tempfile(fileext = ".pdf"))
  expect_equal(c(p6$width, p6$height, p6$ncol, p6$nrow, length(p6$pages)), c(14, 8.5, 3, 2, 1))
  p5 <- umap_pages(mk(5), tempfile(fileext = ".pdf"))
  expect_equal(c(p5$width, length(p5$pages)), c(14, 1))
  p4 <- umap_pages(mk(4), tempfile(fileext = ".pdf"))
  expect_equal(c(p4$width, p4$ncol, p4$nrow, length(p4$pages)), c(11, 2, 2, 1))
  p9 <- umap_pages(mk(9), tempfile(fileext = ".pdf"))
  expect_equal(c(p9$width, p9$ncol, p9$nrow), c(11, 2, 2)); expect_equal(p9$counts, c(3, 3, 3))
})
