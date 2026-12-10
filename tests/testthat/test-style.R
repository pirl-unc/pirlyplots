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
