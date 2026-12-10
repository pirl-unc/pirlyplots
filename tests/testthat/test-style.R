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
