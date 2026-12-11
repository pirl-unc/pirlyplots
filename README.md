# pirlyplots

Shared plotting methods of the Personalized Immunotherapy Research Lab (PIRL), UNC. R and ggplot2 code that is not
tied to any one project, workflow or pipeline:

* the lab's standard theme and colour palettes (`standard_theme()`, `shared_colors`);
* label style tables: display names, legend order, colours and drawing order for a categorical variable such as cell
  type (`read_label_style()`, `style_for()`);
* fixed-size panel pagination and a references page for report PDFs (`paginate_panels()`, `reference_page`);
* embedding (UMAP) panels drawn on a reference layout, with on-plot names and reference-cluster tags
  (`umap_label_panel()`, `umap_group_panel()`, `tag_figure()`), and multi-panel embedding figures as
  landscape PDF pages (up to 4 panels on letter 2 x 2, 5-6 on one legal 2 x 3 page, more balanced over letter
  pages), points rasterised (`umap_pages()`).

More plot types will be added. Code that builds models or computes embeddings lives with the analyses that own them
(for example the lab's SingleR reference repository builds the reference UMAP models); this package only draws.

## Install

```r
remotes::install_github("pirl-unc/pirlyplots")                  # development version
remotes::install_github("pirl-unc/pirlyplots", ref = "<tag>")    # a tagged release
```

Imports ggplot2, ggrepel, colorspace and rlang. Suggested, and needed by some functions: patchwork
(`paginate_panels()`, `umap_pages()`), ggrastr (`umap_pages()`), RANN and igraph (reference-cluster tags).

## Use

```r
library(pirlyplots)
style <- read_label_style(system.file("extdata", "label_style_example.tsv", package = "pirlyplots"))
p <- umap_label_panel(cells, "label", style, "Sample A", bg = reference_cells,
                      point_size = point_size_for(nrow(cells)))
```

`cells` and `reference_cells` are data frames with `umap_1` and `umap_2` (and, for `cells`, the label column). See
the help pages (`?umap_label_panel`, `?tag_figure`) for the drawing rules.

## Licence

MIT (`LICENSE.md`).

## Known gaps (v0.1.0)

Recorded by the audit before v0.1.0, not yet addressed:

* `tag_figure()` does not expose the island, density or query thresholds of the functions it calls.
* The highlight point size of tagged clusters ignores the panel's background point size; `add_island_tags()` removes
  every label-repel layer, including one a caller added.
* `umap_label_panel()` and `label_medians()` fail on empty data.
* `umap_group_panel()` orders and names its arguments differently from `umap_label_panel()` and has no `limits`.
* `paginate_panels()` leaves no width for a collected legend and does not reject `ncol <= 0`.
* `reference_page` does not wrap bold headings and checks only vertical overflow.
* No input validation in `family_shade_palette()` (`n`) or `read_label_style()` (order, colours).
* No `q_tier_text_col` to match `p_tier_text_col`.
