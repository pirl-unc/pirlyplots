# pirlyplots

Shared plotting methods of the Personalized Immunotherapy Research Lab (PIRL), UNC. R and ggplot2 code that is not
tied to any one project, workflow or pipeline:

* the lab's standard theme and colour palettes (`standard_theme()`, `shared_colors`);
* label style tables: display names, legend order, colours and drawing order for a categorical variable such as cell
  type (`read_label_style()`, `style_for()`);
* fixed-size panel pagination and a references page for report PDFs (`paginate_panels()`, `reference_page`);
* embedding (UMAP) panels drawn on a reference layout, with on-plot names and reference-cluster tags
  (`umap_label_panel()`, `umap_group_panel()`, `tag_figure()`).

More plot types will be added. Code that builds models or computes embeddings lives with the analyses that own them
(for example the lab's SingleR reference repository builds the reference UMAP models); this package only draws.

## Install

```r
remotes::install_github("pirl-unc/pirlyplots")                  # development version
remotes::install_github("pirl-unc/pirlyplots", ref = "<tag>")    # a tagged release
```

Imports ggplot2, ggrepel and rlang. Suggested, and needed by some functions: colorspace (`umap_label_panel()`,
`readable_text_colour()`, `family_shade_palette()`), patchwork (`paginate_panels()`), RANN and igraph
(reference-cluster tags).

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
