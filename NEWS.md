# pirlyplots (development version)

* `umap_pages()` (new): figures of embedding panels as one PDF of landscape pages, layout chosen from the panel
  count (up to 4: letter pages of at most 2 x 2, 3 panels on 2 x 2; 5-6: one legal page, 2 x 3; 7 or more: balanced
  letter pages of at most 2 x 2), square panels sized to the grid, every page at the full page size, an optional
  caption on every page, point layers rasterised with ggrastr (new Suggests) (2026-12-10, rule revised 2026-12-11).
* `paginate_panels()` gains `max_ncol`, `max_nrow`, `balance` and `legend_w`, and returns `counts` (panels per page);
  defaults keep the old layout.

# pirlyplots 0.1.0

* First version (2026-12-10), migrated from the lab's shared plotting folder (`plot_theme.R`, `palettes.R`,
  `paginate_panels.R`, `reference_page.R`) and the UMAP drawing code of the `references/singler` repository
  (`helpers/umap_models.R`, test 28).
* Changes in the move: `plot_text_theme` is a function (was a theme object); `shared_colors` is a list (was an
  environment); `load_plot_style()` (sourcing style files from a folder) is not included, since a package replaces
  the folder; grey tier names and the lymphoid lineage grouping are parameters with the old values as defaults.
* The tag caption key states the automatic rule (share of a sample label on another lineage's cluster).
* Multi-panel figures: a reference label tagged in any panel is tagged in every panel (all its clusters).
* Tag caption wording: the rule sentence, then "Cell types - A: ..." on its own line.
* Audit fixes: `style_for()` accepts style tables with extra columns when it appends labels missing from the table;
  `reference_page$load()` accepts area tags with any characters (for example digits); `reference_page$page()` uses
  every element of a `discussion` vector; a missing suggested package gives one message format,
  "`<function>() needs package(s): <package>`".
* Plotting fixes: `plotmath_string()` escapes backslashes (text such as `CD4\CD8` no longer fails to parse);
  `add_island_tags()` draws the highlighted reference cells under the data cells also on panels without a
  background; `choose_islands()` accepts `NA` in the label column; island ids are parsed at their final `#<k>`, so
  labels may contain `#`. Tagging (`choose_islands()`, `query_islands()`, `density_groups()`) runs faster with the
  same results.
* `plot_text_theme()` (and so `standard_theme()`): captions are plain, not bold.
* colorspace moved from Suggests to Imports (needed by `umap_label_panel()`).
* `tile_text_color()` picks black or white by the higher contrast ratio (`threshold` keeps the old fixed rule).
* Grey tiers come from the style table (lineage `other`): drawn faint, unnamed, never trigger tags. Removed:
  `umap_label_panel(faint_labels, unnamed_labels)`, `choose_islands(ignore, lineage)`, the unused `bg_style` of
  `add_island_tags()` and `tag_figure()`. Labels missing from the style table get lineage `unlisted`.
* `choose_islands()` takes `ref` and `style` (computes the cell islands itself) and skips islands embedded in the
  data label's own island (`embed_size`, `embed_share`, `embed_r`). `tag_figure()` gains `highlight_colour` and
  `highlight_name` (named in the caption).
* `plot_text_theme()`: captions left-aligned.
