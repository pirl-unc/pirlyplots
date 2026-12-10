# pirlyplots 0.0.0.9000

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
