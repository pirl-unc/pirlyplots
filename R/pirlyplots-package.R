#' pirlyplots: shared plotting methods of the Personalized Immunotherapy Research Lab
#'
#' The lab's shared R plotting code, not tied to any one project or pipeline. Main parts:
#' * theme and colours: [standard_theme()], [plot_text_theme()], [shared_colors];
#' * label style tables: [read_label_style()], [style_for()], [readable_text_colour()];
#' * layout and reports: [paginate_panels()], [reference_page];
#' * embedding (UMAP) panels: [umap_label_panel()], [umap_group_panel()], [point_size_for()], [umap_backgrounds];
#' * reference-cluster tags: [tag_figure()] and the functions it calls.
#'
#' @keywords internal
#' @importFrom rlang .data
"_PACKAGE"
