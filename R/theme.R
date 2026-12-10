#' The lab's standard plot text theme
#'
#' Bold text at fixed sizes for titles, subtitles, legends and axes, and plain, left-aligned caption text. Add it
#' to a ggplot after a base theme, or use [standard_theme()], which is `theme_bw()` plus this theme.
#'
#' Text case (lab convention): plot titles and subtitles, axis titles, legend titles and legend value labels in title
#' case; captions and in-panel annotations in sentence case. The theme sets fonts only.
#'
#' Origin: SingleCell_Pleural_Analysis (`core_shared_methods.R`, `plot_text_theme`), via the lab's shared plotting
#' folder (2026-11-16). There it was a theme object; here it is a function, so the theme is built with the installed
#' ggplot2.
#'
#' @return A [ggplot2::theme()] object.
#' @export
#' @examples
#' ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg)) + ggplot2::geom_point() + ggplot2::theme_bw() + plot_text_theme()
plot_text_theme <- function() {
  ggplot2::theme(
    plot.title = ggplot2::element_text(hjust = .5, size = 12, face = "bold"),
    plot.subtitle = ggplot2::element_text(hjust = .5, size = 11, face = "bold"),
    plot.caption = ggplot2::element_text(hjust = 0, size = 11),
    plot.title.position = "panel",
    legend.title = ggplot2::element_text(size = 11, face = "bold"),
    legend.text = ggplot2::element_text(size = 8, face = "bold"),
    axis.text = ggplot2::element_text(size = 9, face = "bold"),
    axis.title = ggplot2::element_text(size = 11, face = "bold"))
}

#' The lab's standard theme
#'
#' `theme_bw()` with the bold text sizes of [plot_text_theme()].
#'
#' @return A [ggplot2::theme()] object.
#' @export
#' @examples
#' ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg)) + ggplot2::geom_point() + standard_theme()
standard_theme <- function() ggplot2::theme_bw() + plot_text_theme()
