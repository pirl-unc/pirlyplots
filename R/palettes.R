#' Shared colour palettes and colour helpers
#'
#' A list of project-agnostic palettes and helpers:
#' * `okabe_ito_8`: the Okabe-Ito eight-colour categorical palette (colour-blind safe; Okabe and Ito 2002, Wong 2011).
#' * `family_shade_palette(anchor_hex, n, amount = 40)`: `n` shades of one hue, lightened and darkened in HCL space
#'   around the anchor (needs the colorspace package).
#' * `diverging_puor`: ColorBrewer PuOr, seven steps, for signed values (log2 fold change, correlation).
#' * `p_tier_levels`, `p_tier_col`, `p_tier_text_col`: an ordinal ramp for p-value tiers and the label text colour on
#'   each tier.
#' * `q_tier_levels`, `q_tier_col`: the same ramp for BH q tiers, plus "Not in BH Family".
#' * `tile_text_color(fill_hex, threshold = 0.5)`: black or white text for a fill, by relative luminance (a starting
#'   point, not calibrated beyond the p-value ramp).
#'
#' Origin: SingleCell_Pleural_Analysis (`project_colors.R`, generic parts only), via the lab's shared plotting folder
#' (2026-11-16); there it was an environment, here a list with the same names.
#'
#' @format A named list.
#' @export
#' @examples
#' shared_colors$okabe_ito_8
#' shared_colors$tile_text_color(c("#000000", "#FFFFFF"))
shared_colors <- local({

  # Okabe-Ito eight-colour categorical base (Okabe & Ito 2002; Wong 2011): distinguishable under protanopia,
  # deuteranopia and tritanopia, for any nominal variable with up to eight levels.
  okabe_ito_8 <- c(
    black          = "#000000",
    orange         = "#E69F00",
    sky_blue       = "#56B4E9",
    bluish_green   = "#009E73",
    yellow         = "#F0E442",
    blue           = "#0072B2",
    vermillion     = "#D55E00",
    reddish_purple = "#CC79A7"
  )

  # Shades of one hue for subtypes of one family: lightened and darkened in HCL space, whose steps look even (base
  # adjustcolor() does not), centred on the anchor (odd n includes it unshaded); amount is the largest % change.
  family_shade_palette <- function(anchor_hex, n, amount = 40) {
    need_pkgs("colorspace", "family_shade_palette")
    if (n == 1) return(unname(anchor_hex))
    steps <- seq(-amount, amount, length.out = n)
    vapply(steps, function(s) {
      if (s < 0) colorspace::darken(anchor_hex, amount = -s / 100, space = "HCL")
      else       colorspace::lighten(anchor_hex, amount = s / 100, space = "HCL")
    }, character(1))
  }

  # Diverging data (log2 fold change, correlation): ColorBrewer PuOr avoids the red/green pair that colour-blind
  # readers lose. Seven steps; interpolate with colorRampPalette() for a continuous scale.
  diverging_puor <- c("#b35806", "#f1a340", "#fee0b6", "#f7f7f7", "#d8daeb", "#998ec3", "#542788")

  # Ordinal tiers: one hue, lightness falling with significance. The darkest tier takes white labels, so it can be dark;
  # p < 0.1 sits far enough from it (CIE L* 25 / 53 / 71 / 87 for the four tested tiers) to tell apart as points.
  p_tier_levels <- c("p < 0.05", "p < 0.1", "p < 0.2", "p >= 0.2", "Not Tested")
  p_tier_col    <- stats::setNames(c("#7a0610", "#e8412f", "#fc9272", "grey85", "grey97"), p_tier_levels)

  # Label text per tier, set by hand: tile_text_color() puts white on the p < 0.2 tile, which needs black, and a new
  # global threshold would have to be re-checked against every other ramp.
  p_tier_text_col <- stats::setNames(c("white", "white", "black", "black", "black"), p_tier_levels)

  # BH q tiers on the same ramp, plus "Not in BH Family" (reported with a nominal p but outside the multiple-testing
  # family, so no q): white, and plots also give it its own point shape since white is close to "Not Tested" grey97.
  q_tier_levels <- c("q < 0.05", "q < 0.1", "q < 0.2", "q >= 0.2", "Not Tested", "Not in BH Family")
  q_tier_col    <- stats::setNames(c(unname(p_tier_col), "white"), q_tier_levels)

  # Black or white text for a fill by relative luminance: a single-colour heuristic, not the WCAG contrast ratio.
  # The threshold is a starting point, not calibrated (it under-calls black on the p-tier ramp, see p_tier_text_col).
  tile_text_color <- function(fill_hex, threshold = 0.5) {
    ifelse(relative_luminance(fill_hex) > threshold, "black", "white")
  }

  list(okabe_ito_8 = okabe_ito_8, family_shade_palette = family_shade_palette, diverging_puor = diverging_puor,
       p_tier_levels = p_tier_levels, p_tier_col = p_tier_col, p_tier_text_col = p_tier_text_col,
       q_tier_levels = q_tier_levels, q_tier_col = q_tier_col, tile_text_color = tile_text_color)
})
