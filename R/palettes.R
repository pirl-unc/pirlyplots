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


  # --- Okabe-Ito 8-color categorical base (Okabe & Ito 2002; Wong, Nature Methods 2011) ---
  # Colorblind-safe under protanopia/deuteranopia/tritanopia. Use directly for any nominal
  # categorical variable with <=8 levels that doesn't fit the family-shaded cell-type scheme
  # below (e.g. individual "Other" compartment subtypes).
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


  # Builds an n-color palette by lightening/darkening one anchor hue in HCL space (perceptually
  # even steps, unlike base R's adjustcolor()) - requires the colorspace package. Steps are
  # centered on the anchor (n odd includes the anchor itself unshaded); amount is the max
  # %lighten/%darken applied at the extremes.
  # Usage: shared_colors$family_shade_palette(shared_colors$okabe_ito_8["blue"], n = 5)
  family_shade_palette <- function(anchor_hex, n, amount = 40) {
    if (!requireNamespace("colorspace", quietly = TRUE)) {
      stop("family_shade_palette() requires the colorspace package")
    }
    if (n == 1) return(unname(anchor_hex))
    steps <- seq(-amount, amount, length.out = n)
    vapply(steps, function(s) {
      if (s < 0) colorspace::darken(anchor_hex, amount = -s / 100, space = "HCL")
      else       colorspace::lighten(anchor_hex, amount = s / 100, space = "HCL")
    }, character(1))
  }


  # --- Diverging (polarity) data: log2FC, Spearman rho, GAM effect direction ---
  # ColorBrewer's PuOr, a Brewer-verified colorblind-safe diverging pair (avoids red/green, the
  # specific CVD failure mode) - orange = one pole, purple = other, off-white/gray midpoint.
  # 7-step reference; interpolate with colorRampPalette(diverging_puor)(n) for a continuous
  # scale, or take the outer 2 steps of each arm for a simple 4-5 tier version.
  diverging_puor <- c("#b35806", "#f1a340", "#fee0b6", "#f7f7f7", "#d8daeb", "#998ec3", "#542788")


  # --- Ordinal discrete tiers (e.g. p-value significance tiers) ---
  # Single hue, monotone lightness, light->dark = low->high magnitude - the "ordinal" job, not
  # categorical. The darkest step was once lightened from #67000d (too dark for fixed-black overlay text); its labels
  # are white (p_tier_text_col), so it was darkened again 2026-11-04, and p < 0.1 lightened, because #a3232f / #cb181d
  # (CIE L* 36 / 43) were hard to tell apart as plot points. Now L* 25 / 53 / 71 / 87 for the four tested tiers.
  p_tier_levels <- c("p < 0.05", "p < 0.1", "p < 0.2", "p >= 0.2", "Not Tested")
  p_tier_col    <- stats::setNames(c("#7a0610", "#e8412f", "#fc9272", "grey85", "grey97"), p_tier_levels)

  # Per-tier label text color, hardcoded (decided 2026-07-27) rather than derived from
  # tile_text_color() below - Nathan found the p<0.2 tile (#fc9272, a medium pink) needed black
  # text even though it sits close to tile_text_color()'s luminance switchover point, and rather
  # than guess-and-check a new global threshold (which would need re-validating against every
  # other tile color, here and anywhere else tile_text_color() is later reused), this 5-entry
  # vector is just hand-set to what's confirmed correct for THIS ramp specifically. Revisit
  # tile_text_color()'s general threshold only if/when a future ramp needs it calibrated properly.
  p_tier_text_col <- stats::setNames(c("white", "white", "black", "black", "black"), p_tier_levels)

  # BH q tiers on the same ramp (relabelled for q), plus "Not in BH Family": fitted and reported with a nominal p but
  # outside the multiple-testing family, so it has no q (e.g. the Luminex panel level beside its analytes). White fill;
  # plots also give it its own point shape, since white sits close to "Not Tested" grey97 (2026-11-02).
  q_tier_levels <- c("q < 0.05", "q < 0.1", "q < 0.2", "q >= 0.2", "Not Tested", "Not in BH Family")
  q_tier_col    <- stats::setNames(c(unname(p_tier_col), "white"), q_tier_levels)

  # General-purpose per-tile contrast-aware label color, for future plots (not currently used by
  # the p-value tier heatmap - see p_tier_text_col above) - WCAG relative luminance of
  # `fill_hex`; returns "white" for dark fills, "black" for light fills. threshold = 0.5 is the
  # standard WCAG-adjacent cutoff (not the formal WCAG contrast ratio itself, which needs both
  # colors - this is the simpler "which single color reads on this background" heuristic used
  # for value-label overlays). NOT yet calibrated against real tile colors beyond the p-value
  # ramp above (where it under-called black - see p_tier_text_col) - treat this threshold as a
  # starting point, not a validated default, until it's checked against whatever ramp uses it.
  tile_text_color <- function(fill_hex, threshold = 0.5) {
    rgb_vals  <- grDevices::col2rgb(fill_hex) / 255
    linear    <- ifelse(rgb_vals <= 0.03928, rgb_vals / 12.92, ((rgb_vals + 0.055) / 1.055)^2.4)
    luminance <- 0.2126 * linear["red", ] + 0.7152 * linear["green", ] + 0.0722 * linear["blue", ]
    ifelse(luminance > threshold, "black", "white")
  }

  list(okabe_ito_8 = okabe_ito_8, family_shade_palette = family_shade_palette, diverging_puor = diverging_puor,
       p_tier_levels = p_tier_levels, p_tier_col = p_tier_col, p_tier_text_col = p_tier_text_col,
       q_tier_levels = q_tier_levels, q_tier_col = q_tier_col, tile_text_color = tile_text_color)
})
