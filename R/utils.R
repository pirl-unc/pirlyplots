# Internal helpers shared across the package.

# Stops with one message format when a Suggests package that an exported function needs is not installed.
need_pkgs <- function(pkgs, fn) {
  miss <- pkgs[!vapply(pkgs, requireNamespace, logical(1), quietly = TRUE)]
  if (length(miss)) stop(fn, "() needs package(s): ", paste(miss, collapse = ", "))
}

# WCAG 2.x relative luminance of each colour (0 black to 1 white), the basis of every text-contrast choice here.
relative_luminance <- function(hex) {
  v <- grDevices::col2rgb(hex) / 255
  v <- ifelse(v <= 0.03928, v / 12.92, ((v + 0.055) / 1.055)^2.4)
  colSums(c(0.2126, 0.7152, 0.0722) * v)
}
