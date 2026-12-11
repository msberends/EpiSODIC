# The figures take their colours from EpiSODIC's own shipped palette,
# read at render time rather than copied, so a figure cannot drift from
# the dashboard, the reports and the emails it illustrates.
#
# Series convention: EpiSODIC in the brand primary, every comparator in
# the palette's own neutrals. One
# saturated colour on a plot means one thing, and a reader who knows the
# dashboard recognises it.

episodic_style <- function(path = "../../inst/config/episodic_default_style.yaml") {
  path <- normalizePath(path.expand(path), mustWork = FALSE)
  if (!file.exists(path)) {
    stop("EpiSODIC's style file is not where it was expected: ", path, call. = FALSE)
  }
  # The palette file is layered, and a colour may name a swatch or another
  # role, so it is resolved by the package's own resolver from this
  # checkout rather than read as flat keys.
  root <- normalizePath(file.path(dirname(path), "..", ".."))
  suppressMessages(pkgload::load_all(root, quiet = TRUE, export_all = TRUE))
  style <- episodic_palette_config_resolve(path)
  required <- c("primary", "primary_tint", "ink", "muted", "faint", "border", "danger", "surface")
  absent <- setdiff(required, names(style))
  if (length(absent)) {
    stop("EpiSODIC's palette resolves no ", paste(absent, collapse = ", "), call. = FALSE)
  }
  style
}

episodic_series_colours <- function(style, labels) {
  # EpiSODIC first, then the comparators in the order given, as neutrals
  # running from the palette's ink to its faint grey.
  n <- length(labels) - 1
  neutrals <- if (n == 1) style$ink else grDevices::colorRampPalette(c(style$ink, style$faint))(n)
  stats::setNames(c(style$primary, neutrals), labels)
}

episodic_theme <- function(style, base_size = 11) {
  ggplot2::theme_minimal(base_size = base_size) +
    ggplot2::theme(
      text = ggplot2::element_text(colour = style$muted),
      plot.title = ggplot2::element_text(size = base_size + 1, face = "bold", colour = style$ink),
      plot.subtitle = ggplot2::element_text(size = base_size - 1.5, colour = style$muted),
      plot.tag = ggplot2::element_text(size = base_size + 2, face = "bold", colour = style$ink),
      axis.title = ggplot2::element_text(size = base_size - 1.5, colour = style$muted),
      axis.text = ggplot2::element_text(size = base_size - 2, colour = style$muted),
      panel.grid.minor = ggplot2::element_blank(),
      panel.grid.major = ggplot2::element_line(colour = style$border, linewidth = 0.3),
      legend.position = "none",
      plot.background = ggplot2::element_rect(fill = style$surface, colour = NA)
    )
}
