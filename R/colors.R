# Colour-blind friendly default colours, as in tidyplots.
default_palette <- c("#0072B2", "#56B4E9", "#009E73", "#F5C710", "#E69F00", "#D55E00")

# Colour-blind friendly default colours for recombination sites (Paul Tol's
# muted scheme), kept apart from the box colours.
site_palette <- c("#CC6677", "#882255", "#AA4499", "#332288", "#44AA99", "#999933")

# Fill of each element: a default by name in order of first appearance, then
# the `fill` column of a table, then the colours from adjust_colors(),
# applied in the order they were given.
# Boxes and triangles draw defaults from their own palettes; ticks have none
# (NA). Elements coloured everywhere, by adjust_colors() for all schemes or
# by the `fill` column in every row, don't use up default colours.
element_fills <- function(figure, elements) {
  global <- unlist(lapply(figure$colors, function(r) if (is.null(r$schemes)) names(r$colors)))
  given <- if (is.null(elements$fill_col)) rep(FALSE, nrow(elements)) else !is.na(elements$fill_col)
  fill <- rep(NA_character_, nrow(elements))
  for (sh in c("box", "triangle")) {
    rows <- elements$shape == sh
    names <- setdiff(unique(elements$element[rows & !given]), global)
    pal <- palette_colors(if (sh == "box") default_palette else site_palette, length(names))
    fill[rows] <- unname(stats_setnames(pal, names)[elements$element[rows]])
  }
  fill[given] <- elements$fill_col[given]
  for (rule in figure$colors) {
    hit <- elements$element %in% names(rule$colors)
    if (!is.null(rule$schemes)) hit <- hit & elements$scheme %in% rule$schemes
    fill[hit] <- unname(rule$colors[elements$element[hit]])
  }
  fill
}

palette_colors <- function(pal, n) {
  if (n <= length(pal)) pal[seq_len(n)] else grDevices::colorRampPalette(pal)(n)
}

# Black or white, whichever has the higher contrast ratio with `fill`
# (WCAG relative luminance).
text_color <- function(fill) {
  rgb <- grDevices::col2rgb(fill) / 255
  lin <- ifelse(rgb <= 0.03928, rgb / 12.92, ((rgb + 0.055) / 1.055)^2.4)
  lum <- colSums(lin * c(0.2126, 0.7152, 0.0722))
  # alpha: a see-through box shows the white background
  alpha <- grDevices::col2rgb(fill, alpha = TRUE)[4, ] / 255
  lum <- lum * alpha + (1 - alpha)
  contrast_black <- (lum + 0.05) / 0.05
  contrast_white <- 1.05 / (lum + 0.05)
  unname(ifelse(contrast_black >= contrast_white, "black", "white"))
}

# A darker shade of each colour, for box outlines: the colour mixed with
# `amount` black. Transparency is kept.
darken <- function(col, amount = 0.4) {
  rgb <- grDevices::col2rgb(col, alpha = TRUE)
  out <- grDevices::rgb(
    t(round(rgb[1:3, , drop = FALSE] * (1 - amount))),
    alpha = rgb[4, ], maxColorValue = 255
  )
  # drop the alpha of opaque colours: "#005F45", not "#005F45FF"
  ifelse(rgb[4, ] == 255, substr(out, 1, 7), out)
}
