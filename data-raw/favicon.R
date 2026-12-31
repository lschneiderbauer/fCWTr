# Simplified version of the hex logo (see hex-logo-colour.R) for small sizes.
# The full logo is too detailed to be legible in a 16px browser tab.
#
# Run from the package root. Writes favicon.svg, favicon.ico and
# favicon-96x96.png to pkgdown/favicon. The larger icons in that directory
# show the full logo and are not touched.

library(grid)
library(magick)
library(ragg)
library(viridisLite)

out_dir <- "pkgdown/favicon"

# Geometry, in a 64 x 64 box with y pointing down (SVG convention) -----------

size <- 64
line_width <- 6
amplitude <- 25
background <- "#000000"

hex <- data.frame(
  x = c(32, 59, 59, 32, 5, 5),
  y = c(1, 16.5, 47.5, 63, 47.5, 16.5)
)

morlet <- function(x, sigma) {
  exp(-x^2) * sin(2 * pi * x * sigma)
}

# only the central peaks, without the flat tails
t <- seq(-1.05, 1.05, length.out = 241)
wave <- data.frame(
  x = seq(10, 54, length.out = length(t)),
  y = size / 2 - amplitude * morlet(t, 1)
)

# bright part of viridis only, brightest in the center
stops <- c(0, 0.25, 0.5, 0.75, 1)
stop_colours <- substr(viridis(5)[c(3, 4, 5, 4, 3)], 1, 7)

# SVG ------------------------------------------------------------------------

svg_points <- function(d) {
  paste(sprintf("%.2f,%.2f", d$x, d$y), collapse = " ")
}

writeLines(
  c(
    sprintf(
      '<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 %d %d">',
      size, size
    ),
    sprintf(
      '<defs><linearGradient id="g" gradientUnits="userSpaceOnUse" x1="%g" y1="0" x2="%g" y2="0">',
      min(wave$x), max(wave$x)
    ),
    sprintf('<stop offset="%g" stop-color="%s"/>', stops, stop_colours),
    "</linearGradient></defs>",
    sprintf('<polygon points="%s" fill="%s"/>', svg_points(hex), background),
    sprintf(
      '<polyline points="%s" fill="none" stroke="url(#g)" stroke-width="%g" stroke-linecap="round" stroke-linejoin="round"/>',
      svg_points(wave), line_width
    ),
    "</svg>"
  ),
  file.path(out_dir, "favicon.svg")
)

# PNG and ICO ----------------------------------------------------------------

# Draw once at high resolution, then scale down.
px <- 1536
master <- tempfile(fileext = ".png")

agg_png(master, width = px, height = px, res = 72, background = "transparent")
pushViewport(viewport(xscale = c(0, size), yscale = c(size, 0)))
grid.polygon(
  hex$x, hex$y,
  default.units = "native",
  gp = gpar(fill = background, col = NA)
)
# short segments with round caps, since lines cannot have a gradient colour
n <- nrow(wave)
grid.segments(
  wave$x[-n], wave$y[-n], wave$x[-1], wave$y[-1],
  default.units = "native",
  gp = gpar(
    col = colorRampPalette(stop_colours)(n - 1),
    lwd = line_width * px / size * 96 / 72, # lwd is in 1/96 inch
    lineend = "round"
  )
)
popViewport()
invisible(dev.off())

icon <- function(width) {
  image_resize(image_read(master), sprintf("%dx%d", width, width))
}

image_write(icon(96), file.path(out_dir, "favicon-96x96.png"), format = "png")
image_write(
  image_join(lapply(c(48, 32, 16), icon)),
  file.path(out_dir, "favicon.ico"),
  format = "ico"
)
