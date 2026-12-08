# examples/shape_examples.R
# Walk-through of the palette-warping shapes.
# Run from the package root:  source("examples/shape_examples.R")  (after devtools::install())
# Needs: ggplot2 (>= 3.5), scales (>= 1.3), scico, patchwork; terra optional (section 6)
#

library(ggplot2); library(patchwork)
library(warpyourpal)

set.seed(1)
dir.create("examples/out", showWarnings = FALSE, recursive = TRUE)

# =============================================================================
# 0. Data: smooth synthetic, right-skewed variable
# =============================================================================
g <- expand.grid(x = seq(0, 1, len = 300), y = seq(0, 1, len = 300))
g$value <- 20 + 3000 * exp(-((g$x - .3)^2 + (g$y - .6)^2) / .05) +
            700  * exp(-((g$x - .8)^2 + (g$y - .2)^2) / .02) +
            300  * g$x + 40 * (1 + sin(8 * g$x) * cos(6 * g$y))

limits   <- c(0, 3200)                       # data values at the two palette ends
palette  <- "batlow"
u_sample <- sample(g$value, 3000) / diff(limits)   # data in 0-1 units, for the rugs

# One comparison figure: top row = the shape f(u) with the data rug,
# bottom row = the map drawn with that shape. Used for sections 2-5.
compare_shapes <- function(shapes, file, width = 3 * length(shapes), height = 7.5) {
  top <- lapply(shapes, function(s) {
    cv <- data.frame(u = seq(0, 1, length.out = 400)); cv$t <- s$f(cv$u)
    ggplot(cv, aes(u, t)) +
      geom_abline(linetype = 2, colour = "grey60") +
      geom_path(aes(colour = t), linewidth = 2) +
      geom_rug(data = data.frame(u = u_sample), aes(x = u), inherit.aes = FALSE,
               alpha = .08, sides = "b") +
      scale_colour_gradientn(colours = scico::scico(256, palette = palette), guide = "none") +
      labs(title = s$name, x = "data (fraction of range)", y = "palette position") +
      theme_minimal(base_size = 10) + theme(aspect.ratio = 1)
  })
  bottom <- lapply(shapes, function(s) {
    ggplot(g, aes(x, y, fill = value)) +
      geom_raster(interpolate = TRUE) +
      scale_fill_warp(s, limits = limits, palette = palette, name = "value") +
      coord_equal() + theme_void(base_size = 10) +
      theme(legend.position = "bottom", legend.key.width = unit(1.1, "cm"),
            legend.key.height = unit(.3, "cm"))
  })
  fig <- wrap_plots(c(top, bottom), nrow = 2)
  ggsave(file, fig, width = width, height = height, dpi = 150)
  if (interactive()) print(fig)
  invisible(fig)
}

# =============================================================================
# 1. Look at single shapes
# =============================================================================
shape_power(0.4)                       # print: data fraction -> palette position
shape_plot(shape_wave(2, strength = 0.9))    # left: the shape, right: its emphasis (slope)

shape_gallery(list(shape_linear(), shape_power(2), shape_power(.5), shape_exp(3),
                   shape_exp(-3), shape_wave(1), shape_wave(2), shape_bump(0, .1)))

# =============================================================================
# 2. Shape families on the same data
#    - power / exp < 0 / bump all emphasise the low end, in different ways
#    - wave(1) = U, wave(2) = W
# =============================================================================
compare_shapes(
  list(shape_linear(),
       shape_power(.4),
       shape_exp(-4),
       shape_bump(0, .12),
       shape_wave(1),
       shape_wave(2)),
  "examples/out/01_families.png")

# =============================================================================
# 3. Strength of a W:  0 = linear, 1 = maximal  (peak/valley ratio = 1 / (1 - strength))
# =============================================================================
compare_shapes(
  list(shape_linear(),
       shape_wave(2, strength = .5),
       shape_wave(2, strength = .9),
       shape_wave(2, strength = .99)),
  "examples/out/02_wave_strength.png")

# =============================================================================
# 4. Strength and width of a bump on the low end
# =============================================================================
compare_shapes(
  list(shape_bump(0, .12, strength = .8),
       shape_bump(0, .12, strength = .97),
       shape_bump(0, .05, strength = .97),
       shape_bump(0, .30, strength = .97)),
  "examples/out/03_bump_strength_width.png")

# =============================================================================
# 5. Flip, custom function, custom emphasis
# =============================================================================
compare_shapes(
  list(shape_power(.4),
       shape_flip(shape_power(.4)),                                   # emphasise the HIGH end instead
       shape_custom(function(u) sqrt(u) * (1 + u), name = "sqrt(u)(1+u)"),   # any monotone function
       shape_density(function(u) 0.05 + exp(-6 * u), name = "exp emphasis")), # you give emphasis, we integrate
  "examples/out/04_flip_custom.png")

# =============================================================================
# 5b. Shapes estimated from the data's own density
#     strength 0 = linear, 1 = full histogram equalisation (equal area per colour).
#     The shape remembers its limits, so scale_fill_warp() needs no `limits` here;
#     compare_shapes() passes them explicitly, which gives the same result.
# =============================================================================
compare_shapes(
  list(shape_linear(),
       shape_data(g$value, limits = limits, strength = .5),
       shape_data(g$value, limits = limits, strength = .8),
       shape_data(g$value, limits = limits, strength = 1)),
  "examples/out/04b_from_data.png")

# very strong hand-made W via contrast (peak/valley ratio) instead of strength
compare_shapes(
  list(shape_wave(2, contrast = 5),
       shape_wave(2, contrast = 50),
       shape_wave(2, contrast = 500)),
  "examples/out/04c_contrast.png")

# =============================================================================
# 5d. Two kinds of "opposite": flip (180-degree rotation) vs inverse (mirror along 1:1 line)
#     inverse turns an emphasis into a de-emphasis at the same place
# =============================================================================
compare_shapes(
  list(shape_power(.4),
       shape_flip(shape_power(.4)),       # emphasis moves from the low to the high end
       shape_inverse(shape_power(.4)),    # = power(2.5): low end compressed
       shape_bump(0, .12),
       shape_inverse(shape_bump(0, .12))),  # low end squeezed instead of stretched
  "examples/out/04d_flip_vs_inverse.png")

# =============================================================================
# 5e. Bulge: follow the 1:1 line, leave it in a smooth bell, return to it
# =============================================================================
compare_shapes(
  list(shape_bulge(.5, .25, .9),     # starting point
       shape_bulge(.3, .25, .9),     # only the centre moved
       shape_bulge(.5, .4, .9),      # only the window widened
       shape_bulge(.5, .25, -.9)),   # only the sign flipped
  "examples/out/04e_bulge.png")

# =============================================================================
# 6. Same shape outside ggplot2: terra / base graphics
# =============================================================================
if (requireNamespace("terra", quietly = TRUE)) {
  r  <- terra::rast(matrix(g$value, 300, 300, byrow = TRUE)[300:1, ])   # terra row 1 = top
  wc <- warp_colours(shape_power(.4), limits)
  png("examples/out/05_terra.png", width = 1400, height = 700, res = 150)
  par(mfrow = c(1, 2))
  terra::plot(r, main = "linear (default)")
  terra::plot(r, col = wc$col, breaks = wc$breaks, main = "power(0.4)")
  dev.off()
}

# =============================================================================
# 7. Other palettes: any scico name, or any function(n) -> colours
# =============================================================================
ggplot(g, aes(x, y, fill = value)) +
  geom_raster(interpolate = TRUE) +
  scale_fill_warp(shape_power(.4), limits = limits, palette = "roma", name = "value") +
  coord_equal() + theme_void()
ggsave("examples/out/06_palette_roma.png", width = 5, height = 5, dpi = 150)

# a function works too, e.g. viridis from the viridisLite package:
# scale_fill_warp(shape_power(.4), limits = limits, palette = viridisLite::viridis)
