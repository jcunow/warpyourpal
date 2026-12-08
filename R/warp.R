# R/warp.R
# -----------------------------------------------------------------------------
# DESCRIPTION needs:
#   Imports: ggplot2 (>= 3.5.0), scales (>= 1.3.0), scico, graphics, stats
#   Suggests: terra
# Then run devtools::document() to build NAMESPACE and the .Rd files.
# -----------------------------------------------------------------------------

#' @importFrom stats approxfun
#' @importFrom graphics par abline segments
NULL

# =============================================================================
# Internal helpers
# =============================================================================

# palette: a scico name, a vector of colours, or any function(n) returning n colours
#' @noRd
.pal <- function(palette, n) {
  if (is.function(palette)) return(palette(n))
  if (is.character(palette) && length(palette) > 1) {
    return(grDevices::colorRampPalette(palette)(n))      # interpolate between given colours
  }
  scico::scico(n, palette = palette)
}

#' @noRd
.grid <- function() seq(0, 1, length.out = 2001)

# Wrap f / inv so they accept anything and clamp to [0, 1]
#' @noRd
new_shape <- function(f, inv, name) {
  clamp <- function(x) pmin(pmax(x, 0), 1)
  structure(
    list(f = function(u) f(clamp(u)), inv = function(t) inv(clamp(t)), name = name, limits = NULL),
    class = "palshape"
  )
}

# Any increasing curve sampled on the grid -> shape with a numeric inverse
#' @noRd
.from_grid <- function(u, y, name) {
  y <- (y - y[1]) / (y[length(y)] - y[1])
  if (any(diff(y) <= 0)) {
    stop("shape must be strictly increasing (a density must be > 0 everywhere)", call. = FALSE)
  }
  new_shape(approxfun(u, y), approxfun(y, u), name)
}

# Emphasis strength in [0, 1], or a peak/valley ratio `contrast` >= 1
# (strength = 1 - 1 / contrast). Capped just below 1 so the shape stays invertible.
#' @noRd
.strength <- function(strength, contrast = NULL) {
  if (!is.null(contrast)) {
    if (!is.numeric(contrast) || length(contrast) != 1 || contrast < 1) {
      stop("`contrast` must be a single number >= 1", call. = FALSE)
    }
    return(min(1 - 1 / contrast, 0.9999))
  }
  if (!is.numeric(strength) || length(strength) != 1 || strength < 0 || strength > 1) {
    stop("`strength` must be a single number between 0 and 1", call. = FALSE)
  }
  min(strength, 0.9999)
}

# Strength keeps counting after the valleys are flat. With a fixed pattern width the shape
# saturates: 0.9 and 0.99 look the same, because both already put almost nothing into the
# valleys. So stronger also means narrower peaks: the pattern is raised to (1 - s)^-0.35,
# i.e. x1 at s = 0, about x2.2 at 0.9, x5 at 0.99.
#' @noRd
.narrow <- function(s) (1 - s)^-0.35

# =============================================================================
# Shapes
# =============================================================================

# Optional data limits: turn a centre and width given in data units into fractions of the range.
#' @noRd
.to_unit <- function(center, width, limits) {
  if (is.null(limits)) return(list(center = center, width = width))
  if (!is.numeric(limits) || length(limits) != 2 || limits[2] <= limits[1]) {
    stop("`limits` must be two increasing numbers", call. = FALSE)
  }
  list(center = (center - limits[1]) / diff(limits), width = width / diff(limits))
}

# Gaussian smoothing of a curve sampled on an even grid over [0, 1]; `sd_frac` is the standard
# deviation as a fraction of the range. The ends are reflected so the curve is not pulled down.
#' @noRd
.smooth_curve <- function(y, sd_frac) {
  n <- length(y); sd <- sd_frac * (n - 1)
  if (sd < 0.5) return(y)
  k <- min(ceiling(4 * sd), n - 1)
  w <- stats::dnorm(-k:k, sd = sd); w <- w / sum(w)
  ext <- c(rev(y[1:k]), y, rev(y[(n - k + 1):n]))
  as.numeric(stats::filter(ext, w))[(k + 1):(k + n)]
}

#' Palette shapes
#'
#' A *shape* describes how a colour palette is stretched across your data. It is
#' a monotone function `f` from `[0, 1]` to `[0, 1]` (data, rescaled to the unit
#' interval, to position in the palette) together with its inverse. The identity
#' (`shape_linear()`) gives an ordinary, uniform palette. Wherever `f` is steep,
#' small data differences get a large colour change; where it is flat, they get
#' little.
#'
#' Most shapes know nothing about your data range. The range is given later, to
#' [scale_fill_warp()] or [warp_colours()], so one shape can be reused for
#' different variables. The exception is [shape_data()], which is estimated from
#' your data and remembers the limits it was built with.
#'
#' @section Three ways to define a shape:
#' * **By `f` itself**: [shape_power()] and [shape_exp()].
#' * **By emphasis** (how much palette each slice of data receives, the
#'   derivative of `f`): [shape_wave()], [shape_bump()] and [shape_density()].
#'   `f` is the normalised cumulative integral of that emphasis, and the inverse
#'   is computed numerically.
#' * **From your data**: [shape_data()] sets the emphasis from the data density.
#'
#' @name shapes
#' @family shapes
NULL

#' Linear (uniform) shape
#'
#' The default: every data value gets the same share of the palette.
#'
#' @return A `palshape` object.
#' @family shapes
#' @export
#' @examples
#' shape_linear()
shape_linear <- function() new_shape(identity, identity, "linear")

#' Power shape
#'
#' `f(u) = u^p`. Values of `p` above 1 give high data values more of the
#' palette (`p = 2` is quadratic); values below 1 give low data values more
#' (`p = 0.5` is a square root, `p = 1/3` a cube root).
#'
#' @param p Exponent, a single positive number. Default `2`.
#' @return A `palshape` object.
#' @family shapes
#' @export
#' @examples
#' shape_power(2)    # emphasise high values
#' shape_power(0.4)  # emphasise low values (right-skewed data)
shape_power <- function(p = 2) {
  stopifnot(is.numeric(p), length(p) == 1, p > 0)
  new_shape(function(u) u^p, function(t) t^(1 / p), paste0("power(", signif(p, 3), ")"))
}

#' Exponential shape
#'
#' `f(u) = (exp(k u) - 1) / (exp(k) - 1)`. Positive `k` gives high data values
#' more of the palette; negative `k` gives low values more (log-like). `k = 0`
#' is linear. Larger `abs(k)` means a stronger effect.
#'
#' @param k Steepness, a single number. Default `3`.
#' @return A `palshape` object.
#' @family shapes
#' @export
#' @examples
#' shape_exp(3)   # emphasise high values
#' shape_exp(-4)  # emphasise low values (log-like)
shape_exp <- function(k = 3) {
  stopifnot(is.numeric(k), length(k) == 1)
  if (abs(k) < 1e-8) return(shape_linear())
  new_shape(
    function(u) expm1(k * u) / expm1(k),
    function(t) log1p(t * expm1(k)) / k,
    paste0("exp(", signif(k, 3), ")")
  )
}

#' Wave shape (U, W, ...)
#'
#' Emphasis that repeats across the data range: `n = 1` gives a **U** (lots of
#' palette at both ends, little in the middle), `n = 2` gives a **W** (peaks at
#' both ends and in the middle), and so on.
#'
#' The emphasis is `(1 - strength) + strength * w(u)`, where `w` is the wave
#' scaled to peak at 1. The ratio between the busiest and the quietest part is
#' therefore `1 / (1 - strength)`: `strength = 0.5` is 2x, `0.8` is 5x, `0.9`
#' is 10x. For very strong effects it is easier to give that ratio directly
#' with `contrast`. Above about 10x the valleys are already nearly flat, so
#' stronger values also make the peaks narrower (the wave is raised to the power
#' `(1 - strength)^-0.35`: 1 at 0, about 2.2 at 0.9, 5 at 0.99). That keeps the
#' effect growing instead of saturating.
#'
#' @param n Number of U shapes: `1` = U, `2` = W. Any positive number.
#' @param strength Between 0 (linear) and 1 (maximal; capped at 0.9999 so the
#'   shape stays invertible). Default `0.8`.
#' @param sharpness Only for `shape_wave()`. The wave pattern is raised to this
#'   power: `1` is a plain cosine, larger values make the peaks narrower and the
#'   valleys wider, so the transitions are sharper, even at the same
#'   `strength`. Default `1`.
#' @param contrast Peak-to-valley ratio, at least 1. An alternative to
#'   `strength` (`contrast = 10` equals `strength = 0.9`); takes priority if
#'   both are given.
#' @return A `palshape` object.
#' @family shapes
#' @export
#' @examples
#' shape_wave(1)                  # U
#' shape_wave(2, strength = 0.5)  # gentle W
#' shape_wave(2, contrast = 200)  # very sharp W
shape_wave <- function(n = 1, strength = 0.8, contrast = NULL, sharpness = 1) {
  stopifnot(is.numeric(n), length(n) == 1, n > 0,
            is.numeric(sharpness), length(sharpness) == 1, sharpness >= 1)
  s   <- .strength(strength, contrast)
  tag <- if (is.null(contrast)) paste0("s=", signif(strength, 3)) else paste0("x", signif(contrast, 3))
  if (sharpness != 1) tag <- paste0(tag, ", k=", signif(sharpness, 3))
  shape_density(
    function(u) (1 - s) + s * ((1 + cos(2 * pi * n * u)) / 2)^(sharpness * .narrow(s)),
    paste0("wave(n=", signif(n, 3), ", ", tag, ")")
  )
}

#' Bump shape
#'
#' Extra palette around one place in the data range, e.g. the low end of a
#' skewed variable, or a threshold you care about.
#'
#' The emphasis is `(1 - strength) + strength * exp(-(u - center)^2 / (2 width^2))`.
#' The ratio between the bump and the background is `1 / (1 - strength)`. Beyond
#' about 10x the background is already nearly flat, so stronger values also
#' narrow the bump: its width is divided by `(1 - strength)^-0.175` (about 1.5 at
#' 0.9, 2.2 at 0.99), so the effect keeps growing.
#'
#' @param center Where the bump sits, as a fraction of the data range
#'   (`0` = lower limit, `1` = upper limit), or as a data value if `limits` is
#'   given. Default `0`.
#' @param width Standard deviation of the bump, as a fraction of the range, or
#'   in data units if `limits` is given. Default `0.15`.
#' @param limits Optional data limits, two numbers. If given, `center` and
#'   `width` are in data units instead of fractions of the range, and the shape
#'   stores the limits so the scale needs no `limits` argument.
#' @inheritParams shape_wave
#' @param strength Between 0 (linear) and 1 (maximal; capped at 0.9999).
#'   Default `0.9`.
#' @return A `palshape` object.
#' @family shapes
#' @export
#' @examples
#' shape_bump(0, 0.1)                    # strong focus on the low end
#' shape_bump(0.5, 0.1, strength = 0.7)  # moderate focus on the middle
#' shape_bump(300, 150, limits = c(0, 3200))  # focus around the data value 300
shape_bump <- function(center = 0, width = 0.15, strength = 0.9, contrast = NULL, limits = NULL) {
  stopifnot(is.numeric(center), length(center) == 1,
            is.numeric(width), length(width) == 1, width > 0)
  s   <- .strength(strength, contrast)
  tag <- if (is.null(contrast)) paste0("s=", signif(strength, 3)) else paste0("x", signif(contrast, 3))
  lab <- paste0("bump(", signif(center, 3), ", ", signif(width, 3), ", ", tag, ")")
  un  <- .to_unit(center, width, limits)
  center <- un$center; width <- un$width
  out <- shape_density(
    function(u) (1 - s) + s * exp(-0.5 * .narrow(s) * ((u - center) / width)^2),
    lab
  )
  out$limits <- limits
  out
}

#' Shape from an emphasis (density) function
#'
#' The general version of [shape_wave()] and [shape_bump()]: you say how much
#' palette each slice of the data should get, and `f` is the normalised
#' cumulative integral. The inverse is computed numerically.
#'
#' @param d A vectorised function on `[0, 1]` returning **strictly positive**
#'   values. Larger value = more palette for that part of the data.
#' @param name Label used in print and plot output.
#' @return A `palshape` object.
#' @family shapes
#' @export
#' @examples
#' # emphasis rising linearly towards high values
#' shape_density(function(u) 0.05 + u)
shape_density <- function(d, name = "density") {
  stopifnot(is.function(d))
  u    <- .grid()
  dens <- d(u)
  if (anyNA(dens) || any(dens <= 0)) {
    stop("`d` must return strictly positive values on [0, 1]", call. = FALSE)
  }
  y <- c(0, cumsum((dens[-1] + dens[-length(u)]) / 2 * diff(u)))
  .from_grid(u, y, name)
}

#' Shape estimated from the data density
#'
#' Gives more palette to the values where your data actually are. The emphasis
#' is the kernel density of `x` (rescaled to `limits`), raised to `strength`:
#'
#' * `strength = 0`: linear, the density is ignored.
#' * `strength = 1`: full histogram equalisation. Every colour covers about the
#'   same number of observations (or the same area of a map).
#' * in between: a compromise, which is usually what you want. Full
#'   equalisation squeezes rare but real extremes into a few colours and can
#'   make noise in dense regions look like structure.
#' * `strength < 0`: the opposite. Rare values get the most palette, e.g. the
#'   high tail of a right-skewed variable. `floor` limits how extreme this gets: an
#'   empty region gets at most `floor^strength` times the average emphasis
#'   (`0.05^-0.5` is about 4.5x). This is not the same as `shape_inverse(shape_data(x))`,
#'   which mirrors the curve along the diagonal; the two can look similar for a
#'   simple skewed variable, but only the negative strength is defined by the
#'   data density.
#'
#' The density is estimated with reflection at both ends, so it is not biased
#' down near the limits, and the emphasis is smoothed once more (`smooth`) so
#' the shape is a gentle curve, not a copy of the histogram. The returned shape
#' stores `limits`, which
#' [scale_fill_warp()], [scale_colour_warp()], [as_trans()] and
#' [warp_colours()] then use by default.
#'
#' @param x Numeric vector of data (a raster's values work too). Missing and
#'   non-finite values are dropped; more than 100,000 values are subsampled.
#' @param limits Data values at the two ends of the palette. Default
#'   `range(x)`. Values outside are ignored for the estimate.
#' @param strength Between -1 and 1, see above. Negative values give more
#'   palette to where the data are rare. Default `0.5`.
#' @param adjust Bandwidth multiplier for the density estimate. Larger gives a
#'   smoother shape. Default `1`.
#' @param floor Smallest emphasis, relative to the average density, so that
#'   empty parts of the range still get some palette and the shape stays
#'   invertible. Default `0.05`.
#' @param smooth Extra smoothing of the emphasis, as a fraction of the data range
#'   (the standard deviation of a Gaussian smoother). Larger gives a gentler
#'   shape; `0` switches it off. Default `0.05`.
#' @return A `palshape` object that carries `limits`.
#' @family shapes
#' @export
#' @examples
#' set.seed(1)
#' x <- rgamma(5000, shape = 1.5, scale = 400)   # right-skewed
#' s <- shape_data(x, strength = 0.6)
#' s
#' shape_plot(s)
shape_data <- function(x, limits = range(x, na.rm = TRUE), strength = 0.5,
                       adjust = 1, floor = 0.05, smooth = 0.05) {
  stopifnot(is.numeric(x), is.numeric(limits), length(limits) == 2, limits[2] > limits[1],
            is.numeric(adjust), length(adjust) == 1, adjust > 0,
            is.numeric(floor), length(floor) == 1, floor > 0,
            is.numeric(smooth), length(smooth) == 1, smooth >= 0, smooth < 0.5)
  stopifnot(is.numeric(strength), length(strength) == 1, abs(strength) <= 1)
  s <- sign(strength) * .strength(abs(strength))
  x <- x[is.finite(x)]
  if (length(x) > 1e5) x <- sample(x, 1e5)
  u <- (x - limits[1]) / diff(limits)
  u <- u[u >= 0 & u <= 1]
  if (length(u) < 10 || length(unique(u)) < 3) {
    stop("need at least 10 values (3 distinct) inside `limits`", call. = FALSE)
  }
  # reflect at 0 and 1 so the estimate is not pulled down near the limits
  dens <- stats::density(c(-u, u, 2 - u), bw = stats::bw.nrd0(u), adjust = adjust,
                         from = 0, to = 1, n = 512)
  le  <- s * log(pmax(dens$y / mean(dens$y), floor))   # log emphasis; 0 = same as uniform
  le  <- .smooth_curve(le, smooth)                     # gentle curve, no spikes in the tails
  out <- shape_density(approxfun(dens$x, exp(le), rule = 2), paste0("data(s=", signif(strength, 3), ")"))
  out$limits <- limits
  out
}

#' Bulge shape: follow the diagonal, deviate, return
#'
#' The curve follows the 1:1 line (a uniform palette), leaves it in a smooth
#' bell-shaped bulge around `center`, and returns to the 1:1 line:
#' `f(u) = u + h(u)`, where `h` is a raised-cosine bell of half-width `width`
#' that is exactly zero outside `center +/- width`. Outside that window the
#' palette is uniform. Inside it, the data on one side of `center` get more
#' palette and the data on the other side get less, by the same total, so
#' nothing is shifted outside the window.
#'
#' The slope of the shape stays between `1 - abs(strength)` and
#' `1 + abs(strength)`: at `strength = 0.5` the steepest part gives 1.5x and the
#' flattest 0.5x the palette of a uniform shape. A positive `strength` puts the
#' extra palette below `center`, a negative one above it.
#'
#' Compare [shape_bump()], which adds emphasis inside the bump but does not
#' follow the diagonal outside it.
#'
#' @param center Middle of the window, as a fraction of the data range, or as a
#'   data value if `limits` is given. Default `0.5`.
#' @param width Half-width of the window, as a fraction of the range, or in data
#'   units if `limits` is given. `center - width` and `center + width` must lie
#'   within the data range. Default `0.3`.
#' @param limits Optional data limits, two numbers, as in [shape_bump()].
#' @param strength Between -1 and 1 (exclusive), see above. Default `0.5`.
#' @return A `palshape` object.
#' @family shapes
#' @export
#' @examples
#' shape_bulge(0.3, 0.25, 0.5)    # extra palette below 0.3, less above, uniform elsewhere
#' shape_bulge(0.7, 0.25, -0.5)   # the other way round
shape_bulge <- function(center = 0.5, width = 0.3, strength = 0.5, limits = NULL) {
  stopifnot(is.numeric(center), length(center) == 1,
            is.numeric(width), length(width) == 1, width > 0,
            is.numeric(strength), length(strength) == 1, abs(strength) < 1)
  lab <- paste0("bulge(", signif(center, 3), ", ", signif(width, 3), ", s=", signif(strength, 3), ")")
  un  <- .to_unit(center, width, limits)
  center <- un$center; width <- un$width
  if (center - width < 0 || center + width > 1) {
    stop("`center` +/- `width` must lie within the data range", call. = FALSE)
  }
  height <- strength * 2 * width / pi       # keeps the slope within 1 -/+ strength
  out <- shape_custom(
    function(u) {
      z <- (u - center) / width
      u + height * ifelse(abs(z) < 1, 0.5 * (1 + cos(pi * z)), 0)
    },
    name = lab
  )
  out$limits <- limits
  out
}

#' Pivot shape: choose where the middle of the palette falls
#'
#' Sends the data fraction `pivot` to the middle of the palette (position 0.5)
#' with a smooth, monotone curve through (0, 0), (`pivot`, 0.5) and (1, 1).
#' `pivot = 0.5` is uniform.
#'
#' This is the shape for **diverging palettes**, where the middle is the neutral
#' colour. With `pivot > 0.5` the first half of the palette (e.g. the blue of
#' `vik`) is spread over more of the data range and the second half (the red)
#' over less, so blue gets more room in the colour bar and on the map. With
#' `pivot < 0.5` it is the other way round. The price is that a data step in
#' the larger half changes the colour less than before. It also works with a
#' sequential palette: half of the palette for everything below the pivot.
#'
#' @param pivot Data fraction (between 0 and 1, exclusive) that gets the
#'   middle of the palette, or a data value if `limits` is given. Default `0.5`.
#' @param limits Optional data limits, two numbers, as in [shape_bump()].
#' @return A `palshape` object.
#' @family shapes
#' @export
#' @examples
#' shape_pivot(0.7)   # blue half of vik over 70 % of the range, red over 30 %
#' shape_pivot(0.3)   # the other way round
#' shape_pivot(2240, limits = c(0, 3200))   # the same as 0.7, in data units
shape_pivot <- function(pivot = 0.5, limits = NULL) {
  stopifnot(is.numeric(pivot), length(pivot) == 1)
  lab <- paste0("pivot(", signif(pivot, 3), ")")
  pivot <- .to_unit(pivot, 1, limits)$center
  stopifnot(pivot > 0, pivot < 1)
  out <- if (abs(pivot - 0.5) < 1e-8) {
    shape_linear()
  } else {
    shape_custom(stats::splinefun(c(0, pivot, 1), c(0, 0.5, 1), method = "monoH.FC"), name = lab)
  }
  out$limits <- limits
  out
}

#' Custom shape
#'
#' Bring your own function. `f` must be strictly increasing on `[0, 1]`. If you
#' do not supply the inverse it is computed numerically, and `f` is rescaled so
#' that `f(0) = 0` and `f(1) = 1`.
#'
#' @param f A vectorised function on `[0, 1]`.
#' @param inv Optional exact inverse of `f`. If supplied, `f` and `inv` are
#'   used as they are (you are responsible for `f(0) = 0`, `f(1) = 1`).
#' @param name Label used in print and plot output.
#' @return A `palshape` object.
#' @family shapes
#' @export
#' @examples
#' shape_custom(function(u) sqrt(u) * (1 + u))
#'
#' # through anchor points (data fraction -> palette position)
#' shape_custom(splinefun(c(0, .1, .3, .6, 1), c(0, .35, .6, .85, 1),
#'                        method = "monoH.FC"))
shape_custom <- function(f, inv = NULL, name = "custom") {
  stopifnot(is.function(f))
  if (!is.null(inv)) return(new_shape(f, inv, name))
  u <- .grid()
  .from_grid(u, f(u), name)
}

#' Flip a shape
#'
#' Swaps the roles of low and high data values: `f_flipped(u) = 1 - f(1 - u)`.
#' This is a 180-degree rotation of the curve about the centre of the plot, so
#' `shape_flip(shape_power(0.4))` emphasises high values as strongly as
#' `shape_power(0.4)` emphasises low ones. For the mirror image along the 1:1
#' line (the inverse function) see [shape_inverse()].
#'
#' @param shape A `palshape` object.
#' @return A `palshape` object.
#' @family shapes
#' @export
#' @examples
#' shape_flip(shape_power(0.4))
shape_flip <- function(shape) {
  stopifnot(inherits(shape, "palshape"))
  out <- new_shape(
    function(u) 1 - shape$f(1 - u),
    function(t) 1 - shape$inv(1 - t),
    paste0("flip(", shape$name, ")")
  )
  out$limits <- shape$limits
  out
}

#' Invert a shape (mirror along the 1:1 line)
#'
#' Reflects the curve across the diagonal, i.e. returns the inverse function
#' `f^-1`. Where the original is steep the inverse is flat and vice versa, so
#' an emphasis becomes a de-emphasis at the same place: `shape_bump(0)` gives
#' extra palette to the lowest values, `shape_inverse(shape_bump(0))` squeezes
#' them. For a power shape it simply inverts the exponent:
#' `shape_inverse(shape_power(0.4))` equals `shape_power(2.5)`.
#'
#' Not the same as [shape_flip()], which rotates the curve by 180 degrees
#' (low and high swap roles) instead of reflecting it.
#'
#' @param shape A `palshape` object.
#' @return A `palshape` object (limits are kept).
#' @family shapes
#' @export
#' @examples
#' shape_inverse(shape_power(0.4))
#' shape_inverse(shape_bump(0, 0.1))
shape_inverse <- function(shape) {
  stopifnot(inherits(shape, "palshape"))
  out <- new_shape(shape$inv, shape$f, paste0("inverse(", shape$name, ")"))
  out$limits <- shape$limits
  out
}

# =============================================================================
# Using a shape: ggplot2, terra / base graphics
# =============================================================================

#' Turn a shape into a scales transformation
#'
#' Combines a shape with the data limits so that it can be used as the
#' `transform` of any continuous ggplot2 scale.
#'
#' @param shape A `palshape` object.
#' @param limits Numeric vector of length 2: the data values that map to the
#'   first and last colour of the palette. Defaults to the limits stored in the
#'   shape, if it has any (see [shape_data()]).
#' @return A `transform` object from the scales package.
#' @export
#' @examples
#' tr <- as_trans(shape_power(0.4), c(0, 3200))
#' tr$transform(c(0, 100, 3200))
#' tr$inverse(tr$transform(100))  # 100
as_trans <- function(shape, limits = shape$limits) {
  stopifnot(inherits(shape, "palshape"))
  if (is.null(limits)) stop("`limits` is required, e.g. limits = range(x, na.rm = TRUE)", call. = FALSE)
  stopifnot(is.numeric(limits), length(limits) == 2, limits[2] > limits[1])
  lo <- limits[1]
  d  <- diff(limits)
  scales::new_transform(
    shape$name,
    transform = function(x) shape$f((x - lo) / d),
    inverse   = function(t) lo + d * shape$inv(t)
  )
}

# Digits needed after the leading digit: 1000, 500 -> 0; 2500 -> 1. Lower = rounder.
#' @noRd
.roundness <- function(v) {
  vapply(v, function(x) {
    if (x == 0) return(0)
    m <- abs(x) / 10^floor(log10(abs(x))); d <- 0
    while (d < 6 && abs(m * 10^d - round(m * 10^d)) > 1e-8) d <- d + 1
    d
  }, numeric(1))
}

# Ticks depend only on the bar that is shown: `p` gives a value's position (0-1) along it. The colours
# of the bar do not matter for them. Nothing in the choice depends on the sign or the side: a mirror
# image of the data gets the mirror image of the ticks.
#
# Main ticks: the usual round numbers for an unwarped bar, thinned so that no two labels are closer
# than `gap` (fraction of the bar). Kept first: the roundest numbers, then those nearest to the ends of
# the bar (so the ends keep their labels), so a squeezed region loses its less round ticks. A linear
# bar therefore shows exactly the unwarped ticks.
#' @noRd
.auto_breaks <- function(lims, p, gap) {
  b <- scales::extended_breaks(n = 5)(lims)
  b <- b[b >= lims[1] & b <= lims[2]]
  if (length(b) < 2) return(lims)
  ends <- p(lims)
  edge <- pmin(abs(p(b) - ends[1]), abs(p(b) - ends[2]))
  ok   <- function(x) all(diff(p(sort(x))) >= gap - 1e-9)
  keep <- numeric(0)
  for (v in b[order(.roundness(b), round(edge, 8), abs(b - mean(lims)), -b)]) {
    if (ok(c(keep, v))) keep <- c(keep, v)
  }
  if (length(keep) < 2) lims else sort(keep)
}

# Extra ticks where the bar stretches the data. A value counts as stretched if the bar gives it at
# least `ratio` times the length per data unit that a linear bar would (the slope of `p` in units of
# a linear bar). Between neighbouring main ticks (and the limits) the stretched values are filled with
# round numbers, level by level (largest round step first, at most half the interval). Within a level
# the candidate with the most room on the bar goes first, as long as it keeps `gap` from its
# neighbours, so the labels spread evenly and the result does not depend on the direction. The rule is spacing on the bar, not equal
# numeric steps, and a linear bar (or a slight warp) gets none. Returns only the new ticks.
#' @noRd
.extra_breaks <- function(main, p, limits, gap, ratio = 1.5) {
  if (length(main) < 2) return(numeric(0))
  lo <- limits[1]; hi <- limits[2]; d <- diff(limits)
  mag  <- 10^(floor(log10(d)) + (-4:0))
  nice <- sort(as.vector(outer(c(1, 2, 2.5, 5), mag)), decreasing = TRUE)
  slope <- function(v) {
    e <- d * 1e-3
    (p(pmin(v + e, hi)) - p(pmax(v - e, lo))) / ((pmin(v + e, hi) - pmax(v - e, lo)) / d)
  }
  ticks <- main
  ends  <- sort(unique(c(lo, main, hi)))
  for (i in seq_len(length(ends) - 1)) {
    a <- ends[i]; b <- ends[i + 1]
    for (st in nice[nice <= (b - a) / 2]) {
      cand <- round(seq(ceiling(a / st - 1e-9) * st, b, by = st), 10)
      cand <- cand[cand > a + 1e-9 & cand < b - 1e-9 & cand > lo & cand < hi]
      cand <- setdiff(cand, ticks)
      cand <- cand[slope(cand) >= ratio]
      while (length(cand) > 0) {
        room <- vapply(cand, function(x) min(abs(p(x) - p(ticks))), numeric(1))
        if (max(room) < gap - 1e-9) break
        x <- cand[which.max(room)]
        ticks <- sort(c(ticks, x)); cand <- setdiff(cand, x)
      }
    }
  }
  setdiff(ticks, main)
}

# Arguments shared by scale_fill_warp() and scale_colour_warp().
# `legend` says how the colour bar is drawn: "unwarped" (default) shows the plain palette, "warped"
# shows it stretched like the figure. Internally `leg` is the shape the bar's colours are stretched
# with: shape_linear() for "unwarped", the figure's own shape for "warped" (or any shape the user
# passes). A value u (fraction of the range) sits at bar position leg$inv(shape$f(u)), and the colour
# at bar position b is the palette at leg$f(b), which is the colour the figure gives that value for
# any leg. "unwarped": the ticks sit at their warped positions. "warped": the bar is linear in the
# data (evenly spaced ticks, colours stretched like the figure).
# Unless the user gives `breaks`: nice ticks (.auto_breaks), plus finer ticks where there is
# room (.extra_breaks) whose labels get another colour via the guide's theme.
#' @noRd
.warp_args <- function(shape, limits, palette, legend, break_gap, extra_ticks, extra_colour, dots) {
  stopifnot(inherits(shape, "palshape"), is.numeric(break_gap), length(break_gap) == 1)
  if (is.null(limits)) stop("`limits` is required, e.g. limits = range(x, na.rm = TRUE)", call. = FALSE)
  stopifnot(is.numeric(limits), length(limits) == 2, limits[2] > limits[1])
  leg <- if (inherits(legend, "palshape")) legend else
    switch(match.arg(legend, c("unwarped", "warped")), unwarped = shape_linear(), warped = shape)
  lo <- limits[1]; d <- diff(limits)
  b    <- seq(0, 1, length.out = 256)
  cols <- scales::colour_ramp(.pal(palette, 256))(pmin(pmax(leg$f(b), 0), 1))
  bar  <- scales::new_transform(
    paste0("bar(", shape$name, ")"),
    transform = function(x) leg$inv(shape$f((x - lo) / d)),
    inverse   = function(t) lo + d * shape$inv(leg$f(t))
  )
  args <- list(colours = cols, transform = bar, limits = limits, oob = scales::squish)
  pos <- function(v) leg$inv(shape$f((v - lo) / d))  # position of a value on the bar shown
  if (is.null(dots$breaks)) {
    main  <- .auto_breaks(limits, pos, break_gap)
    extra <- if (extra_ticks) .extra_breaks(main, pos, limits, break_gap) else numeric(0)
    args$breaks <- sort(c(main, extra))
    if (length(extra) > 0 && !is.null(extra_colour) && is.null(dots$guide)) {
      lab_col <- ifelse(args$breaks %in% extra, extra_colour, "black")
      args$guide <- ggplot2::guide_colourbar(
        theme = ggplot2::theme(legend.text = ggplot2::element_text(colour = lab_col)))
    }
  }
  c(args, dots)
}

#' Warped palette scales for ggplot2
#'
#' Continuous fill / colour scales whose palette is stretched by a shape. The
#' colour bar is labelled in real data values and shows the warp, either through
#' the stretched colours or through the position of the ticks (see `legend`).
#'
#' Values outside `limits` are squished to the end colours.
#'
#' @param shape A `palshape` object, e.g. [shape_power()]. Default is linear.
#' @param limits Numeric vector of length 2: data values at the two ends of the
#'   palette. Required, unless the shape carries its own (see [shape_data()]).
#' @param palette The colours to stretch. Any of: a scico palette name (default
#'   `"batlow"`, see `scico::scico_palette_names()`); a function that takes `n`
#'   and returns `n` colours, e.g. `viridisLite::viridis` or
#'   `function(n) hcl.colors(n, "YlGnBu", rev = TRUE)`; or a vector of two or
#'   more colours that are interpolated, e.g. `c("white", "skyblue", "navy")`.
#'   Use a sequential palette for one-directional data. A diverging palette
#'   keeps its centre at the middle of `limits` only for shapes with
#'   `f(0.5) = 0.5` (linear, waves, `shape_bump(0.5)`).
#' @param legend How the colour bar is drawn. `"unwarped"` (default) shows the
#'   plain palette and puts the ticks at their warped positions, so the part of
#'   the range that the shape stretches gets more bar and room for more ticks.
#'   `"warped"` shows the bar linear in the data, with evenly spaced ticks, and
#'   stretches its colours exactly as in the figure. Advanced: a shape, which
#'   stretches the colours of the bar by that shape (`"unwarped"` is
#'   `shape_linear()`, `"warped"` is the shape of the scale itself).
#' @param break_gap Smallest allowed distance between neighbouring tick labels, as
#'   a fraction of the colour bar. The default ticks are the usual round numbers
#'   of an unwarped bar, with the least round ones dropped where the bar squeezes
#'   them closer than this. Ignored if you pass `breaks`.
#' @param extra_ticks If `TRUE` (default), labels are added where the colour bar
#'   stretches the data, which happens with `legend = "unwarped"`: where the bar
#'   gives a value at least 1.5 times the length per data unit of a linear bar,
#'   round numbers are added that keep `break_gap` from their neighbours on the
#'   bar. The rule is spacing on the bar, not equal numeric steps, and it does not
#'   depend on the sign or direction of the data. A linear bar, or a slight warp,
#'   gets none. `FALSE` omits them. Ignored if you pass `breaks`.
#' @param extra_colour Label colour of these extra ticks, to show which region
#'   was expanded. Default `"firebrick"`; `NULL` draws them like the others.
#' @param ... Passed on to [ggplot2::scale_fill_gradientn()] (or
#'   [ggplot2::scale_colour_gradientn()]), so every argument of an ordinary
#'   ggplot2 colour scale works here and is documented there: for example `name`
#'   (the legend title), `breaks`, `labels`, `guide` and `na.value`.
#' @return A ggplot2 scale.
#' @export
#' @examples
#' \dontrun{
#' library(ggplot2)
#' ggplot(g, aes(x, y, fill = value)) +
#'   geom_raster() +
#'   scale_fill_warp(shape_power(0.4), limits = c(0, 3200), palette = "batlow")
#'
#' # a bar that is linear in the data, with the colours stretched like the figure
#' scale_fill_warp(shape_power(0.4), limits = c(0, 3200), legend = "warped")
#'
#' # extra arguments go to the ggplot2 scale; `name` is the legend title
#' scale_fill_warp(shape_power(0.4), limits = c(0, 3200), name = "My legend title")
#'
#' # shape estimated from the data: limits come along
#' scale_fill_warp(shape_data(g$value, strength = 0.6))
#' }
scale_fill_warp <- function(shape = shape_linear(), limits = shape$limits, palette = "batlow",
                            legend = "unwarped", break_gap = 0.14, extra_ticks = TRUE,
                            extra_colour = "firebrick", ...) {
  do.call(ggplot2::scale_fill_gradientn,
          .warp_args(shape, limits, palette, legend, break_gap, extra_ticks, extra_colour, list(...)))
}

#' @rdname scale_fill_warp
#' @export
scale_colour_warp <- function(shape = shape_linear(), limits = shape$limits, palette = "batlow",
                              legend = "unwarped", break_gap = 0.14, extra_ticks = TRUE,
                              extra_colour = "firebrick", ...) {
  do.call(ggplot2::scale_colour_gradientn,
          .warp_args(shape, limits, palette, legend, break_gap, extra_ticks, extra_colour, list(...)))
}

#' @rdname scale_fill_warp
#' @export
scale_color_warp <- scale_colour_warp

#' Colours and breaks for terra and base graphics
#'
#' Returns `n` palette colours together with the `n + 1` data values at which
#' they change, spaced so that the palette follows the shape.
#'
#' @inheritParams scale_fill_warp
#' @param n Number of colour classes. Default `256`.
#' @return A list with `col` (length `n`) and `breaks` (length `n + 1`), ready
#'   for `terra::plot(r, col = , breaks = )`.
#' @export
#' @examples
#' wc <- warp_colours(shape_power(0.4), c(0, 3200), n = 8)
#' round(wc$breaks)
#' \dontrun{
#' terra::plot(r, col = wc$col, breaks = wc$breaks)
#' }
warp_colours <- function(shape, limits = shape$limits, palette = "batlow", n = 256) {
  stopifnot(inherits(shape, "palshape"))
  if (is.null(limits)) stop("`limits` is required, e.g. limits = range(x, na.rm = TRUE)", call. = FALSE)
  stopifnot(is.numeric(limits), length(limits) == 2)
  list(
    col    = .pal(palette, n),
    breaks = limits[1] + diff(limits) * shape$inv(seq(0, 1, length.out = n + 1))
  )
}

# =============================================================================
# Inspecting a shape
# =============================================================================

#' Print a palshape
#'
#' @param x A `palshape` object.
#' @param ... Ignored.
#' @return `x`, invisibly.
#' @export
print.palshape <- function(x, ...) {
  u <- c(0, 0.1, 0.25, 0.5, 0.75, 1)
  cat("<palshape:", x$name, ">")
  if (!is.null(x$limits)) cat("  limits", x$limits[1], "to", x$limits[2])
  cat("\ndata fraction -> palette position\n")
  print(data.frame(data = u, palette = round(x$f(u), 3)), row.names = FALSE)
  invisible(x)
}

#' Plot a shape
#'
#' `plot(shape)` is the same as `shape_plot(shape)`.
#'
#' Left: the shape itself, drawn in the palette's colours, with the linear
#' reference dashed. Right: its emphasis (slope), i.e. how much palette each
#' slice of data receives. U and W shapes show up clearly in the right panel.
#'
#' @param x A `palshape` object.
#' @param palette A scico palette name, a vector of colours, or a function of `n`
#'   (see [scale_fill_warp()]). Default `"batlow"`.
#' @param ... Ignored.
#' @return `x`, invisibly.
#' @export
#' @examples
#' shape_plot(shape_wave(2, strength = 0.9))
shape_plot <- function(x, palette = "batlow", ...) {
  n <- 400
  u <- seq(0, 1, length.out = n)
  t <- x$f(u)
  cols <- .pal(palette, n)
  op <- par(mfrow = c(1, 2))
  on.exit(par(op))
  graphics::plot(u, t, type = "n", xlab = "data (fraction of range)",
                 ylab = "palette position", main = x$name)
  abline(0, 1, lty = 2, col = "grey60")
  segments(u[-n], t[-n], u[-1], t[-1], col = cols[round(t[-n] * (n - 1)) + 1], lwd = 4)
  graphics::plot(u[-1], diff(t) / diff(u), type = "l", xlab = "data (fraction of range)",
                 ylab = "colour change (1 = uniform)", main = "where colour changes")
  abline(h = 1, lty = 2, col = "grey60")
  invisible(x)
}

#' @rdname shape_plot
#' @export
plot.palshape <- function(x, ...) shape_plot(x, ...)

#' Compare several shapes at a glance
#'
#' Draws the shape curve of each element of a list in one window.
#'
#' @param shapes A list of `palshape` objects.
#' @param palette A scico palette name, a vector of colours, or a function of `n`
#'   (see [scale_fill_warp()]). Default `"batlow"`.
#' @return `shapes`, invisibly.
#' @export
#' @examples
#' shape_gallery(list(shape_linear(), shape_power(0.4), shape_wave(2)))
shape_gallery <- function(shapes, palette = "batlow") {
  n <- 400
  u <- seq(0, 1, length.out = n)
  cols <- .pal(palette, n)
  op <- par(mfrow = c(2, ceiling(length(shapes) / 2)), mar = c(2, 2, 2, 1))
  on.exit(par(op))
  for (s in shapes) {
    t <- s$f(u)
    graphics::plot(u, t, type = "n", main = s$name)
    abline(0, 1, lty = 2, col = "grey70")
    segments(u[-n], t[-n], u[-1], t[-1], col = cols[round(t[-n] * (n - 1)) + 1], lwd = 4)
  }
  invisible(shapes)
}
