
# warpyourpal

**Stretch a colour palette where your data matter.**

Scientific colour maps such as `batlow` from
[scico](https://github.com/thomasp85/scico) are built so that equal
steps in the data look like equal steps in colour. That is the right
default when every part of the data range matters equally. For skewed
data it often does not.

The principles that [Crameri et
al. (2020)](https://doi.org/10.1038/s41467-020-19160-7) describe for
scientific colour maps still apply here, and this package does not try
to break them: the palette keeps its perceptual order, its lightness
progression and its accessibility for people with colour-vision
deficiency. The only thing given up is the equal treatment of all data
values, the assumption that a step of a given size means the same
everywhere in the range. Sometimes it does not, and then the colour
change should follow what matters in the data instead.

Consider a variable where going from 100 to 200 doubles the value, while
going from 1200 to 1300 changes it by less than 10 %. Rainfall, river
discharge, concentrations, population density and counts often behave
like this. A uniform palette gives both steps the same colour change. It
also spends much of its range on a few very large values, so the bulk of
the data ends up in a handful of similar colours (left). Stretching the
palette over the low end (right) puts the colour where most of the data
are. The warp does not have to follow the skew: you can stretch any
region, the middle, both ends, or a threshold you care about.

<img src="man/figures/README-problem-1.png" alt="" width="100%" style="display: block; margin: auto;" />

ggplot2’s built-in transformations (`log`, `sqrt`) cover simple cases.
This package adds tunable shapes (including U, W and “focus on this
value” shapes), shapes estimated from your data, your own functions,
exact inverses so legends stay in real units, and the same mechanism for
terra and base graphics.

## Installation

``` r
# install.packages("remotes")
remotes::install_github("jcunow/warpyourpal")
```

Requires ggplot2 \>= 3.5.0 and scales \>= 1.3.0.

## The idea in one line of code

A **shape** is a function that decides how the palette is laid out along
your data. You give it to a ggplot2 scale together with `limits`, the
data values at the two ends of the palette, and the `palette` itself.
The right-hand map above is made like this:

``` r
library(ggplot2)
library(warpyourpal)

ggplot(g, aes(x, y, fill = value)) +
  geom_raster() +
  scale_fill_warp(shape_power(0.4), limits = c(0, 3200), palette = "batlow")
```

The three arguments:

- `shape`: here `shape_power(0.4)`, which gives the low end of the range
  more of the palette. Most of this README is about choosing it.
- `limits`: the data values at the two ends of the palette, here 0
  and 3200. You can leave it out if the shape stores them
  (`shape_data()` does).
- `palette`: a scico palette name, a function of `n` or a vector of
  colours (see “Which palettes can I use?”). The default is `"batlow"`.

Everything else is passed on to ggplot2’s own `scale_fill_gradientn()`,
so the usual colour-scale arguments work unchanged and are documented
there: `name` (the legend title), `breaks`, `labels`, `guide`,
`na.value` and so on. For example,
`scale_fill_warp(shape_power(0.4), limits = c(0, 3200), name = "My legend title")`.
Because the palette is no longer linear, say so in the figure caption.

### Points and lines

Everything above works for the colour aesthetic too.
`scale_colour_warp()` (also spelled `scale_color_warp()`) takes the same
arguments as `scale_fill_warp()`:

``` r
ggplot(pts, aes(x, y, colour = value)) +
  geom_point() +
  scale_colour_warp(shape_power(0.4), limits = c(0, 3200))
```

<img src="man/figures/README-points-1.png" alt="" width="100%" style="display: block; margin: auto;" />

## Which shape do I need?

Start from the question: **which part of the data range do I need to
tell apart?** A shape gives that part more of the palette, and the rest
less. Find your case in the table.

| I need to see differences in… | Use | Tuning |
|----|----|----|
| the **low end** | `shape_power(p)` with `p < 1`, `shape_exp(k)` with `k < 0`, or `shape_bump(0, width)` | smaller `p`, more negative `k`, or higher `strength` = stronger; `bump` is a focused window, `power` and `exp` fall off smoothly |
| the **high end** | `shape_power(p)` with `p > 1`, `shape_exp(k)` with `k > 0`, or `shape_bump(1, width)` | same, mirrored |
| the **middle**, e.g. small oscillations around 0 | `shape_bump(0, width, limits = c(-m, m))`, symmetric limits | `width` is how far the stretched range reaches from zero, in data units |
| **both ends** (the extremes) | `shape_wave(1, strength)` | `strength`, or `contrast` for the peak/valley ratio |
| both ends **and** the middle | `shape_wave(2, strength)` | same |
| **one value or threshold** | `shape_bump(center, width, limits = c(lower, upper))`, with `center` and `width` in data units | `width`, `strength` |
| **only one window**, uniform palette elsewhere | `shape_bulge(center, width, strength)` | the sign of `strength` says which side of `center` gets the extra palette |
| the neutral colour of a **diverging palette** somewhere other than the middle | `shape_pivot(pivot)` | `pivot` \> 0.5 gives the first half of the palette (vik: blue) more of the range |
| **wherever most of the data are** | `shape_data(x, strength)` | `strength` 0.3-0.6 |
| **where the data are rare** (the tail of a skewed variable) | `shape_data(x, strength < 0)` | `smooth` keeps the shape gentle, `floor` limits how extreme it gets |
| something else | `shape_density(d)` (you give the emphasis) or `shape_custom(f)` |  |

The top row shows how much **colour change** each part of the data range
gets, compared with a uniform palette: the dashed line at 1 means the
same as uniform, a peak means that part of the range is stretched (small
differences become easy to see), a dip means it is compressed. (This is
the slope of the shape curve; I call it the *emphasis*.) The bottom row
shows the shape on a map.

<img src="man/figures/README-guide-1.png" alt="" width="100%" style="display: block; margin: auto;" />

Use `shape_plot()` to check the emphasis of any shape before you map
with it.

### Example: small oscillations around zero

When a variable oscillates around 0 and the small deviations matter, a
uniform diverging palette spends nearly all its range on the large
excursions. Here the ripples of about +-35 are lost next to patches of
+-350 (left). Put a bump on the middle of symmetric limits: the shape is
symmetric about 0.5, so zero stays at the palette centre, and the colour
is spent where the ripples are. Giving the shape its `limits` lets you
state the centre and the width in data units: a bump at 0 with a width
of 32 stretches roughly +-32 around zero.

``` r
scale_fill_warp(shape_linear(), limits = c(-400, 400), palette = "vik")
scale_fill_warp(shape_bump(0, 80, strength = 0.95, limits = c(-400, 400)), palette = "vik")
scale_fill_warp(shape_bump(0, 32, strength = 0.99, limits = c(-400, 400)), palette = "vik")
```

<img src="man/figures/README-middle-1.png" alt="" width="100%" style="display: block; margin: auto;" />

## The legend

By default the colour bar shows the plain palette
(`legend = "unwarped"`). The ticks sit at their warped positions: the
part of the range that the shape stretches gets more bar and room for
more labels, and the squeezed part gets less.

`legend = "warped"` draws the bar the way the figure sees the data. It
is linear in the data, so the ticks are the usual evenly spaced round
numbers, and its colours are stretched exactly as in the map, so the
warp shows in the colours of the bar.

Ticks always depend on the bar you see. They start from the usual round
numbers of an unwarped bar, and the least round ones are dropped where
the bar squeezes them closer than `break_gap` (a fraction of the bar).
Where the bar stretches the data range, which is the case for the
unwarped bar, labels are added: where the bar gives a value at least 1.5
times the length per data unit of a linear bar, round numbers are added
that keep `break_gap` from their neighbours. The rule is spacing on the
bar, not equal numeric steps, and it treats negative and positive values
alike. The new labels are drawn in another colour so it is clear which
region was expanded (`extra_colour` changes it, `NULL` draws them like
the others, `extra_ticks = FALSE` omits them). The `"warped"` bar is
linear and gets none. If you pass your own `breaks`, none are added.

``` r
scale_fill_warp(shape_linear(), limits = c(0, 3200))                             # unwarped
scale_fill_warp(shape_power(0.4), limits = c(0, 3200))                           # plain palette, ticks at warped positions (default)
scale_fill_warp(shape_power(0.4), limits = c(0, 3200), legend = "warped")  # bar warped like the figure
```

<img src="man/figures/README-legend-1.png" alt="" width="100%" style="display: block; margin: auto;" />

## What a shape looks like

Each shape maps the data, rescaled to 0-1 (horizontal axis), to a
position in the palette (vertical axis). The dashed diagonal is the
uniform palette. Where the curve is steep, small differences in the data
get large colour differences; where it is flat, they get little (and
noise is amplified where it is steep, so on grainy data smooth first or
pick a gentler shape). `shape_gallery()` draws several at once:

``` r
shape_gallery(list(
  shape_linear(), shape_power(2), shape_power(0.5), shape_exp(3),
  shape_exp(-3), shape_wave(1), shape_wave(2), shape_bump(0, 0.1)
))
```

<img src="man/figures/README-gallery-1.png" alt="" width="100%" style="display: block; margin: auto;" />

`shape_plot()` draws a single shape and adds its **emphasis** on the
right: the slope of the curve, i.e. how much palette each slice of the
data receives. This is the easiest way to read U and W shapes.

``` r
shape_plot(shape_wave(2, strength = 0.9))
```

<img src="man/figures/README-plot-one-1.png" alt="" width="100%" style="display: block; margin: auto;" />

## Shapes

| Function | Parameters | Effect |
|----|----|----|
| `shape_linear()` | none | uniform palette, the default |
| `shape_power(p)` | `p` | `p > 1` gives high values more palette (2 = quadratic), `p < 1` gives low values more (0.5 = square root) |
| `shape_exp(k)` | `k` | `k > 0` emphasises high values, `k < 0` low values (log-like); `k = 0` is linear |
| `shape_wave(n, strength, contrast)` | `n = 1` U, `n = 2` W | emphasis at both ends (and in the middle for a W) |
| `shape_bump(center, width, strength, contrast, limits)` | position in 0-1, or data units with `limits` | emphasis around one place in the range |
| `shape_bulge(center, width, strength)` | window inside 0-1 | follows the 1:1 line, bulges away from it around `center`, returns to it |
| `shape_pivot(pivot)` | data fraction 0-1 | puts the middle of the palette at `pivot`; for diverging palettes it moves the neutral colour |
| `shape_density(d)` | emphasis function | you say how much palette each slice gets; the shape is its integral |
| `shape_data(x, strength, adjust)` | the data | emphasis follows the data density |
| `shape_custom(f, inv)` | any function | anything monotone on `[0, 1]` |
| `shape_flip(s)` | a shape | low and high swap roles |
| `shape_inverse(s)` | a shape | mirror along the 1:1 line (the inverse function) |

### Waves and bumps: how strong?

`shape_wave()` and `shape_bump()` blend a flat emphasis with a pattern:
`(1 - strength) + strength * pattern`. `strength = 0` is uniform, values
near 1 are extreme. The ratio between the busiest and quietest part is
`1 / (1 - strength)`: 2x at 0.5, 5x at 0.8, 10x at 0.9. You can give
that ratio directly with `contrast`.

Above about 10x the valleys are already nearly flat, so with a
fixed-width pattern 0.9 and 0.99 would look the same. Stronger values
therefore also make the peaks narrower (bumps get narrower by up to a
factor of about 2 at 0.99, waves are sharpened by the same rule), so
every step in strength stays visible.

These calls make the W panels below (uniform first, then increasing
strength, then a sharper one):

``` r
shape_wave(2, strength = 0.5)
shape_wave(2, strength = 0.9)   # same as shape_wave(2, contrast = 10)
shape_wave(2, strength = 0.99)  # same as shape_wave(2, contrast = 100)
shape_wave(2, strength = 0.99, sharpness = 4)  # narrower peaks, same contrast
```

<img src="man/figures/README-strength-1.png" alt="" width="100%" style="display: block; margin: auto;" />

The cosine pattern has a fixed width, so even at maximum strength a W is
a staircase whose steps are as wide as half a period. `sharpness` raises
the pattern to a power: the peaks get narrower and the valleys wider, so
the steps become sharper and the plateaus longer, at the same contrast
(`1 / (1 - strength)`).

By default `center` and `width` are fractions of the data range. Pass
`limits` to give them in data units instead, which is easier to read and
lets you leave `limits` out of the scale, because the shape stores them:
`shape_bump(center = 300, width = 160, limits = c(0, 3200))` puts the
focus around the data value 300. `width` is the spread of the bump. The
panels show: strength 0.8 and 0.97 at the low end, then a focus on 300.

``` r
shape_bump(center = 0, width = 0.12, strength = 0.8)
shape_bump(center = 0, width = 0.12, strength = 0.97)
shape_bump(center = 300, width = 160, strength = 0.95, limits = c(0, 3200))
```

<img src="man/figures/README-bump-1.png" alt="" width="100%" style="display: block; margin: auto;" />

### Bulge: leave the diagonal, come back

`shape_bump()` adds emphasis inside the bump, but the curve does not
follow the diagonal outside it. If you want the palette to be uniform
everywhere except one window, use `shape_bulge()`: the curve follows the
1:1 line, bulges away from it in a smooth bell, and returns. Inside the
window the data on one side of `center` get more palette and the data on
the other side get less. `strength` is how far the slope departs from 1
(at 0.5 the steepest part is 1.5x, the flattest 0.5x of a uniform
palette), and its sign says which side gets the extra palette. The
window, `center +/- width`, must lie within the data range.

The first panel is the starting point. Each of the others changes one
parameter of it: the centre, the width, the sign of the strength.

``` r
shape_bulge(center = 0.5, width = 0.25, strength = 0.9)    # starting point
shape_bulge(center = 0.3, width = 0.25, strength = 0.9)    # only the centre moved
shape_bulge(center = 0.5, width = 0.4,  strength = 0.9)    # only the window widened
shape_bulge(center = 0.5, width = 0.25, strength = -0.9)   # only the sign flipped: extra palette above the centre
```

<img src="man/figures/README-bulge-1.png" alt="" width="100%" style="display: block; margin: auto;" />

### Shapes estimated from your data

`shape_data()` estimates the density of your data and gives more palette
to the values where the data actually are. The shape remembers the data
limits, so `scale_fill_warp()` needs no `limits` argument. In the
panels, the small marks under each curve show where the data sit.

``` r
s <- shape_data(g$value, strength = 0.6)

ggplot(g, aes(x, y, fill = value)) +
  geom_raster() +
  scale_fill_warp(s)
```

<img src="man/figures/README-data-1.png" alt="" width="100%" style="display: block; margin: auto;" />

`strength` runs from 0 (uniform) to 1 (full histogram equalisation:
every colour covers about the same number of observations, or the same
area of a map). Values between 0.3 and 0.6 are a good start. Full
equalisation squeezes rare but real extremes into a few colours and can
make noise in dense regions look like structure. Raise `adjust` (try 2)
for a smoother estimate.

Negative `strength` does the opposite: rare values get the most palette
(here the high values), which helps when the extremes are what you want
to see. The estimate is smoothed (`smooth`, by default 5 % of the
range), so the shape is a gentle curve and not a copy of the histogram;
`floor` limits how extreme it gets. This is not the same as
`shape_inverse(shape_data(x))`, the mirror image along the diagonal. The
panels above show, left to right: strength 0.8, full equalisation (1),
strength -0.8, and the mirror image of the 0.8 shape.

``` r
shape_data(g$value, strength = -0.8)                 # emphasise rare values
shape_inverse(shape_data(g$value, strength = 0.8))   # mirror image of the 0.8 shape
```

### Flip, inverse, and your own function

`shape_flip()` rotates a shape by 180 degrees, so low and high values
swap roles. `shape_inverse()` reflects it along the diagonal (the
inverse function): steep parts become flat and the other way round, so a
bump that stretches the low end becomes one that squeezes it. For a
power shape it just inverts the exponent
(`shape_inverse(shape_power(0.4))` equals `shape_power(2.5)`).

``` r
shape_flip(shape_power(0.4))
shape_inverse(shape_power(0.4))
shape_inverse(shape_bump(0, 0.12))
```

<img src="man/figures/README-flip-1.png" alt="" width="100%" style="display: block; margin: auto;" />

Any strictly increasing function on `[0, 1]` can be a shape. The inverse
is derived numerically unless you supply it.

``` r
# a function of your own
shape_custom(function(u) sqrt(u) * (1 + u))

# a curve through points: data fraction -> palette position
shape_custom(splinefun(c(0, .1, .3, .6, 1), c(0, .35, .6, .85, 1), method = "monoH.FC"))

# or say how much palette each slice should get, and let the package integrate it
shape_density(function(u) 0.05 + exp(-6 * u))
```

## Which palettes can I use?

Not only scico: any colour palette that suits your data. `palette` takes
a scico name, a function of `n` that returns `n` colours
(`viridisLite::viridis`, `grDevices::hcl.colors`, …), or a vector of
colours to interpolate. The nine calls below are drawn in the figure, in
the same order and with the same titles. `scico::scico_palette_names()`
lists the scico names.

``` r
scale_fill_warp(shape, limits, palette = "batlow")                       # scico name (the default)
scale_fill_warp(shape, limits, palette = "oslo")                         # another scico name
scale_fill_warp(shape, limits, palette = function(n) scico::scico(n, palette = "oslo", direction = -1))
scale_fill_warp(shape, limits, palette = viridisLite::viridis)           # any function of n
scale_fill_warp(shape, limits, palette = function(n) hcl.colors(n, "YlGnBu", rev = TRUE))
scale_fill_warp(shape, limits, palette = c("white", "skyblue", "navy"))  # colours to interpolate

# diverging palettes, all with the same shape
scale_fill_warp(shape_pivot(0.2), limits, palette = "vik")               # blue (low) to red (high), light centre
scale_fill_warp(shape_pivot(0.2), limits, palette = function(n) scico::scico(n, palette = "vik", direction = -1))  # reversed: red low, blue high
scale_fill_warp(shape_pivot(0.2), limits, palette = "berlin")            # dark centre instead of a light one
```

<img src="man/figures/README-palettes-1.png" alt="" width="100%" style="display: block; margin: auto;" />

The first six panels use the same shape, `shape_power(0.4)`. The last
three are diverging palettes and use `shape_pivot()` instead, because
for a diverging palette the useful question is where its neutral centre
falls. By default it sits at the middle of `limits`. `shape_pivot(0.2)`
puts it at 20 % of the range, so the first half of the palette covers
only the lowest 20 % of the data and the second half the remaining 80 %.
For `vik` the first half is blue, so blue is squeezed into the low end
and red gets most of the range and most of the colour bar. The reversed
`vik` keeps the same shape but swaps the colours: red is now at the low
end and squeezed, blue gets the 80 %. `berlin` shows a dark instead of a
light centre. A data step in the larger half changes the colour less, so
pick the side you want to read in detail and set `shape_pivot()`
accordingly.

To put the neutral centre on a meaningful value such as 0, use symmetric
limits, `c(-m, m)`, and a shape with `f(0.5) = 0.5` (linear, waves,
`shape_bump(0.5)`), or `shape_pivot()` with the data fraction of that
value.

## More examples

`examples/shape_examples.R` builds a wider set of side-by-side
comparison figures.

## License

GPL-3
