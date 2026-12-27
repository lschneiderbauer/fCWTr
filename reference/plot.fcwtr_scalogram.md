# Scalogram plotting

Plots the scalogram resulting from
[`fcwt()`](https://lschneiderbauer.github.io/fCWTr/reference/fcwt.md).
Requires [ggplot2](https://ggplot2.tidyverse.org/).

## Usage

``` r
# S3 method for class 'fcwtr_scalogram'
plot(
  x,
  n = 1000,
  time_unit = NULL,
  freq_unit = "Hz",
  transf = NULL,
  layer = c("modulus", "inst_freq", "coherence"),
  db_range = 40,
  ...
)
```

## Arguments

- x:

  An "fcwtr_scalogram" object resulting from
  [`fcwt()`](https://lschneiderbauer.github.io/fCWTr/reference/fcwt.md).

- n:

  The plotting function reduces the time resolution by averaging to
  generate a reasonable graphics format. `n` is the number of time steps
  that are plotted. Defaults to `n = 1000`.

- time_unit:

  A time unit that is used for the x-axis scale, e.g. `"s"` or `"ms"`.
  By default (`NULL`), a suitable unit (s, ms, us, or ns) is chosen
  depending on the length of the scalogram. See
  [`units::valid_udunits()`](https://r-quantities.github.io/units/reference/valid_udunits.html)
  and
  [`units::valid_udunits_prefixes()`](https://r-quantities.github.io/units/reference/valid_udunits.html)
  for valid expressions.

- freq_unit:

  A frequency unit that is used for the y-axis scale. Defaults to "Hz" -
  "Hertz". See
  [`units::valid_udunits()`](https://r-quantities.github.io/units/reference/valid_udunits.html)
  and
  [`units::valid_udunits_prefixes()`](https://r-quantities.github.io/units/reference/valid_udunits.html)
  for valid expressions.

- transf:

  A function, taking a vector and returning a vector, that is used to
  transform the scalogram values before plotting. By default (`NULL`),
  the modulus is shown in decibels relative to its maximum,
  `20 * log10(modulus / max(modulus))` (see also `db_range`); the other
  layers are not transformed. Use `transf = identity` to show the
  modulus on a linear scale.

- layer:

  Which quantity to plot: `"modulus"` (default), or, for scalograms with
  phase information (`fcwt(..., phase = TRUE)`), `"inst_freq"` or
  `"coherence"`. The instantaneous frequency is shown as relative
  deviation from the frequency of the band, `inst_freq / freq - 1`. Both
  phase quantities are meaningless where there is (almost) no signal, so
  their tiles are faded out according to the modulus: the opacity is
  `sqrt(modulus / max(modulus))`.

- db_range:

  Range of the color scale in decibels, if the modulus is shown in
  decibels (see `transf`), otherwise ignored. Everything that is weaker
  than `-db_range` is shown in the same color. Lower values lead to a
  cleaner picture, higher values (e.g. 80) reveal weak components, but
  also noise and the edges of the wavelets. Defaults to 40, i.e. a
  hundredth of the maximum.

- ...:

  Additional arguments are ignored.

## Value

No return value, called for side effects.

## Examples

``` r
ts_sin_440 <- sin((1:4410) * 2 * pi * 440 / 44100)

res <-
  fcwt(
    ts_sin_440,
    x_sample_freq = u(44100, "Hz"),
    freq_begin = u(50, "Hz"),
    freq_end = u(1000, "Hz"),
    n_freqs = 10,
    sigma = 5
  )

plot(res, time_unit = "ms")
```
