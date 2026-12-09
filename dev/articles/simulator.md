# A VO2 simulator for teaching

In a real test the response under the noise is never known: only the
breaths are seen. A simulator turns this around. We choose the cyclist
(how fast V̇O₂ rises, how efficient the cycling is, where the thresholds
are, how much work can be done above the critical power), we choose the
exercise, and the simulator makes the breaths. Because the response
without noise is known, we can see what happens in each kind of
exercise, and check what an analysis gets right and what it misses.

[`simulate_vo2()`](https://fmmattioni.github.io/whippr/dev/reference/simulate_vo2.md)
does this for cycling. Its breaths can be analysed by every whippr
function as if they came from a metabolic cart, and the response without
noise comes with them in the column `VO2_noise_free`. This article
explains what the simulator models and gives a set of exercises for a
class, each with a figure.

The code uses these packages:

``` r

library(whippr)
library(dplyr)
library(tidyr)
library(purrr)
library(ggplot2)
library(gt)

## the colours of the whippr plots, for the figures of this article
colours <- whippr_colours()
```

## What the simulator models

The model follows the description of Whipp et
al. ([1981](https://doi.org/10.1152/jappl.1981.50.1.217);
[1982](https://doi.org/10.1152/jappl.1982.52.6.1506)), with a slow
component added above the threshold, a slow drift in long exercise, and
an end to exercise. In words:

- **The steady state.** Held long enough, a work rate below the
  threshold brings V̇O₂ to a **steady state** (a level where it stays):
  `unloaded + gain * work_rate`. `unloaded` is the V̇O₂ of pedalling with
  no load, 5.89 mL/min per kg of body mass plus 140 mL/min, a formula
  from 77 men aged 34 to 74 ([Hansen et
  al. 1984](https://doi.org/10.1164/arrd.1984.129.2P2.S49)): 552 mL/min
  for 70 kg. The **gain** is the extra V̇O₂ for each extra watt: 10
  mL/min per W by default, close to the 10.29 ± 1.01 (mean ± standard
  deviation) found in 54 healthy men ([Hansen et
  al. 1987](https://doi.org/10.1016/0002-9149(87)91190-8)).
- **The rise.** When the work rate changes, V̇O₂ moves towards the new
  steady state in two phases. In **phase I** a quarter of the way
  (`phase1_fraction`, 0.25) is covered at once, with a short time
  constant (`phase1_tau`, 5 s): more blood flows through the lungs
  before the blood from the working muscles reaches them. In **phase
  II** the rest follows after a **time delay** (`time_delay`, 20 s),
  along an exponential curve. Its **time constant** (`tau`, 25 s) is the
  time it takes to cover 63% of the way; after three time constants it
  has covered 95%. In steps from unloaded pedalling, phase I lasted
  about 20 s and gave 19 to 28% of the rise ([Whipp et
  al. 1982](https://doi.org/10.1152/jappl.1982.52.6.1506); [Murias et
  al. 2011](https://doi.org/10.1152/ajpregu.00060.2011); [Benson et
  al. 2013](https://doi.org/10.1152/japplphysiol.00184.2013),
  [2017](https://doi.org/10.1152/japplphysiol.00988.2016)). No time
  constant of phase I from unloaded pedalling was found, so 5 s is a
  choice of whippr. The time constant of phase II is 20 to 30 s in
  healthy young adults in cycling ([Poole and Jones
  2012](https://doi.org/10.1002/cphy.c100072); [Benson et
  al. 2017](https://doi.org/10.1152/japplphysiol.00988.2016)).
- **The heavy domain.** Above the **gas exchange threshold**
  (`work_rate_get`, 150 W) a **slow component** is added: after
  `slow_delay` (150 s) V̇O₂ keeps rising with its own time constant
  (`slow_tau`, 170 s), and settles later and higher than the gain
  predicts ([Barstow and Molé
  1991](https://doi.org/10.1152/jappl.1991.71.6.2099); [Özyener et
  al. 2001](https://doi.org/10.1111/j.1469-7793.2001.t01-1-00891.x)).
- **The severe domain.** Above the **critical power** (`work_rate_cp`,
  220 W) V̇O₂ never settles: it keeps rising until it reaches V̇O_(2max)
  (`vo2max`, 3500 mL/min) ([Poole et
  al. 1988](https://doi.org/10.1080/00140138808966766)). And the
  exercise cannot go on: the work that can be done above the critical
  power is a fixed amount, called W′ (`w_prime`, 20 kJ), and
  **exhaustion** comes when it is spent ([Jones et
  al. 2010](https://doi.org/10.1249/MSS.0b013e3181d9cf7f)).
- **Long exercise.** After 20 minutes (`drift_start`) V̇O₂ creeps up at
  the same work rate: by 2% per hour (`drift`) in the moderate domain,
  faster and faster in the heavy domain. When it reaches V̇O_(2max) below
  the critical power, that too is **exhaustion** (see [how long each
  domain lasts](#how-long-each-domain-lasts)).
- **The breaths.** Each breath carries random noise, independent from
  breath to breath, with a standard deviation of 70 mL/min ([Lamarra et
  al. 1987](https://doi.org/10.1152/jappl.1987.62.5.2003); [Benson et
  al. 2017](https://doi.org/10.1152/japplphysiol.00988.2016)). Breathing
  gets faster as V̇O₂ rises.

The defaults describe one made-up cyclist: a fit young adult of 70 kg.
They are typical values, not those of one participant. Change any of
them to simulate another cyclist. The figure shows the steady states of
the default cyclist at each work rate.

![](simulator_files/figure-html/model-map-1.png)![](simulator_files/figure-html/night-model-map-1.png)

A first simulation: 6 minutes at 20 W, then 10 minutes at 100 W. The
`seed` makes the random noise the same every time the code runs, so the
whole class gets the same breaths.

``` r

moderate <- simulate_vo2(duration = c(360, 600), work_rate = c(20, 100), seed = 1)
moderate
#> # Data status: raw data
#> # Time column: t
#> # A tibble: 284 × 4
#>        t work_rate   VO2 VO2_noise_free
#>    <dbl>     <dbl> <dbl>          <dbl>
#>  1   3.9        20   676           752.
#>  2   7.9        20   681           752.
#>  3  12.3        20   699           752.
#>  4  17.3        20   674           752.
#>  5  21.1        20   721           752.
#>  6  26.1        20   785           752.
#>  7  31.1        20   670           752.
#>  8  35.7        20   855           752.
#>  9  40.2        20   661           752.
#> 10  43.7        20   746           752.
#> # ℹ 274 more rows

## the VO2 of pedalling without a load for the default cyclist of 70 kg (mL/min), used below
unloaded <- 5.89 * 70 + 140
```

## The gain in each domain

Does the simulator use a different gain in each intensity domain? Yes.
This is how:

- **Moderate, up to the gas exchange threshold (150 W).** V̇O₂ settles at
  `gain`: 10 mL/min for each watt.
- **Heavy, from the threshold to the critical power (220 W).** The first
  rise still follows `gain`. Then the slow component adds to it. It
  starts once the work rate has been above the threshold for 150 s
  (`slow_delay`), and moves with a time constant of 170 s (`slow_tau`)
  towards 4.2 mL/min for each watt above the threshold. That is
  `heavy_gain` minus `gain`, 14.2 − 10: in the end, each watt above the
  threshold costs 14.2 mL/min, but only after several minutes.
- **Severe, above the critical power.** The slow component does not
  level off. V̇O₂ rises until it reaches V̇O_(2max), and the exercise ends
  at exhaustion. There is no steady state, so no gain can be given.

To see it, simulate one long bout at each work rate up to the critical
power, without noise, and measure the gain as it would be measured in a
lab: the V̇O₂ above unloaded pedalling, divided by the work rate. The
drift of long exercise is switched off here (`drift = 0`), so that the
last value is the steady state; it comes
[below](#how-long-each-domain-lasts).

``` r

## 6 min at 20 W, then 30 min at the work rate, without the drift of long exercise
bouts <- tibble(load = seq(20, 220, by = 10)) |>
  mutate(breaths = map(load, \(w) {
    simulate_vo2(duration = c(360, 1800), work_rate = c(20, w), drift = 0, noise = 0)
  })) |>
  unnest(breaths) |>
  mutate(minutes = (t - 360) / 60)

gains <- bouts |>
  group_by(load) |>
  summarise(
    `after 3 min` = VO2_noise_free[which(minutes >= 3)[1]],
    `after 6 min` = VO2_noise_free[which(minutes >= 6)[1]],
    `steady state` = last(VO2_noise_free)
  ) |>
  pivot_longer(-load, names_to = "when", values_to = "vo2") |>
  mutate(gain = (vo2 - unloaded) / load)
```

![](simulator_files/figure-html/gains-plot-1.png)![](simulator_files/figure-html/night-gains-plot-1.png)

Up to 150 W the three lines lie on each other: the gain is 10 mL/min per
watt whenever it is measured. Above 150 W they part. After 3 minutes the
slow component has only just begun, and the gain is still 10.2 at 220 W.
After 6 minutes it is 10.6 at 190 W and 10.9 at 220 W, and at the steady
state 10.9 and 11.3. So above the threshold the gain creeps up with the
work rate and with time: the gain of a heavy bout means little without
the minute at which it was measured.

### How long each domain lasts

In the severe domain the simulated exercise ends by itself. W′ is the
work that can be done above the critical power, so a constant work rate
lasts

\text{time to exhaustion} = \frac{W'}{\text{work rate} - \text{critical
power}}

with W′ in joules ([Jones et
al. 2010](https://doi.org/10.1249/MSS.0b013e3181d9cf7f)). With the
defaults, 260 W last 20000 / (260 − 220) = 500 s. The default of 20 kJ
lies within the means of three groups of healthy young adults in
cycling: 14.6 kJ in 8 men ([Poole et
al. 1988](https://doi.org/10.1080/00140138808966766)), 19.5 kJ in 9 men
and 2 women ([Hill et
al. 2002](https://doi.org/10.1097/00005768-200204000-00023)) and 22.5 kJ
in 11 men ([Black et
al. 2017](https://doi.org/10.1152/japplphysiol.00942.2016)).
`w_prime = Inf` switches exhaustion off.

At or below the critical power there is no W′ to spend, but the exercise
does not go on for ever either. In long exercise V̇O₂ creeps up at the
same work rate: cycling costs more oxygen as the hours pass. The
simulator models this **drift** from minute 20 of the simulation
(`drift_start`), once the slow component of the heavy domain has
settled, within about 10 to 20 minutes ([Burnley and Jones
2007](https://doi.org/10.1080/17461390701456148)):

- **Up to the gas exchange threshold**, V̇O₂ rises by 2% per hour
  (`drift`). Measured values were about 2.6% per hour in 11 men over 3.5
  hours ([Black et
  al. 2017](https://doi.org/10.1152/japplphysiol.00942.2016), read off
  their figure), 2.2% per hour from minute 30 to 180 with water in 16
  trained cyclists and triathletes ([Norte et
  al. 2026](https://doi.org/10.1111/sms.70326), from their table), and
  1.9% per hour from minute 15 to 120 in 14 trained cyclists and
  triathletes, a rise that was not significant ([Stevenson et
  al. 2022](https://doi.org/10.1007/s00421-022-05036-9)).
- **In the heavy domain** the rate doubles in each quarter of the way
  from the threshold to the critical power: 4% per hour a quarter of the
  way up, 32% per hour at the critical power. The doubling is a choice
  of whippr, drawn through two studies: 3.6% per hour from minute 10-15
  to minute 115-120, a quarter of the way up, in 16 trained men ([Clark
  et al. 2019](https://doi.org/10.1152/japplphysiol.00207.2019)), and 9
  to 27% per hour at 83% of the way ([Black et
  al. 2017](https://doi.org/10.1152/japplphysiol.00942.2016)).
- **Above the critical power** there is no drift: W′ ends the exercise
  first.

How fast the drift goes away after exercise is not known, so the
simulator keeps it in a recovery. When the drift takes V̇O₂ up to
V̇O_(2max), the exercise ends at exhaustion, as above the critical power.
Ten hours at 220 W, the top of the heavy domain, end early:

``` r

ten_hours <- simulate_vo2(duration = c(300, 36000), work_rate = c(20, 220), noise = 0)
#> Exhaustion at 2876 s, at 220 W: with the drift of long exercise, VO2 reached VO2max (3500 mL/min). The simulation ends there.

## the exhaustions of a simulation are kept with it
attr(ten_hours, "simulation")$exhaustion
#>   time work_rate
#> 1 2876       220
```

The figure shows long bouts at five work rates, each given 4 hours after
5 minutes at 20 W:

``` r

long_bouts <- tibble(load = c(100, 180, 190, 210, 240)) |>
  mutate(
    breaths = map(load, \(w) simulate_vo2(duration = c(300, 14400), work_rate = c(20, w), noise = 0)),
    ## when the bout ended, in hours from its start (NA when it lasted the 4 hours)
    end = map_dbl(breaths, \(b) {
      exhaustion <- attr(b, "simulation")$exhaustion$time
      if (length(exhaustion) > 0) (exhaustion - 300) / 3600 else NA
    })
  )
```

![](simulator_files/figure-html/long-bouts-plot-1.png)![](simulator_files/figure-html/night-long-bouts-plot-1.png)

At 100 W V̇O₂ gains 7.5% in 4 hours, and the bout goes on. In the heavy
domain the drift is faster the closer the work rate is to the critical
power: 180 W still run at 4 hours, 190 W end after 3.7 hours, and 210 W
after 72 minutes. At 240 W, in the severe domain, W′ ends the bout after
17 minutes, before the drift starts.

How does this compare with measured exercise? Black et
al. ([2017](https://doi.org/10.1152/japplphysiol.00942.2016)) had 11
recreationally active men cycle to task failure at 92% of the critical
power, 83% of the way from the gas exchange threshold to it. They lasted
43.5 ± 16.2 min (from 20.5 to 67.4 min), and V̇O₂ at the end was only 87%
of V̇O_(2peak). At the same place in the heavy domain, 208 W, the
simulated bout lasts 80 min. It ends later, because it ends only when
V̇O₂ reaches V̇O_(2max): task failure in the heavy domain has other
causes, likely the loss of muscle glycogen and a high body temperature
([Burnley and Jones 2007](https://doi.org/10.1080/17461390701456148)).
Heavy exercise lasts up to 3 to 4 hours ([Burnley and Jones
2007](https://doi.org/10.1080/17461390701456148)), and the men of Black
et al. cycled below the threshold for 211 ± 57 min; the simulator runs
such bouts for many hours. Use it to see the drift, not to predict how
long exercise below the critical power lasts.

## Exercise 1: one work rate in each domain

Simulate the same protocol at 100 W (moderate), 190 W (heavy) and 260 W
(severe): 6 minutes at 20 W, then up to 10 minutes at the work rate.
Start with the severe bout alone. The simulator says what happened:

``` r

severe <- simulate_vo2(duration = c(360, 600), work_rate = c(20, 260), seed = 1)
#> Exhaustion at 860 s, at 260 W: the work done above the critical power (220 W) reached W' (20 kJ). The simulation ends there.
attr(severe, "simulation")$exhaustion
#>   time work_rate
#> 1  860       260
```

The bout was given 600 s and ended after 500 s, at exhaustion. Now the
three domains together (the messages are left out here):

``` r

domains <- tibble(domain = c("moderate", "heavy", "severe"), load = c(100, 190, 260)) |>
  mutate(breaths = map(load, \(w) simulate_vo2(duration = c(360, 600), work_rate = c(20, w), seed = 1))) |>
  unnest(breaths) |>
  mutate(
    domain = factor(domain, levels = c("moderate", "heavy", "severe")),
    minutes = (t - 360) / 60,
    ## what the gain of the moderate domain predicts for each work rate
    predicted = if_else(minutes < 0, unloaded + 10 * 20, unloaded + 10 * load)
  )
```

In each panel the grey circles are the breaths and the blue line is the
noise-free response. The amber dashed line is where V̇O₂ would settle if
the moderate gain held at that work rate.

``` r

labels <- domains |>
  group_by(domain, load) |>
  summarise(minutes = -6, vo2 = 4000, .groups = "drop") |>
  mutate(label = paste0(domain, ", ", load, " W"))

## a bout that stops before its 10 minutes ended at exhaustion
exhausted <- domains |>
  group_by(domain) |>
  summarise(minutes = max(minutes)) |>
  filter(minutes < 9.9) |>
  mutate(label = sprintf("exhaustion\nat %.1f min", minutes))

ggplot(domains, aes(minutes)) +
  geom_point(aes(y = VO2), colour = colours[["muted"]], size = 0.7) +
  geom_line(aes(y = predicted), colour = colours[["second"]], linewidth = 0.6, linetype = "22") +
  geom_line(aes(y = VO2_noise_free), colour = colours[["curve"]], linewidth = 0.9) +
  geom_vline(data = exhausted, aes(xintercept = minutes), colour = colours[["outlier"]], linewidth = 0.5) +
  geom_text(
    data = exhausted, aes(x = minutes, y = 1500, label = label), hjust = 0, nudge_x = 0.15, size = 3.2,
    lineheight = 1, colour = colours[["outlier"]]
  ) +
  geom_text(
    data = labels, aes(y = vo2, label = label), hjust = 0, vjust = 1, size = 3.4, fontface = "bold",
    colour = colours[["ink"]]
  ) +
  facet_wrap(vars(domain), ncol = 1) +
  scale_x_continuous(breaks = seq(-6, 10, by = 2)) +
  labs(
    title = "Three domains of exercise",
    subtitle = "6 min at 20 W, then up to 10 min at the work rate; time 0 is its start",
    x = "Time from the start of the work rate (min)", y = gas_label("VO2 (mL/min)")
  ) +
  theme_whippr() +
  theme(strip.text = element_blank())
```

![](simulator_files/figure-html/domains-plot-1.png)![](simulator_files/figure-html/night-domains-plot-1.png)

Questions for the class, with the answers from the noise-free response:

``` r

answers <- domains |>
  group_by(domain, load) |>
  summarise(
    minutes_done = max(minutes),
    at_3_min = VO2_noise_free[which.min(abs(minutes - 3))],
    at_the_end = last(VO2_noise_free),
    rise_after_3_min = at_the_end - at_3_min,
    above_moderate_gain = at_the_end - last(predicted),
    .groups = "drop"
  )

answers |>
  gt() |>
  fmt_number(columns = minutes_done, decimals = 1) |>
  fmt_number(columns = at_3_min:above_moderate_gain, decimals = 0) |>
  cols_label(
    domain = "Domain", load = "Work rate (W)", minutes_done = "Minutes done", at_3_min = "VO2 at 3 min",
    at_the_end = "VO2 at the end", rise_after_3_min = "Rise after 3 min",
    above_moderate_gain = "Above the moderate gain"
  ) |>
  gt_whippr()
```

| Domain | Work rate (W) | Minutes done | VO2 at 3 min | VO2 at the end | Rise after 3 min | Above the moderate gain |
|----|----|----|----|----|----|----|
| moderate | 100 | 10.0 | 1,551 | 1,552 | 1 | 0 |
| heavy | 190 | 10.0 | 2,476 | 2,608 | 132 | 156 |
| severe | 260 | 8.3 | 3,231 | 3,500 | 269 | 348 |

1.  **Does V̇O₂ reach a steady state?** At 100 W it is flat after about
    1.5 minutes (time delay plus three time constants, 20 + 3 × 25 = 95
    s). At 190 W it still rises after minute 3: that is the slow
    component. At 260 W it does not settle below V̇O_(2max): it climbs
    until it reaches 3500 mL/min, at about minute 4.7.
2.  **Why does the severe bout stop?** Each second at 260 W does 260 −
    220 = 40 J of work above the critical power, and W′ holds 20000 J:
    it is spent after 20000 / 40 = 500 s, at minute 8.3. Before you run
    it, work out how long 240 W and 300 W will last.
3.  **How large is the slow component?** The rise from minute 3 to the
    end is about zero at 100 W, and grows in the heavy and severe
    domains.
4.  **Is the moderate gain enough to predict V̇O₂?** Only in the moderate
    domain. Above the threshold more oxygen is used per watt than the
    gain says.
5.  Try it: change `work_rate_get` to 120 W, as for a less fit cyclist,
    and run 150 W again. Which domain is it now?

## Exercise 2: the same work rate for a more and a less efficient cyclist

Two cyclists ride the same 100 W. The more efficient one needs less
oxygen for it. In the simulator this is the `gain`: 10 mL/min per W for
the first cyclist, 11.5 for the second (about 1.2 standard deviations
above the mean of [Hansen et
al. 1987](https://doi.org/10.1016/0002-9149(87)).

How does the gain relate to efficiency? **Delta efficiency** is the
extra work done divided by the extra energy spent to do it. One more
watt held for a minute is 60 J of work. It costs `gain` mL more oxygen
each minute. Assume that each mL of oxygen releases 20.9 J: 4.985 kcal
per litre, the value Hughson and Inman
([1986](https://doi.org/10.1152/jappl.1986.61.1.373)) took for a
respiratory quotient of 0.95. Weir’s equations give nearly the same at
that quotient ([Weir
1949](https://doi.org/10.1113/jphysiol.1949.sp004363)): without protein,
3.941 + 1.106 × 0.95 = 4.99 kcal per litre; with the short form of the
[resting metabolic
rate](https://fmmattioni.github.io/whippr/dev/articles/resting-metabolism.md)
article, which counts one eighth of the energy as protein, 3.9 + 1.1 ×
0.95 = 4.945. Then

\text{delta efficiency (\\)} = \frac{60}{\text{gain} \times 20.9} \times
100 = \frac{6000}{\text{gain} \times 20.9}

A gain of 10 gives 28.7%, and a gain of 11.5 gives 25.0%. For
comparison, Hughson and Inman measured 25.1 to 28.4% in five fit men
(the mean of six tests of each).

The class exercise: give each cyclist a step test of four 4-minute
steps, average the last minute of each step, fit a straight line, and
work out the gain and the delta efficiency from the breaths.

``` r

cyclists <- tibble(cyclist = c("more efficient", "less efficient"), true_gain = c(10, 11.5))

steps <- cyclists |>
  mutate(breaths = map(true_gain, \(g) {
    simulate_vo2(duration = rep(240, 4), work_rate = c(50, 75, 100, 125), gain = g, seed = 3)
  })) |>
  unnest(breaths) |>
  filter(t %% 240 > 180) |> # the last minute of each 4-minute step
  group_by(cyclist, true_gain, work_rate) |>
  summarise(vo2 = mean(VO2), .groups = "drop")

efficiency <- steps |>
  group_by(cyclist, true_gain) |>
  summarise(gain = coef(lm(vo2 ~ work_rate))[["work_rate"]], .groups = "drop") |>
  mutate(
    delta_efficiency = 6000 / (gain * 20.9),
    true_delta_efficiency = 6000 / (true_gain * 20.9)
  )

efficiency |>
  gt() |>
  fmt_number(columns = c(gain, delta_efficiency, true_delta_efficiency), decimals = 1) |>
  cols_label(
    cyclist = "Cyclist", true_gain = "Simulated gain", gain = "Gain from the breaths",
    delta_efficiency = "Delta efficiency (%)", true_delta_efficiency = "Simulated delta efficiency (%)"
  ) |>
  gt_whippr()
```

| Cyclist | Simulated gain | Gain from the breaths | Delta efficiency (%) | Simulated delta efficiency (%) |
|----|----|----|----|----|
| less efficient | 11.5 | 11.1 | 25.9 | 25.0 |
| more efficient | 10.0 | 9.8 | 29.3 | 28.7 |

``` r

ends <- steps |>
  filter(work_rate == max(work_rate)) |>
  left_join(efficiency, by = c("cyclist", "true_gain")) |>
  mutate(label = sprintf("%s\ngain %.1f mL/min per W\ndelta efficiency %.1f%%", cyclist, gain, delta_efficiency))

ggplot(steps, aes(work_rate, vo2, colour = cyclist)) +
  geom_smooth(method = "lm", formula = y ~ x, se = FALSE, linewidth = 0.8) +
  geom_point(size = 2.4) +
  geom_text(data = ends, aes(label = label), hjust = 0, nudge_x = 3, size = 3.2, lineheight = 1) +
  scale_colour_manual(
    values = c("more efficient" = colours[["curve"]], "less efficient" = colours[["second"]]), guide = "none"
  ) +
  scale_x_continuous(breaks = c(50, 75, 100, 125), expand = expansion(mult = c(0.05, 0.55))) +
  scale_y_continuous(expand = expansion(mult = c(0.05, 0.12))) +
  labs(
    title = "Gain and efficiency from a step test",
    subtitle = gas_label("Mean VO2 of the last minute of each 4-minute step"),
    x = "Work rate (W)", y = gas_label("VO2 (mL/min)")
  ) +
  theme_whippr()
```

![](simulator_files/figure-html/efficiency-plot-1.png)![](simulator_files/figure-html/night-efficiency-plot-1.png)

At 100 W the dot of the less efficient cyclist lies 126 mL/min higher.
The simulated difference is (11.5 − 10) × 100 = 150 mL/min more oxygen:
each dot is the mean of the noisy breaths of one minute, so the dots do
not show it exactly. Questions: how close are the estimated gains to the
simulated ones? What happens to the estimate with only two steps, or
with 2-minute steps (not yet steady)? What happens when the steps go
above 150 W (see the gain in each domain, above)? For real data,
[`cycling_efficiency()`](https://fmmattioni.github.io/whippr/dev/reference/cycling_efficiency.md)
works out gross and delta efficiency of a step test from V̇O₂ and V̇CO₂.

## Exercise 3: intervals

Ten minutes at 100 W, then four intervals of 4 minutes at 270 W, with 3
minutes at 50 W between them. The hard minutes are above the critical
power of this cyclist (220 W), so V̇O₂ does not settle during them. A
common question about intervals is how long they keep V̇O₂ close to its
maximum.

``` r

intervals <- simulate_vo2(
  duration = c(600, rep(c(240, 180), 4)), work_rate = c(100, rep(c(270, 50), 4)), seed = 1
)

## each interval is 4 minutes of work and the 3 minutes after them
by_interval <- intervals |>
  mutate(seconds = t - lag(t, default = 0)) |>
  filter(t > 600) |>
  mutate(interval = floor((t - 600) / 420) + 1) |>
  group_by(interval) |>
  summarise(
    peak = max(VO2_noise_free),
    seconds_above_90 = sum(seconds[VO2_noise_free >= 0.9 * 3500]),
    first_above_90 = min(t[VO2_noise_free >= 0.9 * 3500]) - (600 + 420 * (first(interval) - 1))
  )

by_interval |>
  gt() |>
  fmt_number(columns = -interval, decimals = 0) |>
  cols_label(
    interval = "Interval", peak = "Peak VO2 (mL/min)", seconds_above_90 = "Seconds above 90% of VO2max",
    first_above_90 = "Above 90% after (s)"
  ) |>
  gt_whippr()
```

| Interval | Peak VO2 (mL/min) | Seconds above 90% of VO2max | Above 90% after (s) |
|----------|-------------------|-----------------------------|---------------------|
| 1        | 3,500             | 162                         | 84                  |
| 2        | 3,500             | 166                         | 80                  |
| 3        | 3,500             | 167                         | 79                  |
| 4        | 3,500             | 167                         | 79                  |

``` r

hard <- tibble(start = 600 + 420 * (0:3), end = start + 240)

ggplot(intervals, aes(t / 60)) +
  geom_rect(
    data = hard, aes(xmin = start / 60, xmax = end / 60, ymin = -Inf, ymax = Inf), inherit.aes = FALSE,
    fill = colours[["faint"]], alpha = 0.35
  ) +
  geom_hline(
    yintercept = c(0.9, 1) * 3500, colour = colours[["muted"]], linewidth = 0.4, linetype = c("22", "solid")
  ) +
  annotate(
    "text", x = 0, y = c(0.9, 1) * 3500, label = c(gas_code("90% of VO2max"), gas_code("VO2max")), parse = TRUE,
    hjust = 0, vjust = -0.5, size = 3.2, colour = colours[["muted"]]
  ) +
  geom_point(aes(y = VO2), colour = colours[["muted"]], size = 0.7) +
  geom_line(aes(y = VO2_noise_free), colour = colours[["curve"]], linewidth = 0.9) +
  annotate(
    "text", x = (hard$start + 120) / 60, y = 600, label = sprintf("%.0f s\nabove 90%%", by_interval$seconds_above_90),
    size = 3.2, lineheight = 1, colour = colours[["accent"]]
  ) +
  expand_limits(y = c(0, 3800)) +
  labs(
    title = "Four intervals of 4 minutes at 270 W",
    subtitle = "After 10 minutes at 100 W; 3 minutes at 50 W between them; shaded: the 4-minute intervals",
    x = "Time (min)", y = gas_label("VO2 (mL/min)")
  ) +
  theme_whippr()
```

![](simulator_files/figure-html/intervals-plot-1.png)![](simulator_files/figure-html/night-intervals-plot-1.png)

In each interval V̇O₂ passes 90% of V̇O_(2max) after about 80 s and stays
there for about 165 s.

The intervals also draw on W′. Four minutes at 270 W do (270 − 220) ×
240 = 12 kJ of work above the critical power, out of 20 kJ. Below the
critical power W′ is restored, in the model by the gap to the critical
power in each second: 3 minutes at 50 W give back more than was spent,
so each interval starts with a full W′ and the session can be completed
(0 exhaustions).

Questions: what happens with 2-minute intervals? With 250 W? With only 1
minute at 50 W between them? And with 7-minute intervals, which ask for
(270 − 220) × 420 = 21 kJ each? Read
[`?simulate_vo2`](https://fmmattioni.github.io/whippr/dev/reference/simulate_vo2.md)
first: the model has limits with short intervals and with the restoring
of W′ (see below).

## Exercise 4: a ramp, its lag and its end

In a **ramp test** the work rate rises steadily, here by 25 W each
minute after 4 minutes at 20 W. The ramp is given 20 minutes, more than
it can last: the test ends by itself, at exhaustion.

V̇O₂ cannot keep up with the ramp: it follows the work rate with a delay,
the **mean response time** ([Whipp et
al. 1981](https://doi.org/10.1152/jappl.1981.50.1.217)). In a ramp the
two phases of the rise merge into this one lag. Each phase lags by its
own time delay and time constant, weighted by its share of the rise:
0.25 × 5 s for phase I and 0.75 × (20 + 25) s for phase II, 35 s in all.

``` r

ramp <- simulate_vo2(
  duration = c(240, 1200), work_rate = c(20, 20), work_rate_end = c(20, 520), seed = 1
)

## the simulated lag, from the parameters of the simulation
true_lag <- with(
  attr(ramp, "simulation"), phase1_fraction * phase1_tau + (1 - phase1_fraction) * (time_delay + tau)
)
true_lag
#> [1] 35

## where the test ended
ramp_end <- attr(ramp, "simulation")$exhaustion
ramp_end
#>   time work_rate
#> 1 1030  349.1667

## below the threshold (150 W) and 2 minutes into the ramp, how far behind the target is the noise-free VO2?
lag <- ramp |>
  filter(t > 240 + 120, work_rate < 150) |>
  mutate(target_time = 240 + 60 * ((VO2_noise_free - unloaded) / 10 - 20) / 25, lag = t - target_time) |>
  summarise(lag = mean(lag))
lag
#> # A tibble: 1 × 1
#>     lag
#>   <dbl>
#> 1  35.0
```

``` r

## the target VO2 at a time t (s) of the ramp: the VO2 that the work rate of that moment would reach if it were
## held, unloaded + gain x work rate
target_at <- function(t) unloaded + 10 * (20 + 25 * (t - 240) / 60)
## the target as the protocol gives it: flat for 4 minutes, then a straight line to the end of the test
target_line <- tibble(t = c(0, 240, ramp_end$time)) |>
  mutate(target = target_at(pmax(t, 240)))

ggplot(ramp, aes(t / 60)) +
  geom_point(aes(y = VO2), colour = colours[["muted"]], size = 0.7) +
  geom_line(
    data = target_line, aes(y = target), colour = colours[["second"]], linewidth = 0.6, linetype = "22"
  ) +
  geom_line(aes(y = VO2_noise_free), colour = colours[["curve"]], linewidth = 0.9) +
  ## an arrow at 7 minutes, from the time the target had this VO2 to the time the noise-free VO2 reaches it
  annotate(
    "segment", x = (420 - lag$lag) / 60, xend = 420 / 60, y = target_at(420 - lag$lag),
    yend = target_at(420 - lag$lag), colour = colours[["accent"]], linewidth = 0.8,
    arrow = arrow(length = unit(5, "pt"), ends = "both")
  ) +
  annotate(
    "text", x = 420 / 60 + 0.2, y = target_at(420 - lag$lag),
    label = sprintf("lag %.0f s", lag$lag), hjust = 0, vjust = 1.2, size = 3.3, colour = colours[["accent"]]
  ) +
  annotate(
    "text", x = 8, y = 3300, label = "dashed: unloaded + gain x work rate,\nthe steady state below 150 W",
    hjust = 1, size = 3.2, lineheight = 1, colour = colours[["second"]]
  ) +
  annotate(
    "text", x = ramp_end$time / 60, y = 3500, label = gas_code("true VO2"), parse = TRUE, hjust = 1, vjust = 2.2,
    size = 3.2, colour = colours[["curve"]]
  ) +
  annotate(
    "text", x = ramp_end$time / 60, y = 700, hjust = 1, size = 3.2, lineheight = 1, colour = colours[["outlier"]],
    label = sprintf("the test ends by itself:\nexhaustion at %.0f W", ramp_end$work_rate)
  ) +
  labs(
    title = gas_label("VO2 lags behind a ramp", bold = TRUE),
    subtitle = "4 min at 20 W, then 25 W/min to exhaustion; grey circles: the breaths",
    x = "Time (min)", y = gas_label("VO2 (mL/min)")
  ) +
  theme_whippr()
```

![](simulator_files/figure-html/ramp-plot-1.png)![](simulator_files/figure-html/night-ramp-plot-1.png)

Below the threshold, V̇O₂ is 35 s behind its target. The ramp passes the
threshold (150 W) at minute 9.2. In the model the slow component starts
only after the work rate has been above the threshold for `slow_delay`
(150 s) without a break, at minute 11.7. From then on V̇O₂ rises faster
than the dashed line and closes the gap, until it reaches V̇O_(2max) at
minute 15. Above 150 W the dashed line is only the moderate gain
extended, no longer a steady state that could be reached.

**Where does the ramp end?** At 349 W, 2.2 minutes after V̇O₂ reached its
maximum. From the moment the ramp passes the critical power, W′ is drawn
on, faster and faster. The work above the critical power is the area of
a triangle, and it equals W′ when the work rate is

\text{peak work rate} = \text{critical power} + \sqrt{2 \times W' \times
\text{slope}}

with the slope of the ramp in watts per second ([Jones et
al. 2010](https://doi.org/10.1249/MSS.0b013e3181d9cf7f), their equation
10): 220 + √(2 × 20000 × 25 / 60) = 349 W. Two questions for the class.
A steeper ramp ends at a higher work rate: where do ramps of 15 and of
40 W/min end? And what does endurance training, which raises the
critical power, do to the peak work rate of a ramp?

What does an analysis of the breaths find?
[`incremental_mrt()`](https://fmmattioni.github.io/whippr/dev/reference/incremental_mrt.md),
with a straight line fitted up to the threshold (see [ramp response
time](https://fmmattioni.github.io/whippr/dev/articles/ramp-mrt.md)):

``` r

ramp_test <- ramp |>
  select(t, work_rate, VO2) |>
  incremental_normalize(
    incremental_type = "ramp", has_baseline = TRUE, baseline_length = 240,
    work_rate_magic = TRUE, baseline_intensity = 20, ramp_increase = 25
  )
mrt_linear <- incremental_mrt(ramp_test, method = "linear", vo2_get = unloaded + 10 * 150)
mrt_linear |> select(method, mrt, conf_low, conf_high)
#> # A tibble: 1 × 4
#>   method   mrt conf_low conf_high
#>   <chr>  <dbl>    <dbl>     <dbl>
#> 1 linear  32.8     24.2      41.4
```

The simulated lag is 35 s, and the estimate is 33 s with a 95%
confidence interval of 24 to 41 s. A question for the class: run it
again with `method = "exponential"`, which fits one exponential to the
whole ramp, up to the end of the test. Why is it so far from 35 s here?
(Hint: look at the ramp above the threshold.)

## Exercise 5: why we repeat transitions

The time constant of one transition is hard to read through the noise of
the breaths. Laboratories therefore repeat the same transition several
times and average them. With independent noise, averaging *n*
transitions divides the noise variance by *n*, so the confidence
interval of the time constant shrinks with the square root of *n*
([Lamarra et al. 1987](https://doi.org/10.1152/jappl.1987.62.5.2003)):
four transitions halve it.

A **95% confidence interval** is a range computed from the data. If the
experiment were repeated many times, about 95% of these ranges should
contain the simulated value. With the simulator we can repeat the
experiment as often as we like. Here, each experiment is 1, 2, 4 or 8
transitions from 20 to 100 W, fitted with
[`vo2_kinetics()`](https://fmmattioni.github.io/whippr/dev/reference/vo2_kinetics.md);
each is repeated 20 times with new noise:

``` r

one_experiment <- function(n, seed) {
  breaths <- simulate_vo2(duration = rep(360, 2 * n), work_rate = rep(c(20, 100), n), seed = seed)
  fit <- vo2_kinetics(
    breaths,
    intensity_domain = "moderate",
    protocol_onsets = seq(360, by = 720, length.out = n),
    protocol_baseline_length = 360,
    protocol_transition_length = 360,
    verbose = FALSE
  )
  fit$model_summary[[1]] |>
    filter(term == "tau") |>
    mutate(transitions = n, seed = seed)
}

experiments <- expand_grid(transitions = c(1, 2, 4, 8), repeat_number = 1:20) |>
  mutate(fit = map2(transitions, repeat_number, \(n, r) one_experiment(n, seed = 100 * n + r))) |>
  select(repeat_number, fit) |>
  unnest(fit)

widths <- experiments |>
  group_by(transitions) |>
  summarise(
    mean_tau = mean(estimate),
    spread_of_tau = sd(estimate),
    interval_width = mean(conf_high - conf_low),
    contain_truth = 100 * mean(conf_low <= 25 & conf_high >= 25)
  )

widths |>
  gt() |>
  fmt_number(columns = c(mean_tau, spread_of_tau, interval_width), decimals = 1) |>
  fmt_number(columns = contain_truth, decimals = 0) |>
  cols_label(
    transitions = "Transitions", mean_tau = "Mean time constant (s)", spread_of_tau = "Its spread (SD, s)",
    interval_width = "Mean width of the interval (s)", contain_truth = "Intervals that hold 25 s (%)"
  ) |>
  gt_whippr()
```

| Transitions | Mean time constant (s) | Its spread (SD, s) | Mean width of the interval (s) | Intervals that hold 25 s (%) |
|----|----|----|----|----|
| 1 | 25.3 | 4.5 | 11.8 | 85 |
| 2 | 25.3 | 2.9 | 8.8 | 90 |
| 4 | 25.3 | 1.9 | 6.1 | 90 |
| 8 | 25.3 | 1.5 | 4.2 | 80 |

``` r

experiments |>
  mutate(x = transitions * 1.015^(repeat_number - 10.5)) |>
  ggplot(aes(x, estimate)) +
  geom_hline(yintercept = 25, colour = colours[["accent"]], linewidth = 0.8) +
  annotate(
    "text", x = 11.5, y = 25, label = "simulated:\n25 s", hjust = 0, size = 3.3, lineheight = 1,
    colour = colours[["accent"]]
  ) +
  geom_linerange(aes(ymin = conf_low, ymax = conf_high), colour = colours[["curve"]], linewidth = 0.5, alpha = 0.7) +
  geom_point(colour = colours[["curve"]], size = 1.2) +
  scale_x_log10(breaks = c(1, 2, 4, 8), expand = expansion(mult = c(0.04, 0.12))) +
  labs(
    title = "More transitions, a narrower interval",
    subtitle = "Each line is one simulated experiment: the time constant and its 95% confidence interval",
    x = "Transitions averaged", y = "Time constant (s)"
  ) +
  theme_whippr()
```

![](simulator_files/figure-html/transitions-plot-1.png)![](simulator_files/figure-html/night-transitions-plot-1.png)

With one transition the interval is 11.8 s wide on average; with eight
it is 4.2 s, about 2.8 times narrower (the square root of 8 is 2.8). The
estimates also scatter less around the simulated 25 s. Count how many
intervals contain 25 s: with one, two, four and eight transitions, 85%,
90%, 90%, 80% of them did here. With few transitions that is fewer than
the 95% the intervals claim: they look a little too narrow. A question
for the class: run 200 experiments of one transition each. Does the
interval hold the simulated 25 s 95% of the time?

Before a study,
[`transitions_needed()`](https://fmmattioni.github.io/whippr/dev/reference/transitions_needed.md)
predicts how many transitions give an interval of a chosen width, from
the noise of the breaths and the size of the response. Its
`tau_interval` is the half-width: the interval is the time constant ±
that number, so compare it with half of the widths above. For this
cyclist:

``` r

transitions_needed(noise_sd = 70, amplitude = 800, target = 5, tau = 25)
#> # A tibble: 10 × 3
#>    transitions tau_interval enough
#>          <int>        <dbl> <lgl> 
#>  1           1         5.85 FALSE 
#>  2           2         4.10 TRUE  
#>  3           3         3.34 TRUE  
#>  4           4         2.89 TRUE  
#>  5           5         2.58 TRUE  
#>  6           6         2.36 TRUE  
#>  7           7         2.18 TRUE  
#>  8           8         2.04 TRUE  
#>  9           9         1.92 TRUE  
#> 10          10         1.82 TRUE
```

## Exercise 6: the power-duration curve

How long can a work rate above the critical power be held? In the lab,
the answer comes from several bouts to exhaustion on separate days. With
the simulator, give each bout more time than it can last (an hour), and
read when it ended:

``` r

severe_bouts <- tibble(load = c(240, 260, 280, 300, 340, 400)) |>
  mutate(
    ## 5 min at 20 W, then the work rate until exhaustion
    breaths = map(load, \(w) simulate_vo2(duration = c(300, 3600), work_rate = c(20, w), seed = 1)),
    seconds = map_dbl(breaths, \(b) attr(b, "simulation")$exhaustion$time) - 300,
    work = load * seconds # the work done in the bout, in joules
  )

## the work done in a bout is W' plus the critical power for every second it lasted: a straight line
work_time <- lm(work ~ seconds, data = severe_bouts)
estimates <- tibble(
  critical_power = coef(work_time)[["seconds"]], # W
  w_prime = coef(work_time)[["(Intercept)"]] / 1000 # kJ
)
estimates
#> # A tibble: 1 × 2
#>   critical_power w_prime
#>            <dbl>   <dbl>
#> 1           220.    20.1
```

``` r

curve <- tibble(seconds = seq(90, 1200, by = 5)) |>
  mutate(load = estimates$critical_power + 1000 * estimates$w_prime / seconds)

ggplot(severe_bouts, aes(seconds / 60, load)) +
  geom_hline(yintercept = estimates$critical_power, colour = colours[["accent"]], linewidth = 0.6, linetype = "22") +
  annotate(
    "text", x = 20, y = estimates$critical_power, hjust = 1, vjust = -0.6, size = 3.3,
    colour = colours[["accent"]], label = sprintf("critical power: %.0f W", estimates$critical_power)
  ) +
  geom_line(data = curve, colour = colours[["curve"]], linewidth = 0.9) +
  geom_point(colour = colours[["curve"]], size = 2.6) +
  geom_text(
    aes(label = sprintf("%.0f W: %.1f min", load, seconds / 60)), hjust = 0, nudge_x = 0.5, vjust = -0.3,
    size = 3.2, colour = colours[["muted"]]
  ) +
  scale_x_continuous(breaks = seq(0, 20, by = 5)) +
  ## the window of the plot: the curve runs on beyond it
  coord_cartesian(xlim = c(0, 20), ylim = c(200, 420)) +
  labs(
    title = "The higher the work rate, the sooner the end",
    subtitle = sprintf(
      "Six simulated bouts to exhaustion; the curve is critical power + W' / time, with W' = %.1f kJ",
      estimates$w_prime
    ),
    x = "Time to exhaustion (min)", y = "Work rate (W)"
  ) +
  theme_whippr()
```

![](simulator_files/figure-html/power-duration-plot-1.png)![](simulator_files/figure-html/night-power-duration-plot-1.png)

Each dot is one bout. The dots lie on a curve that falls steeply at
first and then flattens towards the critical power: a small drop in work
rate buys a lot of time when the work rate is close to the critical
power. This hyperbola is seen across kinds of exercise and species
([Jones et al. 2010](https://doi.org/10.1249/MSS.0b013e3181d9cf7f)).
Plotted as work against time, the same bouts lie on a straight line: its
slope is the critical power and its intercept is W′. The fit gives back
220 W and 20.1 kJ, the values the simulator was given (220 W and 20 kJ;
the small difference comes from the whole seconds of the simulation).

Questions for the class: with only two bouts, at 300 and 400 W, how well
are the two values found? Real bouts do not end on the second: add a
random error of 5% to each time (`seconds * rnorm(6, 1, 0.05)`) and fit
again. Which of the two values suffers more? And what does this curve
say about a work rate of 215 W?

## What the model leaves out

The simulator is simple on purpose. Before using it to argue about real
tests, know what it does not include:

- **A simple phase I.** It takes the same share of the rise, with the
  same time constant, after every change of work rate. Phase I is
  shorter from a loaded baseline, 15.9 against 19.8 s from unloaded
  pedalling in the simulations of [Benson et
  al. (2017)](https://doi.org/10.1152/japplphysiol.00988.2016), and
  probably in recovery ([Özyener et
  al. 2001](https://doi.org/10.1111/j.1469-7793.2001.t01-1-00891.x)).
  From rest it is larger, 39% of the rise against 19% from 0 W ([Whipp
  et al. 1982](https://doi.org/10.1152/jappl.1982.52.6.1506)), but the
  simulator has no rest (see the last point).
- **Only V̇O₂.** There is no V̇CO₂, ventilation, heart rate or lactate, so
  the simulator cannot teach thresholds, fat oxidation or heart rate.
  The breathing rate follows V̇O₂ only to time the breaths.
- **One time constant for everything.** The same `tau` is used at every
  work rate, going up and going down. The model does not make the
  response slower or faster with the domain, with age, with fitness, or
  with a warm-up.
- **A simple slow component.** It starts after a fixed delay and grows
  in a straight line with the work rate above the threshold. Measured
  slow components vary much more between participants. It needs the work
  rate to stay above the threshold for `slow_delay` (150 s), so the
  model gives no slow component in short intervals, although V̇O₂ may
  drift up over a session of them. In the recovery it falls with
  `slow_tau`, faster than the 460 to 539 s found after very heavy and
  severe exercise ([Özyener et
  al. 2001](https://doi.org/10.1111/j.1469-7793.2001.t01-1-00891.x)).
- **Too long at V̇O_(2max).** Close to the critical power, the simulated
  V̇O₂ reaches V̇O_(2max) early and stays there until exhaustion: in
  Exercise 1, from minute 4.7 to minute 8.3. In 11 adults, V̇O_(2max) was
  held for 5 s to 5.3 min on average, in bouts that lasted 2.2 to 9.3
  min ([Hill et
  al. 2002](https://doi.org/10.1097/00005768-200204000-00023)).
- **W′ comes back in a straight line.** Below the critical power, each
  second restores W′ by the gap to the critical power, up to its full
  size: the whole W′ is back after 100 s at 20 W, whatever was done
  before. This is the rule of the critical power model for intermittent
  exercise, and its authors note that it has not been verified ([Jones
  et al. 2010](https://doi.org/10.1249/MSS.0b013e3181d9cf7f)).
- **A simple drift.** It grows in a straight line from minute 20.
  Measured V̇O₂ did not change from minute 10-15 to minute 35-40 in the
  heavy domain ([Clark et
  al. 2019](https://doi.org/10.1152/japplphysiol.00207.2019)), was flat
  for an hour in the moderate domain ([Black et
  al. 2017](https://doi.org/10.1152/japplphysiol.00942.2016)), and rose
  later. From minute 30 to 180 in the moderate domain it rose by 5.5%
  with water and by 2.1% with 120 g of carbohydrate per hour, a
  difference that was not significant ([Norte et
  al. 2026](https://doi.org/10.1111/sms.70326)).
- **Fixed thresholds.** In reality the thresholds fall in long exercise.
  Estimated from a 3-minute all-out test, the critical power fell by 9%
  after 2 hours in the heavy domain with a placebo drink, but not with
  60 g of carbohydrate per hour ([Clark et
  al. 2019](https://doi.org/10.1152/japplphysiol.00207.2019)). It fell
  by 15% after 3 hours in the moderate domain with water, and by 4% with
  120 g per hour ([Norte et
  al. 2026](https://doi.org/10.1111/sms.70326)). The power at the first
  ventilatory threshold fell from 217 to 196 W after 2 hours just below
  it, while the heart rate at that threshold rose from 142 to 151
  beats/min ([Stevenson et al.
  2022](https://doi.org/10.1007/s00421-022-05036-9)).
- **No priming.** A heavy bout changes the response to the next one for
  up to 45 to 60 minutes: a larger phase II and a smaller slow
  component, with the same time constant ([Burnley et
  al. 2006](https://doi.org/10.1152/japplphysiol.00475.2006)). The
  simulator remembers only W′ and the drift from earlier exercise.
- **A late end below the critical power.** Exercise below the critical
  power ends only when V̇O₂ reaches V̇O_(2max). Close to the critical
  power that comes later than measured task failure, and low in the
  heavy domain it takes many hours (see [how long each domain
  lasts](#how-long-each-domain-lasts)).
- **Clean noise.** The noise is independent and normal, the same for
  everyone and at every intensity. Real breaths also hold coughs,
  swallows and sighs (outliers), and the noise differs between
  participants.
- **No rest and no cadence.** At 0 W the model pedals without a load: it
  gives the V̇O₂ of unloaded cycling, not of rest. The cadence does not
  exist, so it cannot change the gain.

## In short

| Exercise | What it shows | What to change | Evidence for the model |
|----|----|----|----|
| The gain in each domain | 10 mL/min per watt up to the threshold; above it the gain creeps up with the work rate and with time; above the critical power there is no steady state. | `gain`, `heavy_gain`, `slow_delay`, `slow_tau` | Experimental studies ([Barstow and Molé 1991](https://doi.org/10.1152/jappl.1991.71.6.2099); [Özyener et al. 2001](https://doi.org/10.1111/j.1469-7793.2001.t01-1-00891.x)); reference values, n = 54 ([Hansen et al. 1987](https://doi.org/10.1016/0002-9149(87)91190-8)) |
| One work rate in each domain | A steady state in the moderate domain, a slow component in the heavy domain, a rise to V̇O_(2max) and exhaustion in the severe domain. | `work_rate`, `work_rate_get`, `work_rate_cp`, `w_prime` | Experimental studies ([Whipp et al. 1981](https://doi.org/10.1152/jappl.1981.50.1.217); [Poole et al. 1988](https://doi.org/10.1080/00140138808966766)); review ([Jones et al. 2010](https://doi.org/10.1249/MSS.0b013e3181d9cf7f)) |
| Long exercise | V̇O₂ drifts up by 2% per hour in the moderate domain and faster in the heavy domain; close to the critical power the drift ends the exercise, later than measured. | `drift`, `drift_start`, `work_rate` | Single studies, n = 11 to 16 ([Black et al. 2017](https://doi.org/10.1152/japplphysiol.00942.2016); [Clark et al. 2019](https://doi.org/10.1152/japplphysiol.00207.2019); [Norte et al. 2026](https://doi.org/10.1111/sms.70326)); review ([Burnley and Jones 2007](https://doi.org/10.1080/17461390701456148)); the heavy-domain curve is a choice of whippr |
| Efficiency | A higher gain means more oxygen for the same work: delta efficiency = 6000 / (gain × 20.9), with 20.9 J per mL of oxygen. | `gain` | Reference values, n = 54 ([Hansen et al. 1987](https://doi.org/10.1016/0002-9149(87)91190-8)); single study, n = 5 ([Hughson and Inman 1986](https://doi.org/10.1152/jappl.1986.61.1.373)); derivation ([Weir 1949](https://doi.org/10.1113/jphysiol.1949.sp004363)) |
| Intervals | How long each interval keeps V̇O₂ above 90% of V̇O_(2max), and how much of W′ it draws. | `duration`, `work_rate`, `vo2max`, `w_prime` | Simulation |
| Ramp | V̇O₂ lags behind a ramp by the mean response time of its two phases, 35 s; the ramp ends at the critical power + √(2 × W′ × slope). | `time_delay`, `tau`, `phase1_fraction`, `phase1_tau`, the ramp slope, `w_prime` | Experimental studies ([Whipp et al. 1981](https://doi.org/10.1152/jappl.1981.50.1.217), [1982](https://doi.org/10.1152/jappl.1982.52.6.1506)); review ([Jones et al. 2010](https://doi.org/10.1249/MSS.0b013e3181d9cf7f)); simulation |
| Repeated transitions | The interval of the time constant narrows with the square root of the number of transitions. | `noise`, the number of transitions | Experimental and statistical study, n = 5 ([Lamarra et al. 1987](https://doi.org/10.1152/jappl.1987.62.5.2003)); simulation |
| Power-duration curve | Time to exhaustion = W′ / (work rate − critical power); work against time is a straight line. | `work_rate_cp`, `w_prime` | Review ([Jones et al. 2010](https://doi.org/10.1249/MSS.0b013e3181d9cf7f)); single studies, n = 8 to 11 ([Poole et al. 1988](https://doi.org/10.1080/00140138808966766); [Hill et al. 2002](https://doi.org/10.1097/00005768-200204000-00023); [Black et al. 2017](https://doi.org/10.1152/japplphysiol.00942.2016)) |

## References

Barstow TJ, Molé PA. Linear and nonlinear characteristics of oxygen
uptake kinetics during heavy exercise. J Appl Physiol.
1991;71(6):2099-2106.
[doi:10.1152/jappl.1991.71.6.2099](https://doi.org/10.1152/jappl.1991.71.6.2099)

Benson AP, Grassi B, Rossiter HB. A validated model of oxygen uptake and
circulatory dynamic interactions at exercise onset in humans. J Appl
Physiol. 2013;115(5):743-755.
[doi:10.1152/japplphysiol.00184.2013](https://doi.org/10.1152/japplphysiol.00184.2013)

Benson AP, Bowen TS, Ferguson C, Murgatroyd SR, Rossiter HB. Data
collection, handling, and fitting strategies to optimize accuracy and
precision of oxygen uptake kinetics estimation from breath-by-breath
measurements. J Appl Physiol. 2017;123(1):227-242.
[doi:10.1152/japplphysiol.00988.2016](https://doi.org/10.1152/japplphysiol.00988.2016)

Black MI, Jones AM, Blackwell JR, Bailey SJ, Wylie LJ, McDonagh STJ, et
al. Muscle metabolic and neuromuscular determinants of fatigue during
cycling in different exercise intensity domains. J Appl Physiol.
2017;122(3):446-459.
[doi:10.1152/japplphysiol.00942.2016](https://doi.org/10.1152/japplphysiol.00942.2016)

Burnley M, Doust JH, Jones AM. Time required for the restoration of
normal heavy exercise V̇O₂ kinetics following prior heavy exercise. J
Appl Physiol. 2006;101(5):1320-1327.
[doi:10.1152/japplphysiol.00475.2006](https://doi.org/10.1152/japplphysiol.00475.2006)

Burnley M, Jones AM. Oxygen uptake kinetics as a determinant of sports
performance. Eur J Sport Sci. 2007;7(2):63-79.
[doi:10.1080/17461390701456148](https://doi.org/10.1080/17461390701456148)

Clark IE, Vanhatalo A, Thompson C, Joseph C, Black MI, Blackwell JR, et
al. Dynamics of the power-duration relationship during prolonged
endurance exercise and influence of carbohydrate ingestion. J Appl
Physiol. 2019;127(3):726-736.
[doi:10.1152/japplphysiol.00207.2019](https://doi.org/10.1152/japplphysiol.00207.2019)

Hansen JE, Sue DY, Wasserman K. Predicted values for clinical exercise
testing. Am Rev Respir Dis. 1984;129(2 Pt 2):S49-S55.
[doi:10.1164/arrd.1984.129.2P2.S49](https://doi.org/10.1164/arrd.1984.129.2P2.S49)

Hansen JE, Sue DY, Oren A, Wasserman K. Relation of oxygen uptake to
work rate in normal men and men with circulatory disorders. Am J
Cardiol. 1987;59(6):669-674.
[doi:10.1016/0002-9149(87)91190-8](https://doi.org/10.1016/0002-9149(87)91190-8)

Hill DW, Poole DC, Smith JC. The relationship between power and the time
to achieve VO2max. Med Sci Sports Exerc. 2002;34(4):709-714.
[doi:10.1097/00005768-200204000-00023](https://doi.org/10.1097/00005768-200204000-00023)

Hughson RL, Inman MD. Oxygen uptake kinetics from ramp work tests:
variability of single test values. J Appl Physiol. 1986;61(1):373-376.
[doi:10.1152/jappl.1986.61.1.373](https://doi.org/10.1152/jappl.1986.61.1.373)

Jones AM, Vanhatalo A, Burnley M, Morton RH, Poole DC. Critical power:
implications for determination of VO2max and exercise tolerance. Med Sci
Sports Exerc. 2010;42(10):1876-1890.
[doi:10.1249/MSS.0b013e3181d9cf7f](https://doi.org/10.1249/MSS.0b013e3181d9cf7f)

Lamarra N, Whipp BJ, Ward SA, Wasserman K. Effect of interbreath
fluctuations on characterizing exercise gas exchange kinetics. J Appl
Physiol. 1987;62(5):2003-2012.
[doi:10.1152/jappl.1987.62.5.2003](https://doi.org/10.1152/jappl.1987.62.5.2003)

Murias JM, Spencer MD, Kowalchuk JM, Paterson DH. Influence of phase I
duration on phase II VO2 kinetics parameter estimates in older and young
adults. Am J Physiol Regul Integr Comp Physiol. 2011;301(1):R218-R224.
[doi:10.1152/ajpregu.00060.2011](https://doi.org/10.1152/ajpregu.00060.2011)

Norte BR, Slinn MM, Johnson KO, Mahon E, Shepherd SO, Strauss JA, et
al. Graded carbohydrate ingestion up to 120 g/h attenuates the reduction
in critical power following 3 h of moderate-intensity exercise in a
dose-dependent manner. Scand J Med Sci Sports. 2026;36(6):e70326.
[doi:10.1111/sms.70326](https://doi.org/10.1111/sms.70326)

Özyener F, Rossiter HB, Ward SA, Whipp BJ. Influence of exercise
intensity on the on- and off-transient kinetics of pulmonary oxygen
uptake in humans. J Physiol. 2001;533(3):891-902.
[doi:10.1111/j.1469-7793.2001.t01-1-00891.x](https://doi.org/10.1111/j.1469-7793.2001.t01-1-00891.x)

Poole DC, Jones AM. Oxygen uptake kinetics. Compr Physiol.
2012;2(2):933-996.
[doi:10.1002/cphy.c100072](https://doi.org/10.1002/cphy.c100072)

Poole DC, Ward SA, Gardner GW, Whipp BJ. Metabolic and respiratory
profile of the upper limit for prolonged exercise in man. Ergonomics.
1988;31(9):1265-1279.
[doi:10.1080/00140138808966766](https://doi.org/10.1080/00140138808966766)

Stevenson JD, Kilding AE, Plews DJ, Maunder E. Prolonged cycling reduces
power output at the moderate-to-heavy intensity transition. Eur J Appl
Physiol. 2022;122(12):2673-2682.
[doi:10.1007/s00421-022-05036-9](https://doi.org/10.1007/s00421-022-05036-9)

Weir JB de V. New methods for calculating metabolic rate with special
reference to protein metabolism. J Physiol. 1949;109(1-2):1-9.
[doi:10.1113/jphysiol.1949.sp004363](https://doi.org/10.1113/jphysiol.1949.sp004363)

Whipp BJ, Davis JA, Torres F, Wasserman K. A test to determine
parameters of aerobic function during exercise. J Appl Physiol.
1981;50(1):217-221.
[doi:10.1152/jappl.1981.50.1.217](https://doi.org/10.1152/jappl.1981.50.1.217)

Whipp BJ, Ward SA, Lamarra N, Davis JA, Wasserman K. Parameters of
ventilatory and gas exchange dynamics during exercise. J Appl Physiol.
1982;52(6):1506-1513.
[doi:10.1152/jappl.1982.52.6.1506](https://doi.org/10.1152/jappl.1982.52.6.1506)
