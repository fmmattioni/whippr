# From thresholds to training zones

A ramp test is often done for one reason: to find two thresholds and
turn them into training zones. That takes four steps, and each one has a
trap:

1.  **Know what the thresholds mean.** Exercise intensity falls into
    three domains, in which the body responds differently. A threshold
    estimates where one domain passes into the next. That passage is a
    narrow transition, not a sharp line.
2.  **Find them.** You find them by eye, from several plots that must
    agree.
3.  **Translate them.** A threshold is found as a V̇O₂. Training is done
    at a work rate. The work rate of the ramp at that moment is not the
    right one.
4.  **Build the zones**, and know what heart rate can and cannot tell
    you about them.

This article goes through the four steps with the example ramp test of
whippr and with simulated tests, in which the response without noise is
known.

``` r

library(whippr)
library(dplyr)
library(tidyr)
library(purrr)
library(ggplot2)
library(gt)

## the colours of the whippr plots, for the figures of this article
colours <- whippr_colours()

## a result as a table: numbers with four significant digits, in the look of whippr
as_table <- function(result) {
  result |>
    mutate(across(where(is.numeric), \(x) as.character(signif(x, 4)))) |>
    gt() |>
    sub_missing(missing_text = "") |>
    gt_whippr()
}
```

## 1. The three intensity domains

When you exercise at a constant work rate, V̇O₂ (the oxygen the body
takes up each minute) first rises and then, at an easy work rate, levels
off. How it behaves after the first minutes depends on how hard the
exercise is. Three patterns are seen. A range of work rates in which V̇O₂
and blood lactate behave similarly over time is called an **intensity
domain** ([Jamnick et
al. 2020](https://doi.org/10.1007/s40279-020-01322-8)):

- **Moderate.** V̇O₂ levels off within a few minutes, and blood lactate
  stays near its resting value.
- **Heavy.** V̇O₂ keeps rising for many minutes before it levels off,
  later and higher than expected. This extra rise is the **slow
  component**. Blood lactate rises, then holds steady.
- **Severe.** V̇O₂ never levels off: it rises until it reaches V̇O_(2max),
  and exhaustion follows soon after. Blood lactate keeps rising.

[`simulate_vo2()`](https://fmmattioni.github.io/whippr/dev/reference/simulate_vo2.md)
shows the three patterns. Its default cyclist is a fit young adult with
the gas exchange threshold at 150 W, the critical power at 220 W, and a
V̇O_(2max) of 3500 mL/min (both terms are explained below). Here are
three constant loads, one in each domain, each after 3 minutes at 20 W
and each given 15 minutes:

``` r

loads <- tibble(
  domain = c("moderate", "heavy", "severe"),
  load = c(110, 190, 260) # W
)

bouts <- loads |>
  mutate(data = map(load, \(w) simulate_vo2(duration = c(180, 900), work_rate = c(20, w), seed = 1))) |>
  unnest(data) |>
  mutate(minute = (t - 180) / 60)
```

![](thresholds-zones_files/figure-html/domains-1.png)![](thresholds-zones_files/figure-html/night-domains-1.png)

Look at what V̇O₂ does after the third minute: it is flat at 110 W, still
rising at 190 W, and at 260 W it climbs until it reaches V̇O_(2max). The
severe bout was given 15 minutes, but it ends by itself after 8.3
minutes: the simulated cyclist is exhausted. The faint dots are the
breaths, which scatter around the response as measured breaths do.

### The boundaries between the domains

Two boundaries separate the three domains.

- **Moderate to heavy: the lactate threshold.** It is the highest V̇O₂
  without a rise of blood lactate above its resting value. In a ramp
  test it is estimated from the breathing, as the **gas exchange
  threshold (GET)**, also called the estimated lactate threshold or the
  first ventilatory threshold ([Keir et
  al. 2022](https://doi.org/10.1007/s40279-021-01581-z)).
- **Heavy to severe: the maximal metabolic steady state.** It is the
  highest work rate at which V̇O₂ and blood lactate can still level off.
  The **critical power** (found from several bouts to exhaustion: the
  work rate at which the curve of power against time to exhaustion
  levels off) and the **maximal lactate steady state** (MLSS, the
  highest work rate at which blood lactate stays steady over 30 minutes)
  both estimate it. In 8 men, V̇O₂ levelled off at the critical power,
  but rose to V̇O_(2max) slightly above it ([Poole et
  al. 1988](https://doi.org/10.1080/00140138808966766); [Poole et
  al. 2016](https://doi.org/10.1249/MSS.0000000000000939)).
- In a ramp test, the second boundary shows as the **respiratory
  compensation point (RCP)**, the point from which breathing rises
  faster than the CO₂ to be cleared. In 12 men, the V̇O₂ at the RCP (3.34
  L/min) did not differ from the V̇O₂ at the critical power (3.29 L/min)
  and at the MLSS (3.27 L/min) ([Keir et
  al. 2015](https://doi.org/10.1249/MSS.0000000000000613)). Whether the
  RCP marks this boundary is still debated ([Keir et
  al. 2022](https://doi.org/10.1007/s40279-021-01581-z); [Jamnick et
  al. 2020](https://doi.org/10.1007/s40279-020-01322-8)), but it is the
  marker a ramp test gives.

**A boundary is a narrow transition, not a sharp line.** The body does
not switch from one pattern to the other at one exact work rate, and a
threshold is not a point that can be read off without error. Three
things blur it:

- *The physiology.* It is not known whether the passage from heavy to
  severe is crisp, or whether there is a band of work rates in which the
  response cannot be predicted ([Poole et
  al. 2016](https://doi.org/10.1249/MSS.0000000000000939)).
- *The day.* The maximal metabolic steady state may itself vary from day
  to day ([Iannetta et
  al. 2020b](https://doi.org/10.1249/MSS.0000000000002343)).
- *The measurement.* Every method estimates the boundary with some
  error. Two estimates of a threshold within about 100 mL/min of each
  other are usually taken as the same ([Keir et
  al. 2022](https://doi.org/10.1007/s40279-021-01581-z)), and a
  difference of 5% is the typical error commonly accepted for measures
  of the heavy to severe boundary ([Iannetta et
  al. 2020b](https://doi.org/10.1249/MSS.0000000000002343)).

So read each threshold in this article as the best estimate of the
middle of a narrow transition region. A work rate a few watts below it
is not safely in the lower domain, and one a few watts above it is not
surely in the higher one.

Why not simply use a percentage of V̇O_(2max)? Because the boundaries
fall at very different percentages in different participants. In 100
women and men, the lactate threshold fell between 45 and 74% of
V̇O_(2max), and the MLSS between 69 and 96% ([Iannetta et
al. 2020a](https://doi.org/10.1249/MSS.0000000000002147)). The same
percentage puts one participant in the moderate domain and another in
the heavy domain. That is why the thresholds of each participant are
needed.

## 2. Find the thresholds by eye

whippr does not find the thresholds for you. You find them by looking at
how breathing and gas exchange change during the test.
[`plot_thresholds()`](https://fmmattioni.github.io/whippr/dev/reference/plot_thresholds.md)
draws the plots that Keir et
al. ([2022](https://doi.org/10.1007/s40279-021-01581-z)) recommend, in
the order of their [Exercise Thresholds
App](https://exercisethresholds.com/), and draws the thresholds you give
across all of them, so that you can check that they agree.

The example ramp test has 4 minutes at 20 W, then a ramp of 25 W/min to
exhaustion. Its thresholds, found by eye, are at 2000 mL/min (GET) and
2900 mL/min (RCP):

``` r

ramp <- read_data(system.file("ramp_cosmed.xlsx", package = "whippr")) |>
  incremental_normalize(
    incremental_type = "ramp",
    baseline_length = 240, # 4 minutes before the ramp, in s
    work_rate_magic = TRUE, # work out the work rate of each breath
    baseline_intensity = 20, # W
    ramp_increase = 25 # W/min
  ) |>
  detect_outliers(test_type = "incremental", verbose = FALSE)
```

``` r

plot_thresholds(ramp, vo2_get = 2000, vo2_rcp = 2900)
```

![](thresholds-zones_files/figure-html/threshold-plot-1.png)![](thresholds-zones_files/figure-html/night-threshold-plot-1.png)

Each panel says under its title what to look for. Read them as a set:

| Panel | At the GET | At the RCP |
|----|----|----|
| V̇_(E) (ventilation) | rises faster | rises faster again |
| V̇CO₂ | rises faster than V̇O₂: the slope of V̇CO₂ against V̇O₂ steepens (the V-slope method) |  |
| P_(ET)CO₂ (CO₂ at the end of each breath) | stops rising, stays flat | falls |
| P_(ET)O₂ (O₂ at the end of each breath) | stops falling, rises |  |
| V̇_(E)/V̇CO₂ (air breathed per litre of CO₂) | stays flat | rises |
| V̇_(E)/V̇O₂ (air breathed per litre of O₂) | rises |  |
| RER (V̇CO₂/V̇O₂) | rises faster; must not fall and turn up early in the test |  |
| V̇_(E) against V̇CO₂ |  | rises faster than V̇CO₂ |

### Why do these signs appear?

Each sign follows from what happens in the working muscle and in the
blood. Here is the chain, one link at a time, as Keir et
al. ([2022](https://doi.org/10.1007/s40279-021-01581-z), sections 4 and
5) describe it.

**1. Below the GET, breathing keeps pace with both gases.** Nearly all
the energy comes from the use of oxygen. The muscle takes up O₂ and
gives off CO₂ at about the same rate. It makes pyruvate about as fast as
its mitochondria take it up and oxidise it, so little pyruvate is turned
into lactate, and lactate stays low. *What you see:* V̇CO₂ rises in a
straight line with V̇O₂, and V̇_(E) rises in proportion to both. V̇_(E)/V̇O₂
settles after an early fall, P_(ET)O₂ falls slowly and P_(ET)CO₂ rises
slowly.

**2. At the GET, lactate and hydrogen ions start to accumulate.** The
muscle now makes pyruvate faster than its mitochondria can take it up
and oxidise it. More and more of the pyruvate is turned into lactate.
Lactate and hydrogen ions (H⁺) accumulate in the muscle, and both are
carried out into the blood, where lactate rises above its resting value.
This is the lactate threshold.

**3. Bicarbonate buffers the hydrogen ions, and that releases extra
CO₂.** In the blood, most of the hydrogen ions (about 65%) are taken up
by bicarbonate (HCO₃⁻); haemoglobin (about 30%) and the proteins and
phosphates of the plasma (about 5%) take up the rest:

H^+ + HCO_3^- \rightarrow H_2CO_3 \rightarrow H_2O + CO_2

So the lungs must now clear two sources of CO₂: the CO₂ made when fuel
is oxidised, and the CO₂ released by the buffering. *What you see:* V̇CO₂
rises faster than V̇O₂ (the V̇CO₂ panel: this bend is the gas exchange
threshold), and RER, which is V̇CO₂ divided by V̇O₂, climbs more steeply.

**4. From the GET to the RCP, breathing follows CO₂, not O₂.**
Ventilation is set by the CO₂ that arrives at the lungs. So V̇_(E) rises
with V̇CO₂, and therefore faster than V̇O₂. *What you see:* V̇_(E) rises
faster (the V̇_(E) panel: the first ventilatory threshold). V̇_(E)/V̇O₂ and
P_(ET)O₂ start to rise, because more air is breathed for each litre of
O₂. V̇_(E)/V̇CO₂ and P_(ET)CO₂ stay flat, because breathing still matches
the CO₂. This stretch is called **isocapnic buffering**: the buffering
goes on, the CO₂ pressure stays the same, and the hydrogen ion
concentration of the blood rises only a little.

**5. At the RCP, breathing rises faster than CO₂.** Well above the
lactate threshold, bicarbonate can no longer keep up with the hydrogen
ions that arrive, and their concentration in the blood rises more and
more: a metabolic acidosis develops. With it, V̇_(E) rises faster than
both V̇CO₂ and V̇O₂. This extra breathing (hyperventilation) removes
additional CO₂ and lowers the CO₂ pressure of the arterial blood, which
slows the rise of the hydrogen ions: breathing *compensates* for the
acidosis, which gives the respiratory compensation point its name. *What
you see:* V̇_(E) rises faster again (the second ventilatory threshold),
V̇_(E)/V̇CO₂ starts to rise and P_(ET)CO₂ starts to fall, both after a
flat stretch, and in the last panel V̇_(E) rises faster than V̇CO₂.

You will often read that during hard exercise “the muscles make acid”.
That is too loose. The precise statement is the chain above: above the
lactate threshold, lactate and hydrogen ions accumulate in the muscle
and the blood; bicarbonate buffers most of the hydrogen ions, which
releases extra CO₂; and later, at the RCP, ventilation rises beyond what
the CO₂ requires.

### Why everything is plotted against V̇O₂

Every panel has V̇O₂ on its x-axis, not time or work rate. The V̇O₂ at a
threshold does not depend on how steep the ramp is, but the work rate at
which it appears does ([Keir et
al. 2022](https://doi.org/10.1007/s40279-021-01581-z)). A threshold
given as a V̇O₂ is a property of the participant; a threshold given as a
work rate of the ramp is a property of the participant and of the
protocol. The panels are aligned on the same V̇O₂ axis so that a
threshold seen in one can be checked in the others.

### Why the start of the test is left out

The baseline and the first minute of the ramp are left out
(`exclude_start = 60`). Early in the test, each variable responds at its
own speed: V̇CO₂ and V̇_(E) adjust more slowly than V̇O₂. Their early
shapes reflect those speeds, not lactate, and can look like a threshold
([Keir et al. 2022](https://doi.org/10.1007/s40279-021-01581-z)).

### Check RER first: the pseudo-threshold

Some participants breathe more than they need before the test, often
from nerves. This **hyperventilation** blows off CO₂ that the body holds
in reserve. When the test starts, part of the CO₂ made by the muscles
goes into refilling that reserve, so V̇CO₂ rises slowly. Once the reserve
is full, V̇CO₂ rises faster, and this bend looks like a threshold,
although lactate has not risen. It is a **pseudo-threshold**. The sign
is in RER: it falls early in the test, then turns up ([Keir et
al. 2022](https://doi.org/10.1007/s40279-021-01581-z)).

The example test has one. RER was 0.97 in the last minute before the
ramp; smoothed, it fell to 0.90 at a V̇O₂ of about 1350 mL/min, then
rose. At that V̇O₂, V̇CO₂ bends upward too:

![](thresholds-zones_files/figure-html/pseudo-threshold-1.png)![](thresholds-zones_files/figure-html/night-pseudo-threshold-1.png)

The bend at about 1350 mL/min comes from the CO₂ reserve, not from
lactate. Keir et al. advise to ignore the data up to the turn in RER and
to look for the GET after it. Better still, do not start the test until
RER is steady and below 1.0, usually 0.75 to 0.9, and extend the
baseline until it is.

After the pseudo-threshold, the GET of this test is at 2000 mL/min. From
there V̇CO₂ rises faster than V̇O₂, V̇_(E)/V̇O₂ and P_(ET)O₂ rise while
V̇_(E)/V̇CO₂ stays flat, and RER climbs steeply. Keir et al. also advise
to look for the GET in the first two thirds of the test, because the RCP
comes later.

### Finding the RCP

Look for the RCP above the GET, where V̇_(E)/V̇CO₂ starts to rise and
P_(ET)CO₂ starts to fall. Both should change from a period of stability,
not continue a rise or a fall that began earlier: otherwise the RCP is
placed too high ([Keir et
al. 2022](https://doi.org/10.1007/s40279-021-01581-z)). The panel of
V̇_(E) against V̇CO₂ helps: V̇_(E) rises in step with V̇CO₂ up to the RCP,
then faster.

In this test P_(ET)CO₂ does not stay quite flat above the GET: it drifts
down slowly. Keir et al. show this pattern after an early turn in RER,
and warn that P_(ET)CO₂ can then mislead. The clearer signs come near
2900 mL/min, where V̇_(E)/V̇CO₂ starts its steady rise and P_(ET)CO₂ its
steady fall.

Two last points from the same review:

- Thresholds found within about 100 mL/min of each other are usually
  taken as the same. That is about how much V̇O₂ scatters around its mean
  in steady exercise.
- When the thresholds cannot be seen clearly (after strong
  hyperventilation, with irregular breathing or very noisy data, or when
  the effort was not maximal), repeat the test; if you cannot, report
  them as inconclusive.

### When the breaths are too noisy

Breaths scatter around the response, and in some tests the scatter hides
the bends. Averaging the breaths over time then helps. In
breath-by-breath data of incremental tests, a 30-s average left about
10% of the breath-to-breath scatter of V̇O₂, and so did a 15-breath
running average ([Robergs et al.
2010](https://doi.org/10.2165/11319670-000000000-00000)). The cost is
fewer points.

whippr’s own functions do it. Keep the breaths of the ramp without the
outliers, average them in 30-s bins with
[`perform_average()`](https://fmmattioni.github.io/whippr/dev/reference/perform_average.md),
and draw the bins with
[`plot_thresholds()`](https://fmmattioni.github.io/whippr/dev/reference/plot_thresholds.md).
Averaged data have no `protocol_phase` column, so
[`plot_thresholds()`](https://fmmattioni.github.io/whippr/dev/reference/plot_thresholds.md)
takes all their rows as the test:

``` r

binned <- ramp |>
  filter(protocol_phase == "ramp", !outlier) |>
  perform_average(type = "bin", bins = 30)

plot_thresholds(binned, vo2_get = 2000, vo2_rcp = 2900)
```

![](thresholds-zones_files/figure-html/threshold-bins-1.png)![](thresholds-zones_files/figure-html/night-threshold-bins-1.png)

The bends are easier to see, and they fall where the breaths put them.
But each bin of this ramp is about 120 mL/min of V̇O₂ above the one
before, more than the 100 mL/min within which two thresholds count as
the same ([Keir et
al. 2022](https://doi.org/10.1007/s40279-021-01581-z)). So a threshold
can be placed only to within about one bin. Use the bins to see where
the bends are, then place the thresholds on the breaths, as Keir et
al. do in their figures. Bins of 10 or 15 s (`bins = 10`) keep more
points.

### What about the Wasserman plot?

Clinical reports use the nine-panel plot of Wasserman
([`plot_wasserman()`](https://fmmattioni.github.io/whippr/dev/reference/plot_wasserman.md),
see [other
indices](https://fmmattioni.github.io/whippr/dev/articles/test-indices.md)).
It is a clinical overview of the heart, the lungs and gas exchange, not
a tool for thresholds. Glaab and Taube
([2022](https://doi.org/10.1186/s12931-021-01895-6)) find the anaerobic
threshold (their name for the GET) from three of its panels, two of them
against time rather than V̇O₂, and leave out the RCP “due to its
relatively low clinical worth”. For training, both thresholds matter,
and
[`plot_thresholds()`](https://fmmattioni.github.io/whippr/dev/reference/plot_thresholds.md)
is the better tool.

## 3. Translate the thresholds into work rates

### Why the ramp’s work rate is the wrong answer

You have the V̇O₂ of each threshold. The obvious next step is to look up
the work rate of the ramp at that V̇O₂ and prescribe it. That work rate
is too high, for two reasons.

**V̇O₂ lags behind the ramp.** When the work rate rises, V̇O₂ follows
after a delay: blood takes some seconds to travel from the muscles to
the lungs, and the muscles take some more to adjust. In a ramp, the V̇O₂
you measure belongs to the work rate of some seconds earlier. This lag
is the **mean response time** (MRT). In healthy adults it is about 30 s,
usually between 20 and 60 s ([Keir et
al. 2022](https://doi.org/10.1007/s40279-021-01581-z)). At 25 W/min, 40
s of lag is about 17 W.

**Above the GET, V̇O₂ has no time for its slow component.** At a constant
work rate in the heavy domain, V̇O₂ keeps rising for many minutes. In a
ramp, the work rate moves on before that happens. So above the GET, a
constant work rate reaches a given V̇O₂ at fewer watts than the ramp
says, and the gap grows the further above the GET you go ([Keir et
al. 2018](https://doi.org/10.1139/apnm-2017-0826)).

The simulation shows both. Here is a ramp of 25 W/min to exhaustion, and
the V̇O₂ at which the same cyclist levels off after 30 minutes at a range
of constant loads:

``` r

ramp_sim <- simulate_vo2(
  duration = c(240, 1200), # 4 minutes at 20 W, then a ramp that is given 20 minutes and ends at exhaustion
  work_rate = c(20, 20),
  work_rate_end = c(20, 520),
  seed = 1
)

## the VO2 after 30 minutes at a constant load, without noise and without the slow drift of long exercise
settled_vo2 <- function(load) {
  bout <- simulate_vo2(duration = c(180, 1800), work_rate = c(20, load), drift = 0, noise = 0)
  last(bout$VO2_noise_free)
}

## up to the critical power (220 W): above it VO2 does not level off
steady <- tibble(load = seq(40, 220, by = 5)) |>
  mutate(vo2 = map_dbl(load, settled_vo2))

## the VO2 of the two thresholds of this cyclist: the GET at 150 W, and the RCP placed at 215 W, just inside the
## heavy domain (at 220 W itself, one watt too many in the translation would cross into the severe domain)
vo2_get_sim <- steady |> filter(load == 150) |> pull(vo2)
vo2_rcp_sim <- steady |> filter(load == 215) |> pull(vo2)

## the work rate of the ramp when VO2 first reached each of them
ramp_at <- function(vo2) ramp_sim |> filter(VO2_noise_free >= vo2) |> slice(1) |> pull(work_rate)
```

![](thresholds-zones_files/figure-html/ramp-gap-1.png)![](thresholds-zones_files/figure-html/night-ramp-gap-1.png)

The arrows go from the work rate of the ramp to the constant work rate
that gives the same V̇O₂. The RCP of this cyclist is placed at the V̇O₂ of
215 W, just below the critical power. At the GET the gap is 15 W: the
lag alone. At the RCP it is 38 W: the lag, plus the slow component the
ramp had no time for. (The ramp itself went on to 349 W, where the
simulated cyclist was exhausted; the figure shows it up to just below
V̇O_(2max).)

Measured tests show the same. In the 12 men above, the RCP had the same
V̇O₂ as the critical power, but appeared at 262 W in the ramp, against
226 W for the critical power ([Keir et
al. 2015](https://doi.org/10.1249/MSS.0000000000000613)). In 19 adults,
the work rate of the ramp at the RCP was 280 W, against 225 W at the
MLSS ([Caen et al. 2021](https://doi.org/10.1007/s00421-021-04620-9)).

#### What happens if you prescribe the ramp’s work rate

[`incremental_mrt()`](https://fmmattioni.github.io/whippr/dev/reference/incremental_mrt.md)
estimates the lag of the simulated ramp, and
[`incremental_work_rate()`](https://fmmattioni.github.io/whippr/dev/reference/incremental_work_rate.md)
turns each threshold into a constant work rate (explained below). Then
the same cyclist exercises for up to 12 minutes at the work rate of the
ramp and at the corrected work rate:

``` r

ramp_sim_test <- ramp_sim |>
  incremental_normalize(
    incremental_type = "ramp", baseline_length = 240, work_rate_magic = TRUE, baseline_intensity = 20,
    ramp_increase = 25
  )
mrt_sim <- incremental_mrt(ramp_sim_test, vo2_get = vo2_get_sim)
translated <- incremental_work_rate(
  ramp_sim_test, vo2 = c(GET = vo2_get_sim, RCP = vo2_rcp_sim), mrt = mrt_sim, vo2_get = vo2_get_sim,
  vo2_rcp = vo2_rcp_sim
)
as_table(translated)
```

| name | vo2  | domain   | ramp_work_rate | work_rate | method |
|------|------|----------|----------------|-----------|--------|
| GET  | 2052 | moderate | 164.4          | 150.8     | shift  |
| RCP  | 2975 | heavy    | 255.3          | 216.8     | gap    |

``` r


trials <- translated |>
  select(name, vo2, ramp = ramp_work_rate, corrected = work_rate) |>
  pivot_longer(c(ramp, corrected), names_to = "choice", values_to = "load") |>
  mutate(
    load = round(load),
    data = map(load, \(w) simulate_vo2(duration = c(180, 720), work_rate = c(20, w), seed = 2))
  ) |>
  unnest(data) |>
  mutate(minute = (t - 180) / 60)
```

The table reads `ramp_work_rate` from lines fitted to the noisy breaths
of the ramp, so it differs by a few watts from the figure above, which
used the V̇O₂ without noise: at the RCP, 255 W against 253 W.

![](thresholds-zones_files/figure-html/prescribe-1.png)![](thresholds-zones_files/figure-html/night-prescribe-1.png)

- **At the GET**, the ramp’s 164 W lies above the GET of this cyclist,
  in the heavy domain: V̇O₂ keeps rising and ends 197 mL/min above the
  threshold. The corrected 151 W levels off 14 mL/min from the
  threshold.
- **At the RCP**, the ramp’s 255 W lies in the severe domain: V̇O₂ climbs
  to V̇O_(2max), and the bout ends in exhaustion after 9.5 minutes. The
  corrected 217 W stays in the heavy domain: V̇O₂ rises slowly and ends
  18 mL/min from the threshold.

The simulation is kind to the correction in one way: the simulated
cyclist’s V̇O₂ rises by 14.2 mL/min per watt above the GET, the very
value the correction assumes (see below). Even so the result is not
exact. The lag was estimated at 33 s against a simulated 35 s, and the
corrected work rate of the RCP is 217 W, against the 215 W that gives
this V̇O₂ at a steady state. In measured tests the rise per watt also
differs between participants, so the correction is good on average, not
exact for each test. Near the critical power a few watts decide whether
V̇O₂ levels off: for this simulated cyclist, any work rate above 220 W
ends in exhaustion.

### How to translate

The translation has two parts.

**1. Estimate the lag.**
[`incremental_mrt()`](https://fmmattioni.github.io/whippr/dev/reference/incremental_mrt.md)
gives the mean response time of the ramp. Its default fits a flat
baseline and a straight rise up to the GET, and takes the lag where they
meet:

``` r

mrt <- incremental_mrt(ramp, vo2_get = 2000)
mrt |>
  select(method, mrt, mrt_work_rate, conf_low, conf_high) |>
  as_table()
```

| method | mrt  | mrt_work_rate | conf_low | conf_high |
|--------|------|---------------|----------|-----------|
| linear | 57.3 | 23.88         | 42.41    | 72.2      |

``` r

autoplot(mrt)
```

![](thresholds-zones_files/figure-html/mrt-fit-1.png)![](thresholds-zones_files/figure-html/night-mrt-fit-1.png)

The lag of this test is 57 s, or 24 W of the ramp, with a 95% confidence
interval of 42 to 72 s. The interval is wide: the lag from a single fit
is uncertain. The most reproducible method adds a 6-minute bout at a
moderate work rate before the ramp: in 12 men tested twice, the lag of a
participant varied by 15% between tests with it, against 56 and 58% with
the fits ([Iannetta et
al. 2019](https://doi.org/10.1249/MSS.0000000000001880)). The four
methods are compared in [ramp response time and constant work
rates](https://fmmattioni.github.io/whippr/dev/articles/ramp-mrt.md).

**2. Translate each threshold.**
[`incremental_work_rate()`](https://fmmattioni.github.io/whippr/dev/reference/incremental_work_rate.md)
takes the lag off the work rate of the ramp. Above the GET it also
corrects for the slow component:

``` r

work_rates <- incremental_work_rate(
  ramp, vo2 = c(GET = 2000, RCP = 2900), mrt = mrt, vo2_get = 2000, vo2_rcp = 2900
)
as_table(work_rates)
```

| name | vo2  | domain   | ramp_work_rate | work_rate | method |
|------|------|----------|----------------|-----------|--------|
| GET  | 2000 | moderate | 157            | 133.1     | shift  |
| RCP  | 2900 | heavy    | 237.6          | 194.9     | gap    |

The GET appeared at 157 W in the ramp, and becomes 133 W at a constant
work rate. The RCP appeared at 238 W, and becomes 195 W.

Above the GET there are two corrections:

- **gap** (the default; [Caen et
  al. 2020](https://doi.org/10.1249/MSS.0000000000002328)) assumes that,
  at constant work rates above the GET, V̇O₂ rises by 14.2 mL/min per
  watt (`heavy_gain`), the mean of the nine young men they measured.
  With that value for everyone, the corrected RCP was within 2 W (SD
  12 W) of the MLSS in 19 adults ([Caen et
  al. 2021](https://doi.org/10.1007/s00421-021-04620-9)).
- **step**, the step-ramp-step protocol ([Iannetta et
  al. 2020b](https://doi.org/10.1249/MSS.0000000000002343)), needs no
  assumed value. It measures the rise per watt of the participant, with
  two extra bouts in the same session (see the next section).

Taking off only the lag (`method = "shift"`) is not enough above the
GET: in nine men it gave work rates 17 W too high on average ([Caen et
al. 2020](https://doi.org/10.1249/MSS.0000000000002328)). Details and
the evidence for each method are in [ramp response time and constant
work
rates](https://fmmattioni.github.io/whippr/dev/articles/ramp-mrt.md).

### The step-ramp-step protocol, in short

The step-ramp-step protocol puts a constant bout on each side of the
ramp ([Iannetta et
al. 2020b](https://doi.org/10.1249/MSS.0000000000002343)):

1.  **A moderate step** before the ramp: 6 minutes at 100 W, below the
    GET. The ramp reaches the steady V̇O₂ of this step some watts later
    than 100 W. That difference is the lag.
2.  **The ramp** to exhaustion, which gives the V̇O₂ at the GET and at
    the RCP.
3.  **A heavy step** after 30 minutes of recovery: 12 minutes at about
    half of the peak work rate of the ramp, so that its V̇O₂ lies between
    the two thresholds.

The analysis then draws a straight line from the GET, at its corrected
work rate, through the V̇O₂ and work rate of the heavy step, and reads
the work rate of the RCP from that line. In 10 participants, all held
the work rate found in this way for 30 minutes with a steady V̇O₂. Give
the two steps to whippr like this:

``` r

mrt_step <- incremental_mrt(
  ramp,
  vo2_get = 2000,
  step_vo2 = 1600, # mean VO2 of the last 2 minutes of the moderate step
  step_work_rate = 100
)

incremental_work_rate(
  ramp,
  vo2 = c(GET = 2000, RCP = 2900),
  mrt = mrt_step,
  vo2_get = 2000,
  vo2_rcp = 2900,
  heavy_step_vo2 = 2700, # mean VO2 of the last 2 minutes of the heavy step
  heavy_step_work_rate = 180
)
```

The numbers of the two steps are made up here, because the example file
holds a ramp only. [The step-ramp-step
protocol](https://fmmattioni.github.io/whippr/dev/articles/ramp-mrt.html#the-step-ramp-step-protocol)
in the article on the ramp response time explains the protocol with a
chart of the whole session, and goes through the analysis step by step
on a simulated session.

### What about step tests?

In a test with stages, V̇O₂ also lags each rise in work rate, but each
stage gives it time to catch up. Below the GET it settles within about 3
minutes in healthy adults ([Burnley and Jones
2007](https://doi.org/10.1080/17461390701456148), Table I). In 1,031
stages of 6 minutes by 169 trained cyclists and runners, the V̇O₂ of the
third minute of a cycling stage differed from that of the sixth by less
than 2% ([Mougin et al. 2025](https://doi.org/10.1111/sms.70110)). So
below the GET, the end of a stage of 3 minutes or more already gives the
steady V̇O₂ of its work rate, and its work rate needs little or no
correction for the lag. No study has tested this against constant bouts,
though. Stages of 1 minute behave more like a ramp ([Keir et al.
2018](https://doi.org/10.1139/apnm-2017-0826)).

Above the GET, no usual stage is long enough. The slow component starts
after 1.5 to 3 minutes, and V̇O₂ settles only after 10 to 20 minutes
([Burnley and Jones 2007](https://doi.org/10.1080/17461390701456148)).
So the shorter the stages, the higher the work rate at which the upper
threshold appears. In 17 trained male cyclists, the work rate at every
lactate threshold they tested fell by 15 to 30 W from stages of 3
minutes to stages of 10 minutes, most of it by 7 minutes ([Jamnick et
al. 2018](https://doi.org/10.1371/journal.pone.0199794)). How far the
upper threshold of a step test lies from the maximal lactate steady
state (MLSS) depends on the stage length and on the method:

- **1-minute stages:** the RCP appeared about 50 W above the MLSS, as in
  a ramp: 304 against 255 W in 14 trained cyclists ([Pallarés et
  al. 2016](https://doi.org/10.1371/journal.pone.0163389)), and 315
  against 264 W in 17 ([Jamnick et
  al. 2018](https://doi.org/10.1371/journal.pone.0199794)).
- **3-minute stages:** the second lactate threshold lay from 22 W below
  to 42 W above the MLSS, depending on the method ([Caen et
  al. 2021](https://doi.org/10.1007/s00421-021-04620-9); [Jamnick et al.
  2018](https://doi.org/10.1371/journal.pone.0199794)).
- **4- to 10-minute stages:** some methods matched the MLSS within a few
  watts on average, but each only at the stage length it was tested on,
  and a single participant could still be about 10 W off ([Jamnick et
  al. 2018](https://doi.org/10.1371/journal.pone.0199794)).

No correction like the one for ramps has been published for step tests,
and
[`incremental_mrt()`](https://fmmattioni.github.io/whippr/dev/reference/incremental_mrt.md)
takes ramps only. In practice:

- From stages of 3 minutes or more, use the work rate at the GET with
  little or no correction.
- For the upper threshold, use a method tested for your stage length,
  and check the work rate with a 30-minute constant bout.
- Stages of 1 minute or less behave like a ramp. The ramp corrections
  fit them better, although nobody has tested them on step tests.

These are single studies of 14 to 169 trained participants, mostly men
and mostly cyclists. Older participants and patients, whose V̇O₂ responds
more slowly, may need longer stages.

## 4. Build the training zones

[`incremental_zones()`](https://fmmattioni.github.io/whippr/dev/reference/incremental_zones.md)
does the translation of both thresholds and builds the zones. With three
zones, each zone is a domain:

``` r

zones <- incremental_zones(ramp, vo2_get = 2000, vo2_rcp = 2900, mrt = mrt)

zones |>
  select(zone, domain, work_rate_from, work_rate_to, vo2_from, vo2_to, vo2max_from, vo2max_to) |>
  as_table()
```

[TABLE]

Each row is a zone, with its boundaries:

- `work_rate_from` and `work_rate_to`: the **constant** work rates,
  in W. The first zone has no lower boundary and the last no upper
  boundary.
- `vo2_from` and `vo2_to`: the V̇O₂ at the boundaries, which are the
  thresholds, and `vo2max_from` and `vo2max_to`: the same in percent of
  the highest V̇O₂ of the test.
- `heart_rate_from` and `heart_rate_to` (shown further down): the heart
  rate at the boundaries. Read the caveats below before you use them.

Remember that each boundary is an estimate of a narrow transition: a
session planned for the top of zone 2 may turn out to be in zone 3 on
the day.

[`autoplot()`](https://ggplot2.tidyverse.org/reference/autoplot.html)
draws the zones along the work rate:

``` r

autoplot(zones)
```

![](thresholds-zones_files/figure-html/zones-3-1.png)![](thresholds-zones_files/figure-html/night-zones-3-1.png)

### Five zones

If you prefer five zones, use `model = 5`: the moderate domain is split
into zones 1 and 2, the heavy domain is zone 3, and the severe domain is
split into zones 4 and 5:

``` r

zones_5 <- incremental_zones(ramp, vo2_get = 2000, vo2_rcp = 2900, mrt = mrt, model = 5)

zones_5 |>
  select(zone, domain, work_rate_from, work_rate_to, heart_rate_from, heart_rate_to) |>
  as_table()
```

[TABLE]

``` r


autoplot(zones_5)
```

![](thresholds-zones_files/figure-html/zones-5-1.png)![](thresholds-zones_files/figure-html/night-zones-5-1.png)

Only the boundaries at the GET and the RCP are physiological. The other
two are a convention: no accepted marker splits the moderate domain
([Bishop et al. 2025](https://doi.org/10.1249/MSS.0000000000003795)),
and the split of the severe domain is a convention too. Zone 2 starts at
75% of the work rate of the GET, and zone 5 halfway between the work
rate of the RCP and the peak work rate of the ramp (see
[`incremental_zones()`](https://fmmattioni.github.io/whippr/dev/reference/incremental_zones.md)).
In the severe domain V̇O₂ does not level off, so the boundary between
zones 4 and 5 has no V̇O₂ and no heart rate.

### Heart rate zones: three caveats

Heart rate is easy to measure in training, so zones are often given in
beats per minute. The heart rates of the three zones are in the same
result:

``` r

zones |>
  select(zone, domain, heart_rate_from, heart_rate_to) |>
  as_table()
```

[TABLE]

Three things limit them.

**1. Which heart rate?** whippr gives the heart rate of the ramp at the
moment V̇O₂ reached the threshold, not the heart rate of the ramp at the
corrected work rate. In 19 adults, the heart rate of the ramp at the RCP
was within 2 beats/min (SD 5) of the heart rate at the end of 30 minutes
at the MLSS, while the heart rate of the ramp at the corrected work rate
was 13 to 15 beats/min lower ([Caen et
al. 2021](https://doi.org/10.1007/s00421-021-04620-9)). No study has
checked this at the GET.

**2. Heart rate drifts up.** During constant exercise, heart rate keeps
rising, more than V̇O₂ does. In 100 adults at the MLSS, it rose from 160
to 167 beats/min between minutes 10 and 30 ([Iannetta et
al. 2020a](https://doi.org/10.1249/MSS.0000000000002147)). In 17 men,
heart rate had a slow rise even in the moderate domain, where V̇O₂ had
none ([Zuccarelli et
al. 2018](https://doi.org/10.1249/MSS.0000000000001612)). The rise grows
with intensity ([Teso et
al. 2025](https://doi.org/10.3390/sports13020045)).

**3. A fixed heart rate means a falling work rate.** When the men of
Zuccarelli et al. held their heart rate constant just above the GET,
their work rate had to fall by about 14% over the bout. A heart rate
zone therefore matches the work rate zone in the first part of a
session; later, the same heart rate means less work.

Use the work rates to prescribe, and the heart rate to check the first
minutes of a session.

## In short

|  | What to do | What the studies found | Evidence |
|----|----|----|----|
| Domains | Set zones from the thresholds of each participant, not from a percentage of V̇O_(2max). | The lactate threshold fell at 45 to 74% of V̇O_(2max), the MLSS at 69 to 96%. | Single study, n = 100 ([Iannetta et al. 2020a](https://doi.org/10.1249/MSS.0000000000002147)) |
| Boundaries | Read a threshold as an estimate of a narrow transition, not as a sharp line. | It is not known whether the heavy to severe passage is crisp; estimates within about 100 mL/min count as the same. | Reviews ([Poole et al. 2016](https://doi.org/10.1249/MSS.0000000000000939); [Keir et al. 2022](https://doi.org/10.1007/s40279-021-01581-z)) |
| RCP | Use it as the ramp’s marker of the heavy to severe boundary, knowing that this is debated. | Its V̇O₂ matched that of the critical power and the MLSS. | Single study, n = 12 ([Keir et al. 2015](https://doi.org/10.1249/MSS.0000000000000613)); reviews ([Keir et al. 2022](https://doi.org/10.1007/s40279-021-01581-z); [Jamnick et al. 2020](https://doi.org/10.1007/s40279-020-01322-8)) |
| Finding thresholds | Plot against V̇O₂, leave out the baseline and first minute, confirm each threshold in several panels. |  | Expert review ([Keir et al. 2022](https://doi.org/10.1007/s40279-021-01581-z)) |
| Pseudo-threshold | Check RER first; ignore the data up to an early turn in RER. |  | Expert review ([Keir et al. 2022](https://doi.org/10.1007/s40279-021-01581-z)) |
| Wasserman plot | Use it as a clinical overview, not to find the RCP. | It finds the GET from three panels and leaves out the RCP. | Expert review ([Glaab and Taube 2022](https://doi.org/10.1186/s12931-021-01895-6)) |
| Work rates | Never prescribe the work rate of the ramp; take off the lag, and correct above the GET. | At the same V̇O₂, the ramp gave 262 W against 226 W at the critical power, and 280 W against 225 W at the MLSS. | Single studies, n = 12 ([Keir et al. 2015](https://doi.org/10.1249/MSS.0000000000000613)) and n = 19 ([Caen et al. 2021](https://doi.org/10.1007/s00421-021-04620-9)); simulation |
| Correction above the GET | Use the step-ramp-step protocol, or the gap correction. | The work rate from step-ramp-step was held for 30 minutes; the gap-corrected RCP was within 2 W (SD 12 W) of the MLSS. | Single studies, n = 10 ([Iannetta et al. 2020b](https://doi.org/10.1249/MSS.0000000000002343)) and n = 19 ([Caen et al. 2021](https://doi.org/10.1007/s00421-021-04620-9)) |
| Heart rate zones | Take the heart rate at the moment of the threshold; expect it to drift up during a session. | Within 2 beats/min of the MLSS at the RCP; +7 beats/min from minute 10 to 30. | Single studies, n = 19 ([Caen et al. 2021](https://doi.org/10.1007/s00421-021-04620-9)) and n = 100 ([Iannetta et al. 2020a](https://doi.org/10.1249/MSS.0000000000002147)) |

## References

Bishop DJ, Beck B, Biddle SJH, DeNay KL, Ferri A, Gibala MJ, et
al. Physical activity and exercise intensity terminology: a joint
American College of Sports Medicine (ACSM) expert statement and Exercise
and Sport Science Australia (ESSA) consensus statement. Med Sci Sports
Exerc. 2025;57(11):2599-2613.
[doi:10.1249/MSS.0000000000003795](https://doi.org/10.1249/MSS.0000000000003795)

Burnley M, Jones AM. Oxygen uptake kinetics as a determinant of sports
performance. Eur J Sport Sci. 2007;7(2):63-79.
[doi:10.1080/17461390701456148](https://doi.org/10.1080/17461390701456148)

Caen K, Boone J, Bourgois JG, Colosio AL, Pogliaghi S. Translating ramp
VO2 into constant power output: a novel strategy that minds the gap. Med
Sci Sports Exerc. 2020;52(9):2020-2028.
[doi:10.1249/MSS.0000000000002328](https://doi.org/10.1249/MSS.0000000000002328)

Caen K, Pogliaghi S, Lievens M, Vermeire K, Bourgois JG, Boone J. Ramp
vs. step tests: valid alternatives to determine the maximal lactate
steady-state intensity? Eur J Appl Physiol. 2021;121(7):1899-1907.
[doi:10.1007/s00421-021-04620-9](https://doi.org/10.1007/s00421-021-04620-9)

Glaab T, Taube C. Practical guide to cardiopulmonary exercise testing in
adults. Respir Res. 2022;23(1):9.
[doi:10.1186/s12931-021-01895-6](https://doi.org/10.1186/s12931-021-01895-6)

Iannetta D, Inglis EC, Mattu AT, Fontana FY, Pogliaghi S, Keir DA, et
al. A critical evaluation of current methods for exercise prescription
in women and men. Med Sci Sports Exerc. 2020a;52(2):466-473.
[doi:10.1249/MSS.0000000000002147](https://doi.org/10.1249/MSS.0000000000002147)

Iannetta D, Inglis EC, Pogliaghi S, Murias JM, Keir DA. A
“step-ramp-step” protocol to identify the maximal metabolic steady
state. Med Sci Sports Exerc. 2020b;52(9):2011-2019.
[doi:10.1249/MSS.0000000000002343](https://doi.org/10.1249/MSS.0000000000002343)

Iannetta D, Murias JM, Keir DA. A simple method to quantify the VO2 mean
response time of ramp-incremental exercise. Med Sci Sports Exerc.
2019;51(5):1080-1086.
[doi:10.1249/MSS.0000000000001880](https://doi.org/10.1249/MSS.0000000000001880)

Jamnick NA, Botella J, Pyne DB, Bishop DJ. Manipulating graded exercise
test variables affects the validity of the lactate threshold and
VO2peak. PLoS One. 2018;13(7):e0199794.
[doi:10.1371/journal.pone.0199794](https://doi.org/10.1371/journal.pone.0199794)

Jamnick NA, Pettitt RW, Granata C, Pyne DB, Bishop DJ. An examination
and critique of current methods to determine exercise intensity. Sports
Med. 2020;50(10):1729-1756.
[doi:10.1007/s40279-020-01322-8](https://doi.org/10.1007/s40279-020-01322-8)

Keir DA, Fontana FY, Robertson TC, Murias JM, Paterson DH, Kowalchuk JM,
et al. Exercise intensity thresholds: identifying the boundaries of
sustainable performance. Med Sci Sports Exerc. 2015;47(9):1932-1940.
[doi:10.1249/MSS.0000000000000613](https://doi.org/10.1249/MSS.0000000000000613)

Keir DA, Iannetta D, Mattioni Maturana F, Kowalchuk JM, Murias JM.
Identification of non-invasive exercise thresholds: methods, strategies,
and an online app. Sports Med. 2022;52(2):237-255.
[doi:10.1007/s40279-021-01581-z](https://doi.org/10.1007/s40279-021-01581-z)

Keir DA, Paterson DH, Kowalchuk JM, Murias JM. Using ramp-incremental
VO2 responses for constant-intensity exercise selection. Appl Physiol
Nutr Metab. 2018;43(9):882-892.
[doi:10.1139/apnm-2017-0826](https://doi.org/10.1139/apnm-2017-0826)

Mougin L, Bailey SJ, Burnley M, Pearce R, Mears SA, Zanini M. Factors
affecting VO2 and fat oxidation responses during step incremental
exercise. Scand J Med Sci Sports. 2025;35(8):e70110.
[doi:10.1111/sms.70110](https://doi.org/10.1111/sms.70110)

Pallarés JG, Morán-Navarro R, Ortega JF, Fernández-Elías VE,
Mora-Rodriguez R. Validity and reliability of ventilatory and blood
lactate thresholds in well-trained cyclists. PLoS One.
2016;11(9):e0163389.
[doi:10.1371/journal.pone.0163389](https://doi.org/10.1371/journal.pone.0163389)

Poole DC, Burnley M, Vanhatalo A, Rossiter HB, Jones AM. Critical power:
an important fatigue threshold in exercise physiology. Med Sci Sports
Exerc. 2016;48(11):2320-2334.
[doi:10.1249/MSS.0000000000000939](https://doi.org/10.1249/MSS.0000000000000939)

Poole DC, Ward SA, Gardner GW, Whipp BJ. Metabolic and respiratory
profile of the upper limit for prolonged exercise in man. Ergonomics.
1988;31(9):1265-1279.
[doi:10.1080/00140138808966766](https://doi.org/10.1080/00140138808966766)

Robergs RA, Dwyer D, Astorino T. Recommendations for improved data
processing from expired gas analysis indirect calorimetry. Sports Med.
2010;40(2):95-111.
[doi:10.2165/11319670-000000000-00000](https://doi.org/10.2165/11319670-000000000-00000)

Teso M, Colosio AL, Loi M, Boone J, Pogliaghi S. Predicting heart rate
slow component dynamics: a model across exercise intensities, age, and
sex. Sports. 2025;13(2):45.
[doi:10.3390/sports13020045](https://doi.org/10.3390/sports13020045)

Zuccarelli L, Porcelli S, Rasica L, Marzorati M, Grassi B. Comparison
between slow components of HR and VO2 kinetics: functional significance.
Med Sci Sports Exerc. 2018;50(8):1649-1657.
[doi:10.1249/MSS.0000000000001612](https://doi.org/10.1249/MSS.0000000000001612)
