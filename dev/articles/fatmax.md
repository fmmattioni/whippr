# Fat and carbohydrate use, and Fatmax

During exercise the muscles burn a mix of two fuels: fat and
carbohydrate. At an easy pace much of the energy comes from fat; the
harder the work, the more comes from carbohydrate, and the longer it
lasts, the more comes from fat. The gases breathed in and out tell us
the mix, minute by minute, without a needle. This article shows:

- how whippr turns V̇O₂ and V̇CO₂ into grams of fat and carbohydrate per
  minute, and where those numbers stop being valid;
- what else moves the mix, and what that means for a test;
- how it finds **Fatmax**, the intensity at which fat is burnt fastest,
  from a step test;
- how it finds the **crossover point**, the intensity from which
  carbohydrate gives most of the energy;
- how it adds up the grams and the kilocalories of a whole bout.

The code uses these packages. The colours of the figures come from
[`whippr_colours()`](https://fmmattioni.github.io/whippr/dev/reference/whippr_colours.md),
so that the figures match the plots of whippr:

``` r

library(whippr)
library(dplyr)
library(tidyr)
library(purrr)
library(ggplot2)
library(gt)

colours <- whippr_colours()
```

## Why the gases tell the fuel

Burning a fuel uses oxygen (O₂) and makes carbon dioxide (CO₂). The two
fuels differ in how much CO₂ they make for the O₂ they use. Burning 1 g
of glucose uses 0.75 L of O₂ and makes 0.74 L of CO₂: about one litre of
CO₂ for each litre of O₂. Burning 1 g of fat uses 2.01 L of O₂ and makes
only 1.41 L of CO₂: 0.7 litres for each litre of O₂ ([Jeukendrup and
Wallis 2005](https://doi.org/10.1055/s-2004-830512), Table 4).

The ratio of the two gases at the mouth is the **respiratory exchange
ratio** (RER): V̇CO₂ divided by V̇O₂. Working out the fuels and the energy
from the gases, instead of measuring heat, is called **indirect
calorimetry**.

The equations of this article read the RER as a mix of the two fuels. At
an RER of 0.70 they put all the energy down to fat, at an RER of 1.00
all of it to carbohydrate, and in between a share to each. This is
bookkeeping for the whole body, and three things should be kept in mind:

- **The body never burns one fuel alone.** Both fuels are burnt at every
  intensity, and only their balance shifts ([Brooks and Mercier
  1994](https://doi.org/10.1152/jappl.1994.76.6.2253)). An RER of 0.85
  says that the whole body, on balance, exchanges the two gases as an
  even mix of fat and carbohydrate would. An RER of 0.7 does not say
  that no carbohydrate is burnt anywhere in the body.
- **Protein is left out.** A little protein is always burnt too. Its
  ratio (0.81) lies between those of fat and carbohydrate, so the RER
  would change little even if protein gave 5 to 10% of the energy, and
  during exercise it is usually taken as negligible ([Jeukendrup and
  Wallis 2005](https://doi.org/10.1055/s-2004-830512)). When protein is
  eaten before or during exercise this is less safe: making glucose from
  protein may lower the RER whatever the fat oxidation ([Rothschild et
  al. 2022](https://doi.org/10.1007/s40279-022-01727-7)).
- **The mouth is not the muscle.** The ratio of the gases in the tissues
  is the **respiratory quotient** (RQ). The RER at the mouth equals it
  only in a steady state, when the CO₂ breathed out is the CO₂ made by
  burning fuel: V̇CO₂ reflects the tissues only “in the presence of a
  stable bicarbonate pool” ([Jeukendrup and Wallis
  2005](https://doi.org/10.1055/s-2004-830512)). The sections below show
  when that fails. At low intensities the RER also tends to sit below
  the RQ of the working muscles: other tissues, which burn more fat,
  then give a larger share of the gases ([Rothschild et
  al. 2022](https://doi.org/10.1007/s40279-022-01727-7)).

![](fatmax_files/figure-html/rer-share-1.png)![](fatmax_files/figure-html/night-rer-share-1.png)

As the RER rises from 0.7 to 1, the share of the energy put down to fat
falls from all of it to none. Two points on this line come back later in
the article: carbohydrate gives half of the energy at an RER of 0.85,
and 70% of it at an RER of 0.91.

**Is the line straight?** Almost, but not exactly. With the default
equations, the share of the energy from fat is

\text{share from fat (\\)} = 100 \times \frac{16.526 - 16.585 \times
RER}{4.471 + 0.550 \times RER}

The top of the fraction is the energy from fat for each litre of oxygen,
and it falls along a straight line. The bottom is the energy from both
fuels for each litre of oxygen, and it grows a little with the RER: a
litre of oxygen gives 4.86 kcal when it burns fat and 5.02 kcal when it
burns carbohydrate, 3.3% more (4.85 and 5.02 kcal in Table 2 of
[Jeukendrup and Wallis 2005](https://doi.org/10.1055/s-2004-830512)).
Because the bottom changes so little, the line bends very little: it is
never more than 0.8 percentage points below a ruler laid between its two
ends, which is too little to see in the figure.

## From gas exchange to grams

From V̇O₂ and V̇CO₂, two equations give the grams of fat and of
carbohydrate burnt each minute.
[`substrate_oxidation()`](https://fmmattioni.github.io/whippr/dev/reference/substrate_oxidation.md)
adds them to the data, with the RER and the **energy expenditure** (the
energy the body spends, in kcal/min).

Three sets of equations are available. They differ in the carbohydrate
they assume is burnt. Frayn
([1983](https://doi.org/10.1152/jappl.1983.55.2.628)) and Péronnet and
Massicotte (1991) count all of it as glucose, as most equations made for
rest do. During exercise most of the carbohydrate comes from **muscle
glycogen** (the carbohydrate stored in the muscle), so Jeukendrup and
Wallis ([2005](https://doi.org/10.1055/s-2004-830512)) derived equations
for exercise: 80% glycogen and 20% glucose at 50 to 75% of V̇O_(2max)
(`intensity = "moderate"`), and half of each at 40 to 50%
(`intensity = "low"`). These are the default. A meta-analysis of 42
studies also recommends them for exercise ([Hogan et
al. 2026](https://doi.org/10.1249/mss.0000000000004027)). The equations
of Péronnet and Massicotte are taken from the table of Jeukendrup and
Wallis.

With a V̇O₂ of 2.5 L/min and a V̇CO₂ of 2.25 L/min (the worked example of
Jeukendrup and Wallis), the four options give:

``` r

example <- tibble(VO2 = 2.5, VCO2 = 2.25)

equations <- bind_rows(
  "jeukendrup, moderate" = substrate_oxidation(example),
  "jeukendrup, low" = substrate_oxidation(example, intensity = "low"),
  "frayn" = substrate_oxidation(example, equation = "frayn"),
  "peronnet" = substrate_oxidation(example, equation = "peronnet"),
  .id = "equation"
) |>
  select(equation, rer, fat_oxidation, carbohydrate_oxidation, energy_expenditure)

equations |>
  gt() |>
  fmt_number(decimals = 2) |>
  cols_label(
    equation = "Equation", rer = "RER", fat_oxidation = "Fat (g/min)",
    carbohydrate_oxidation = "Carbohydrate (g/min)", energy_expenditure = "Energy (kcal/min)"
  ) |>
  gt_whippr()
```

| Equation             | RER  | Fat (g/min) | Carbohydrate (g/min) | Energy (kcal/min) |
|----------------------|------|-------------|----------------------|-------------------|
| jeukendrup, moderate | 0.90 | 0.41        | 2.07                 | 12.41             |
| jeukendrup, low      | 0.90 | 0.41        | 2.12                 | 12.38             |
| frayn                | 0.90 | 0.42        | 2.21                 | 12.35             |
| peronnet             | 0.90 | 0.41        | 2.25                 | 12.71             |

Fat oxidation hardly changes, by 2% from the lowest to the highest;
carbohydrate oxidation changes by 9%. Protein is left out, as is usual
during exercise. If you measured the nitrogen in the urine, give it in
g/day with `urinary_nitrogen`.

## When the numbers stop being valid

The equations take all the CO₂ breathed out to come from burning fuel.
Above the lactate threshold, lactate and hydrogen ions build up in the
muscle and the blood, and bicarbonate buffers most of the hydrogen ions
([Keir et al. 2022](https://doi.org/10.1007/s40279-021-01581-z)). That
buffering releases extra CO₂, which is breathed out too. Fat oxidation
then looks lower, and carbohydrate oxidation higher, than they are: from
about 75% of V̇O_(2max), indirect calorimetry “may not result in accurate
calculations” ([Jeukendrup and Wallis
2005](https://doi.org/10.1055/s-2004-830512)). When V̇CO₂ passes V̇O₂ (an
RER above 1), the fat equation gives a negative number, and the
carbohydrate equation would count the extra CO₂ as carbohydrate burnt.
whippr reads such an RER as carbohydrate alone: fat oxidation is zero,
as is commonly done ([Robles-Gonzalez et
al. 2021](https://doi.org/10.3390/nu13124308)), and carbohydrate
oxidation is what the V̇O₂ can burn. An RER below that of fat alone is
read as fat alone in the same way.

Here is the example ramp test of whippr, averaged in 30-second bins:

``` r

ramp <- read_data(system.file("ramp_cosmed.xlsx", package = "whippr")) |>
  interpolate() |>
  perform_average(type = "bin", bins = 30) |>
  substrate_oxidation()
```

The shaded part is where the RER is above 1: there the fat line is zero
by rule, not by measurement, and the carbohydrate line follows V̇O₂.

``` r

rates <- ramp |>
  select(t, carbohydrate = carbohydrate_oxidation, fat = fat_oxidation) |>
  pivot_longer(-t, names_to = "fuel", values_to = "rate")
## the first bin with an RER above 1
above_one <- ramp |>
  filter(rer > 1) |>
  summarise(t = min(t)) |>
  pull(t)

ggplot(rates, aes(t, rate, colour = fuel)) +
  annotate("rect", xmin = above_one, xmax = Inf, ymin = -Inf, ymax = Inf, fill = colours[["faint"]], alpha = 0.3) +
  annotate(
    "text", x = above_one, y = max(rates$rate), label = "RER above 1:\nfat set to zero", hjust = 1.05, vjust = 1,
    size = 3.2, colour = colours[["muted"]], lineheight = 1
  ) +
  geom_line(linewidth = 0.8) +
  geom_point(size = 1.4) +
  geom_text(data = filter(rates, t == max(t)), aes(label = fuel), hjust = 0, nudge_x = 30, size = 3.5) +
  scale_colour_manual(values = c(carbohydrate = colours[["curve"]], fat = colours[["second"]]), guide = "none") +
  scale_x_continuous(expand = expansion(mult = c(0.02, 0.2))) +
  labs(
    title = "Fat and carbohydrate oxidation in a ramp test",
    subtitle = "30-s bins; 4 minutes at 20 W, then 25 W/min",
    x = "Time (s)", y = "Oxidation (g/min)"
  ) +
  theme_whippr()
```

![](fatmax_files/figure-html/ramp-oxidation-1.png)![](fatmax_files/figure-html/night-ramp-oxidation-1.png)

In this test the RER is above 1 from 585.5 s on, so fat oxidation is
zero from there. A ramp gives little time at each intensity, and this
one was not done after a fast: it is not the test for Fatmax.

## What moves the RER

Intensity is not the only thing that moves the RER. A pooled analysis of
434 studies of continuous cycling found that the RER falls with the
duration of exercise, the fat in the daily diet, age, V̇O_(2max) and the
share of slow (type I) muscle fibres. It rises with the carbohydrate in
the daily diet, the intensity, male sex, and carbohydrate eaten before
or during exercise. In the models, sex and duration had the largest
effects, and duration a larger one than intensity ([Rothschild et
al. 2022](https://doi.org/10.1007/s40279-022-01727-7)).

Near an RER of 0.85, a change of 0.01 moves about 3.4 percentage points
of the energy from fat to carbohydrate. In the models, eating 1 instead
of 2.5 g of fat per kg of body mass a day gave an RER about 0.03 higher
(about 10 points): with 1 g/kg, 3 hours of cycling were needed to reach
the RER that 2.5 g/kg gave after 1 hour. Taking 90 instead of 45 g of
carbohydrate per hour during exercise gave an RER only about 0.01
higher.

Even so, all the factors together explained at most 59% of the variation
in the RER. The factors that are easy to change (duration, intensity,
and food before and during exercise) explained 36% in men and 29% in
women. The models are built on group means, mostly of young men (mean
age 26.5 years, 21% women), so they show what moves the RER, not what
the RER of one athlete will be. For a Fatmax test, this means that the
factors that can be controlled should be the same in every test.

## The Fatmax test

**Fatmax** is the intensity at which fat oxidation is highest; the rate
there is the **maximal fat oxidation** (MFO). The test of Achten et
al. ([2002](https://doi.org/10.1097/00005768-200201000-00015)) is a
**step test** (the work rate rises in steps, and each step is held for a
few minutes) done after an overnight fast. The steps are long until the
RER reaches 1; shorter steps then follow, to exhaustion. In seven
participants, steps of 3 minutes gave the same Fatmax as steps of 5
minutes. These were moderately trained cyclists; sedentary participants
may need steps of 6 minutes to reach a steady state ([Maunder et
al. 2018](https://doi.org/10.3389/fphys.2018.00599)). In 73 trained
cyclists with steps of 6 minutes, fat oxidation over minute 2.5 to 3 did
not differ from the last 30 s of the step ([Mougin et
al. 2025](https://doi.org/10.1111/sms.70110)). Above an RER of 1 fat
oxidation is taken as zero, so
[`fatmax()`](https://fmmattioni.github.io/whippr/dev/reference/fatmax.md)
leaves those steps out of the fit. Achten et al. also defined:

- the **Fatmax zone**: the intensities at which fat oxidation is within
  10% of the maximum;
- **Fatmin**: the intensity at which fat oxidation reaches zero (an RER
  of 1).

The test is done fasted because food moves the RER. In 17 trained male
cyclists, 1 g/kg of carbohydrate eaten 30 minutes before lowered fat
oxidation at and below the first ventilatory threshold, compared with a
fasted ride, but not above it ([Rothschild et
al. 2021](https://doi.org/10.3390/nu13041291)). After a
carbohydrate-rich meal, up to 6 hours may be needed before substrate
oxidation is back at its fasted level ([Rothschild et
al. 2020](https://doi.org/10.3390/nu12113473)). The diet of the days
before matters too: 5 to 6 days of a high-fat diet still change the RER
after a day of carbohydrate ([Rothschild et
al. 2022](https://doi.org/10.1007/s40279-022-01727-7)). For every test
of the same athlete, keep the same:

- **fast**: an overnight fast of 10 to 12 hours ([Hogan et
  al. 2026](https://doi.org/10.1249/mss.0000000000004027));
- **exercise before**: the same training the day before, and no exercise
  before the test on the day. After 2 hours of cycling, fat oxidation in
  the first steps of a new test was higher ([Stevenson et
  al. 2022](https://doi.org/10.1007/s00421-022-05036-9));
- **diet**: the same meals in the 48 hours before ([Hogan et
  al. 2026](https://doi.org/10.1249/mss.0000000000004027)), written down
  in grams of fat and carbohydrate per kg of body mass, so that tests
  and studies can be compared ([Rothschild et
  al. 2022](https://doi.org/10.1007/s40279-022-01727-7));
- **lab**: a temperate lab at the same temperature. Heat raises
  carbohydrate and lowers fat oxidation at the same work rate ([Maunder
  et al. 2018](https://doi.org/10.3389/fphys.2018.00599));
- **menstrual cycle**: for women, note the phase of the cycle and any
  hormonal contraception. Both can change substrate use ([Rothschild et
  al. 2020](https://doi.org/10.3390/nu12113473)), but the findings on
  the phase are mixed ([Rothschild et
  al. 2022](https://doi.org/10.1007/s40279-022-01727-7)), and in 2018
  its effect on MFO and Fatmax had not been studied ([Maunder et
  al. 2018](https://doi.org/10.3389/fphys.2018.00599)).

The example step test of whippr was not done that way:

``` r

step <- read_data(system.file("step_cortex.xlsx", package = "whippr")) |>
  incremental_normalize(
    incremental_type = "step",
    baseline_length = 120,
    work_rate_magic = TRUE,
    baseline_intensity = 0,
    step_start = 50,
    step_increase = 25,
    step_length = 180
  )
step_fat <- fatmax(step, vo2_column = "V'O2 (STPD)", vco2_column = "V'CO2", verbose = FALSE)
steps <- attr(step_fat, "steps")
steps |> select(step, work_rate, vo2, rer, fat_oxidation)
#> # A tibble: 9 × 5
#>    step work_rate   vo2   rer fat_oxidation
#>   <dbl>     <dbl> <dbl> <dbl>         <dbl>
#> 1     1        50  1.13 0.997        0     
#> 2     2        75  1.30 0.997        0     
#> 3     3       100  1.56 0.869        0.339 
#> 4     4       125  1.78 0.989        0.0223
#> 5     5       150  2.03 1.00         0     
#> 6     6       175  2.26 1.03         0     
#> 7     7       200  2.50 1.07         0     
#> 8     8       225  2.61 1.11         0     
#> 9     9       250  2.87 1.17         0
```

The RER is close to 1 from the first step (1.00), and fat oxidation is
zero in 7 of the 9 steps.
[`fatmax()`](https://fmmattioni.github.io/whippr/dev/reference/fatmax.md)
still returns numbers, but they describe noise. Look at the steps before
you trust the answer.

## Fatmax in a simulated test

To show what
[`fatmax()`](https://fmmattioni.github.io/whippr/dev/reference/fatmax.md)
does, here is a fasted step test built from a curve that we choose. Its
V̇O₂ comes from the simulator of whippr,
[`simulate_vo2()`](https://fmmattioni.github.io/whippr/dev/reference/simulate_vo2.md)
(see [the
simulator](https://fmmattioni.github.io/whippr/dev/articles/simulator.md)):
2 minutes of pedalling at 0 W, then nine 3-minute steps from 50 W, 25 W
higher each time. The simulator gives V̇O₂ only, so V̇CO₂ is added by
hand: at each breath it is the V̇CO₂ that, with the default equation,
gives the fat oxidation we chose for this athlete, plus its own noise
from breath to breath. The chosen fat oxidation is highest, 0.5 g/min,
at a V̇O₂ of 1400 mL/min, and reaches zero at 2800 mL/min. The data are
built from this curve, so what the analysis finds can be compared with
it.

``` r

## the fat oxidation chosen for this athlete (g/min) at a VO2 in mL/min:
## highest, 0.5 g/min, at 1400 mL/min, and zero from 2800 mL/min
true_fat <- function(vo2) pmax(0.5 * vo2 * (2800 - vo2) / 1400^2, 0)

simulate_step_test <- function() {
  ## VO2: 2 minutes at 0 W, then nine 3-minute steps from 50 to 250 W
  simulate_vo2(duration = c(120, rep(180, 9)), work_rate = c(0, seq(50, 250, by = 25))) |>
    mutate(
      ## the default fat equation, fat = 1.695 VO2 - 1.701 VCO2 (g/min, gases in L/min), solved for VCO2 in mL/min
      VCO2_noise_free = (1.695 * VO2_noise_free - 1000 * true_fat(VO2_noise_free)) / 1.701,
      ## above 2800 mL/min, CO2 from buffering lifts the RER above 1
      VCO2_noise_free = VCO2_noise_free * (1 + 0.15 * pmax(VO2_noise_free - 2800, 0) / 1000),
      ## noise from breath to breath, as large as that of VO2 in the simulator (70 mL/min)
      VCO2 = round(VCO2_noise_free + rnorm(n(), 0, 70)),
      ## heart rate rises in a straight line with VO2
      HR = round(55 + 0.038 * VO2_noise_free)
    ) |>
    incremental_normalize(
      incremental_type = "step", baseline_length = 120, work_rate_magic = TRUE, baseline_intensity = 0,
      step_start = 50, step_increase = 25, step_length = 180
    )
}

set.seed(2)
fasted <- simulate_step_test()
result <- fatmax(fasted, vo2max = 3500)
result
#> # A tibble: 6 × 6
#>   marker               vo2 percent_vo2max work_rate heart_rate fat_oxidation
#> * <chr>              <dbl>          <dbl>     <dbl>      <dbl>         <dbl>
#> 1 Fatmax             1379.           39.4      80.6       106.         0.522
#> 2 Fatmax zone, lower 1017.           29.1      50          95          0.486
#> 3 Fatmax zone, upper 1817.           51.9     126.        124.         0.470
#> 4 Fatmax (measured)  1585.           45.3     100         114          0.553
#> 5 Fatmin             2876.           82.2     215.        164.         0    
#> 6 Crossover          1758.           50.2     120.        121.         0.441
autoplot(result)
```

![](fatmax_files/figure-html/simulate-1.png)![](fatmax_files/figure-html/night-simulate-1.png)

How it works:

- V̇O₂ and V̇CO₂ are averaged over the last minute of each completed step
  (`average_last`), and the rates of each step are calculated from them.
  Steps with an RER above 1 are left out.
- A third-order polynomial through zero (a smooth curve with one hump)
  is fitted to fat oxidation against V̇O₂. Its highest point within the
  steps gives **Fatmax** and the MFO ([Chenevière et
  al. 2009](https://doi.org/10.1249/MSS.0b013e31819e2f91); [Croci et
  al. 2014](https://doi.org/10.1371/journal.pone.0097930)).
- The **Fatmax zone** is where the fitted curve is within 10% of the MFO
  (`zone`), and **Fatmin** where fat oxidation reaches zero ([Achten et
  al. 2002](https://doi.org/10.1097/00005768-200201000-00015)).
- The **crossover** is described in its own section below.
- **Fatmax (measured)** is the step with the highest measured rate: the
  original definition of Achten et al.

Each intensity is given as V̇O₂, as a percentage of V̇O_(2max) (with
`vo2max`; 3500 mL/min is the V̇O_(2max) of the simulator), and as the
work rate and heart rate that go with that V̇O₂ in the test. The curve is
only read within the steps. In this test the curve puts Fatmax at 1379
mL/min and the highest step at 1585 mL/min; the value the data were
built from is 1400 mL/min. In this one test the curve happened to be
closer.

Each step also tells how much energy came from each fuel: grams per
minute times the energy in a gram, 9.75 kcal for fat and 4.07 kcal for
carbohydrate in the default equations ([Jeukendrup and Wallis
2005](https://doi.org/10.1055/s-2004-830512)). Look at how the
carbohydrate part grows with every step while the fat part first grows a
little and then shrinks.

``` r

step_energy <- attr(result, "steps") |>
  mutate(fat = 9.75 * fat_oxidation, carbohydrate = 4.07 * carbohydrate_oxidation) |>
  select(work_rate, rer, fat, carbohydrate)
last_valid <- step_energy |>
  filter(rer <= 1) |>
  summarise(work_rate = max(work_rate)) |>
  pull(work_rate)
## each fuel is named inside the bar where its part is largest; fat is stacked at the bottom
fuel_labels <- bind_rows(
  step_energy |> slice_max(fat) |> mutate(fuel = "fat", y = fat / 2),
  step_energy |>
    filter(rer <= 1) |>
    slice_max(carbohydrate) |>
    mutate(fuel = "carbohydrate", y = fat + carbohydrate / 2)
)

step_energy |>
  pivot_longer(c(fat, carbohydrate), names_to = "fuel", values_to = "energy") |>
  mutate(fuel = factor(fuel, levels = c("carbohydrate", "fat"))) |>
  ggplot(aes(work_rate, energy, fill = fuel)) +
  annotate(
    "rect", xmin = last_valid + 12.5, xmax = Inf, ymin = -Inf, ymax = Inf, fill = colours[["faint"]], alpha = 0.3
  ) +
  annotate(
    "text", x = last_valid + 15, y = 1.04 * max(step_energy$fat + step_energy$carbohydrate),
    label = "RER above 1: not valid", hjust = 0, vjust = 0, size = 3.2, colour = colours[["muted"]]
  ) +
  geom_col(width = 18) +
  geom_text(
    data = fuel_labels, aes(work_rate, y, label = fuel), inherit.aes = FALSE, colour = colours[["paper"]],
    size = 3.2, fontface = "bold", angle = 90
  ) +
  scale_fill_manual(values = c(carbohydrate = colours[["curve"]], fat = colours[["second"]]), guide = "none") +
  scale_x_continuous(breaks = unique(step_energy$work_rate)) +
  labs(
    title = "Energy from each fuel, step by step",
    subtitle = "The simulated fasted step test; the last minute of each 3-minute step",
    x = "Work rate (W)", y = "Energy expenditure (kcal/min)"
  ) +
  theme_whippr()
```

![](fatmax_files/figure-html/step-energy-1.png)![](fatmax_files/figure-html/night-step-energy-1.png)

## The crossover point

The two fuels are not used in turns: both are burnt at every intensity,
and the balance shifts. Brooks and Mercier
([1994](https://doi.org/10.1152/jappl.1994.76.6.2253)) called this the
**crossover concept**. As the work gets harder, the muscles break down
more glycogen, recruit more fast fibres, and the sympathetic nervous
system (which drives the stress response) gets more active, all of which
push towards carbohydrate. Endurance training pushes the other way,
towards fat. They defined the **crossover point** as the work rate at
which the energy from carbohydrate “predominates” over the energy from
fat; above it, carbohydrate takes a larger and larger share.

“Predominates” can be read in two ways, and both are in use:

- **50%**, the default of
  [`fatmax()`](https://fmmattioni.github.io/whippr/dev/reference/fatmax.md):
  the point where carbohydrate starts to give more than half of the
  energy, the plain reading of Brooks and Mercier. With the default
  equations this happens at an RER of 0.85.
- **70%**, the definition of the Montpellier group: the intensity at
  which 70% of the energy comes from carbohydrate and 30% from fat
  ([Brun et al. 2022](https://doi.org/10.3390/nu14081605)), at an RER of
  about 0.90 ([Michallet et
  al. 2008](https://doi.org/10.1016/j.diabet.2008.04.004)). Use
  `crossover = 70` to compare with their studies.

``` r

crossovers <- map(c(50, 70), \(percent) {
  fatmax(fasted, vo2max = 3500, crossover = percent, verbose = FALSE) |>
    filter(marker == "Crossover") |>
    mutate(crossover = percent)
}) |>
  list_rbind()

crossovers |>
  select(crossover, vo2, percent_vo2max, work_rate, heart_rate) |>
  gt() |>
  fmt_number(decimals = 0) |>
  cols_label(
    crossover = "Energy from carbohydrate (%)", vo2 = md("V̇O<sub>2</sub> (mL/min)"),
    percent_vo2max = md("% of V̇O<sub>2max</sub>"),
    work_rate = "Work rate (W)", heart_rate = "Heart rate (beats/min)"
  ) |>
  gt_whippr()
```

| Energy from carbohydrate (%) | V̇O₂ (mL/min) | % of V̇O_(2max) | Work rate (W) | Heart rate (beats/min) |
|----|----|----|----|----|
| 50 | 1,758 | 50 | 120 | 121 |
| 70 | 2,229 | 64 | 166 | 139 |

In the figure, the share of the energy from carbohydrate climbs step by
step. The crossover is where the line passes 50% (or 70%).

``` r

shares_by_step <- attr(result, "steps") |>
  mutate(carbohydrate_share = 100 - fat_energy, valid = rer <= 1)

ggplot(shares_by_step, aes(vo2, carbohydrate_share)) +
  geom_hline(yintercept = c(50, 70), colour = colours[["faint"]], linewidth = 0.5, linetype = "22") +
  annotate(
    "text", x = min(shares_by_step$vo2), y = c(50, 70), label = c("50%", "70%"), vjust = -0.5, hjust = 0,
    size = 3.2, colour = colours[["muted"]]
  ) +
  geom_line(colour = colours[["curve"]], linewidth = 0.8) +
  geom_point(aes(colour = valid), size = 2.2) +
  geom_point(data = crossovers, aes(vo2, crossover), colour = colours[["accent"]], size = 3) +
  geom_text(
    data = crossovers, aes(vo2, crossover, label = sprintf("%.0f mL/min\n%.0f W", vo2, work_rate)),
    hjust = -0.2, vjust = 1.1, size = 3.2, lineheight = 1, colour = colours[["accent"]]
  ) +
  scale_colour_manual(values = c(`TRUE` = colours[["curve"]], `FALSE` = colours[["outlier"]]), guide = "none") +
  annotate(
    "text", x = max(shares_by_step$vo2), y = 100, label = "RER above 1", hjust = 1, vjust = -0.8, size = 3.2,
    colour = colours[["outlier"]]
  ) +
  scale_y_continuous(limits = c(0, 106), breaks = seq(0, 100, by = 25)) +
  labs(
    title = "The crossover point",
    subtitle = "Share of the energy from carbohydrate at each step of the simulated test",
    x = gas_label("VO2 (mL/min)"), y = "Energy from carbohydrate (%)"
  ) +
  theme_whippr()
```

![](fatmax_files/figure-html/crossover-plot-1.png)![](fatmax_files/figure-html/night-crossover-plot-1.png)

``` r

## the crossover of the simulated athlete, from the curve the data were built from
athlete <- tibble(VO2 = 900:2800) |>
  mutate(VCO2 = (1.695 * VO2 - 1000 * true_fat(VO2)) / 1.701) |>
  substrate_oxidation()
athlete_crossover <- approx(athlete$fat_energy, athlete$VO2, xout = c(50, 30))$y
athlete_crossover
#> [1] 1807.524 2200.604
```

The curve the data were built from crosses at 1808 mL/min with the 50%
definition and at 2201 mL/min with the 70% definition; the test gave
1758 and 2229 mL/min. The two definitions are 13% of V̇O_(2max) apart
here, so always say which one you used.

[`fatmax()`](https://fmmattioni.github.io/whippr/dev/reference/fatmax.md)
reads the crossover between the two steps on either side with a straight
line. That is whippr’s choice: no source gives a method, and Michallet
et al. smoothed the steps over four points first. The result can differ
a little from their software.

How repeatable is it? With the 70% definition:

- in 12 young men who ran two treadmill tests four days apart, the
  crossover varied by 9% (coefficient of variation), and the 95%
  **limits of agreement** (the range in which 95% of the differences
  between the two tests fall) were ±5.9 mL/kg/min around a mean
  difference of 0.4 ([Marzouki et
  al. 2014](https://doi.org/10.1016/j.scispo.2014.07.013));
- in 14 adults (nine men, five women), each tested twice on a cycle
  ergometer, it varied by 14% when the gases were collected in Douglas
  bags (bags that collect the breathed-out air for later analysis) and
  by 21% with a breath-by-breath cart. When the steps were set from a
  predicted instead of a measured maximal power, the crossover of single
  participants moved by up to 150 W ([Michallet et
  al. 2008](https://doi.org/10.1016/j.diabet.2008.04.004)).

The **coefficient of variation** is the typical difference between two
tests of the same participant, as a percentage of the mean. A change of
the crossover smaller than these percentages is within the usual
difference between two tests.

## Why a curve, not the highest step

The highest step can only be one of the steps: its error can be as large
as the step itself. A fitted curve reads between the steps, and is less
moved by the noise of one step. Mathematical models are recommended when
Fatmax is a key outcome, for their better reproducibility
([Chrzanowski-Smith et
al. 2020](https://doi.org/10.1007/s00421-020-04397-3)), and measured
values “can introduce an error equivalent to the stage increments”
([Hogan et al. 2026](https://doi.org/10.1249/mss.0000000000004027)).

One test proves little either way. Here are 200 simulated tests like the
one above:

``` r

set.seed(26)
estimates <- map(1:200, \(test) {
  fatmax(simulate_step_test(), verbose = FALSE) |>
    filter(marker %in% c("Fatmax", "Fatmax (measured)")) |>
    mutate(test = test, estimate = if_else(marker == "Fatmax", "curve", "highest step"))
}) |>
  list_rbind()

accuracy <- estimates |>
  group_by(estimate) |>
  summarise(
    fatmax_mean = mean(vo2),
    fatmax_error = sqrt(mean((vo2 - 1400)^2)),
    mfo_mean = mean(fat_oxidation)
  )

accuracy |>
  gt() |>
  fmt_number(columns = c(fatmax_mean, fatmax_error), decimals = 0) |>
  fmt_number(columns = mfo_mean, decimals = 3) |>
  cols_label(
    estimate = "Estimate", fatmax_mean = "Mean Fatmax (mL/min)", fatmax_error = "Typical error (mL/min)",
    mfo_mean = "Mean MFO (g/min)"
  ) |>
  tab_source_note("Built from: Fatmax at 1400 mL/min, MFO 0.5 g/min.") |>
  gt_whippr()
```

| Estimate | Mean Fatmax (mL/min) | Typical error (mL/min) | Mean MFO (g/min) |
|----|----|----|----|
| curve | 1,391 | 91 | 0.505 |
| highest step | 1,378 | 210 | 0.525 |
| Built from: Fatmax at 1400 mL/min, MFO 0.5 g/min. |  |  |  |

The typical error of Fatmax (the root mean square error) is 91 mL/min
with the curve and 210 mL/min with the highest step. The highest step
also gives a mean MFO of 0.525 g/min, above the 0.5 g/min the data were
built from: it picks the step whose noise happened to be highest. The
curve the data were built from has a shape that the fitted model can
follow, which favours it; a real curve need not. In real tests of 17
trained men, the highest step and a fitted curve (a second-order
polynomial against power) gave the same mean peak fat oxidation, 0.58
g/min ([Maunder et
al. 2022](https://doi.org/10.1007/s00421-021-04820-3)).

The figure shows each of the 200 answers. The highest step can only land
on a step, so its answers pile up at the V̇O₂ of the steps.

``` r

ggplot(estimates, aes(vo2, estimate)) +
  geom_jitter(height = 0.15, width = 0, size = 1.3, alpha = 0.5, colour = colours[["curve"]]) +
  geom_vline(xintercept = 1400, colour = colours[["accent"]], linewidth = 0.8) +
  annotate(
    "text", x = 1400, y = 2.45, label = "built from: 1400 mL/min", hjust = -0.08, size = 3.3,
    colour = colours[["accent"]]
  ) +
  labs(
    title = "Fatmax of 200 simulated tests",
    subtitle = "Each dot is one test; the steps are 25 W apart",
    x = gas_label("Fatmax (VO2, mL/min)"), y = NULL
  ) +
  theme_whippr()
```

![](fatmax_files/figure-html/fatmax-spread-1.png)![](fatmax_files/figure-html/night-fatmax-spread-1.png)

The length of the average matters less with a curve. The last 60 seconds
of each step were the most used window, in 44 of 112 studies
([Amaro-Gahete et al. 2019a](https://doi.org/10.1111/sms.13424)). In 151
sedentary adults, windows of 30 to 120 s gave the same MFO and Fatmax
with the polynomial, while the MFO from the measured values changed with
the window ([Amaro-Gahete et
al. 2019b](https://doi.org/10.1080/17461391.2019.1595160)).

## How precise is one test

It depends on the study, and on how well the conditions before each test
are kept the same. In 97 adults tested twice, MFO varied by 21% and
Fatmax by 26% from one test to the other ([Chrzanowski-Smith et
al. 2020](https://doi.org/10.1007/s00421-020-04397-3)). In 15 moderately
trained men, with the same polynomial, MFO varied by 23% and Fatmax by
21% ([Croci et al. 2014](https://doi.org/10.1371/journal.pone.0097930)).
Other studies found 3 to 11%. The reason for the spread is not clear; a
review suggests it may be how well diet and exercise were controlled
before the tests ([Maunder et
al. 2018](https://doi.org/10.3389/fphys.2018.00599)). A change between
two tests of one athlete must be larger than this noise before it means
anything, and only if both tests were done under the same conditions.

Fatmax is also not a **threshold** (an intensity where the response of
the body changes, such as the first lactate or gas exchange threshold).
Across 42 studies and 1505 participants, Fatmax was lower than the first
lactate or gas exchange threshold by about 6% of V̇O_(2max), or 22 W, and
the two “should not be used interchangeably without careful
consideration” ([Hogan et
al. 2026](https://doi.org/10.1249/mss.0000000000004027)).

A fasted test also does not give the fat oxidation of a training ride.
In 17 trained men, the highest fat oxidation of a fasted step test was
0.58 g/min on average. In a 2-hour ride at 80% of the power at the first
ventilatory threshold, about 2 hours after breakfast and with 60 g of
glucose per hour, fat oxidation averaged 0.32 g/min. The two were
closely related (r = 0.83): the athletes with high values in the test
tended to burn more fat in the ride, but the grams per minute of the
test do not carry over ([Maunder et
al. 2022](https://doi.org/10.1007/s00421-021-04820-3)).

The same holds for a heart rate taken from the test. In 10 trained
cyclists who rode at the same heart rate, the power was 17% lower at 33
°C than at 18 °C, and it fell over 90 minutes even at 18 °C ([Charoensap
et al. 2023](https://doi.org/10.1007/s00421-023-05225-0)). After 2 hours
of cycling, the heart rate at the first ventilatory threshold rose from
142 to 151 beats/min, and the power there fell from 217 to 196 W
([Stevenson et al. 2022](https://doi.org/10.1007/s00421-022-05036-9)).
The heart rate at Fatmax from a rested test in a cool lab may not match
the same intensity in the heat or late in a long ride.

## How much fat and carbohydrate a bout used

A rate in grams per minute, added up over the minutes of a bout, gives
the grams used in the bout. On a plot of the rate against time, that
total is the area under the line.
[`substrate_totals()`](https://fmmattioni.github.io/whippr/dev/reference/substrate_totals.md)
works it out from the result of
[`substrate_oxidation()`](https://fmmattioni.github.io/whippr/dev/reference/substrate_oxidation.md):
it adds up thin trapezoids between every two breaths that follow each
other.

The example file of whippr holds three bouts of 6 minutes at a moderate
work rate, starting 6, 18 and 30 minutes into the file. In the first
minutes of each bout V̇O₂ is still rising; in the last 3 minutes it is
steady. Here are the totals of those last 3 minutes:

``` r

cosmed <- read_data(system.file("example_cosmed.xlsx", package = "whippr")) |>
  substrate_oxidation()

bouts <- tibble(bout = 1:3, onset = c(360, 1080, 1800)) |>
  mutate(from = onset + 180, to = onset + 360)

totals <- bouts |>
  mutate(result = map2(from, to, \(from, to) substrate_totals(cosmed, from = from, to = to))) |>
  unnest(result)

totals |>
  select(bout, duration, fat, carbohydrate, energy, fat_energy, rer) |>
  gt() |>
  fmt_number(columns = c(duration, fat, carbohydrate, energy, fat_energy), decimals = 1) |>
  fmt_number(columns = rer, decimals = 2) |>
  cols_label(
    bout = "Bout", duration = "Duration (min)", fat = "Fat (g)", carbohydrate = "Carbohydrate (g)",
    energy = "Energy (kcal)", fat_energy = "Energy from fat (%)", rer = "Mean RER"
  ) |>
  gt_whippr()
```

| Bout | Duration (min) | Fat (g) | Carbohydrate (g) | Energy (kcal) | Energy from fat (%) | Mean RER |
|----|----|----|----|----|----|----|
| 1 | 3.0 | 1.1 | 8.6 | 45.4 | 22.8 | 0.93 |
| 2 | 3.0 | 1.4 | 7.9 | 45.6 | 29.8 | 0.91 |
| 3 | 3.0 | 1.3 | 8.2 | 46.1 | 27.8 | 0.91 |

On average over the three bouts, 1.3 g of fat and 8.2 g of carbohydrate
were burnt in the 3 minutes, for 46 kcal. The figure shows the first
bout.

``` r

first_bout <- read_data(system.file("example_cosmed.xlsx", package = "whippr")) |>
  interpolate() |>
  perform_average(type = "bin", bins = 15) |>
  substrate_oxidation() |>
  filter(t <= 720) |>
  select(t, carbohydrate = carbohydrate_oxidation, fat = fat_oxidation) |>
  pivot_longer(-t, names_to = "fuel", values_to = "rate")
area_labels <- tibble(
  fuel = c("carbohydrate", "fat"),
  label = sprintf("%.1f g in the last 3 min", c(totals$carbohydrate[1], totals$fat[1]))
)
fuel_colours <- c(carbohydrate = colours[["curve"]], fat = colours[["second"]])

ggplot(first_bout, aes(t, rate)) +
  geom_area(data = filter(first_bout, t >= 540), aes(fill = fuel), alpha = 0.35) +
  geom_line(aes(colour = fuel), linewidth = 0.7) +
  geom_vline(xintercept = 360, colour = colours[["muted"]], linewidth = 0.4, linetype = "22") +
  geom_text(
    data = area_labels, aes(x = 630, y = Inf, label = label), vjust = 1.4, size = 3.3, colour = colours[["accent"]]
  ) +
  facet_wrap(vars(fuel), ncol = 1, scales = "free_y") +
  scale_colour_manual(values = fuel_colours, guide = "none") +
  scale_fill_manual(values = fuel_colours, guide = "none") +
  scale_y_continuous(expand = expansion(mult = c(0, 0.3))) +
  labs(
    title = "The total is the area under the rate",
    subtitle = "First bout of the example file, 15-s bins; dashed line: start of the bout",
    x = "Time (s)", y = "Oxidation (g/min)"
  ) +
  theme_whippr()
```

![](fatmax_files/figure-html/totals-plot-1.png)![](fatmax_files/figure-html/night-totals-plot-1.png)

**When the totals are valid.** They are only as good as the rates, so
the same rules apply:

- **A steady state.** The breath gases show what the muscles burn only
  when the bicarbonate pool of the body is stable ([Jeukendrup and
  Wallis 2005](https://doi.org/10.1055/s-2004-830512)). Look at the fat
  line just after the start of the bout: it jumps for about a minute.
  The muscles did not suddenly burn more fat. At the start of exercise
  the body stores part of the CO₂ it makes, so V̇CO₂ rises more slowly
  than V̇O₂ and the RER dips; in a ramp test the stores fill after about
  2 to 3 minutes ([Rossiter
  2011](https://doi.org/10.1002/cphy.c090010)). That is why the window
  above starts 3 minutes into each bout.
- **Below about 75% of V̇O_(2max), and an RER of 1 or less.** Here the
  mean RER is 0.91 to 0.93, and no breath in the three windows has an
  RER above 1 (the highest is 0.96). Above 1, a breath is read as
  carbohydrate alone: its fat counts as zero, whatever was burnt.
- **Protein is left out.** That is usual during exercise, but it means
  the grams are of fat and carbohydrate only.
- **The RER drifts with time.** In the pooled models it fell by 0.0004
  to 0.0006 per minute of exercise ([Rothschild et
  al. 2022](https://doi.org/10.1007/s40279-022-01727-7)), about 0.02 to
  0.04 in an hour, although it did not change during 2 hours of fasted
  cycling at a moderate intensity in another study ([Stevenson et
  al. 2022](https://doi.org/10.1007/s00421-022-05036-9)). The mean RER
  of a short window describes that part of the bout, not the whole of a
  longer one.

We also do not know whether this participant had fasted, so the numbers
describe this test, not the participant in general.

## Reference values

`fatmax_reference` holds the MFO (g/min) and Fatmax (% of V̇O_(2max)) of
five groups, pooled from studies on a cycle ergometer after an overnight
fast ([Maunder et al. 2018](https://doi.org/10.3389/fphys.2018.00599)):

``` r

fatmax_reference |>
  mutate(measure = if_else(measure == "mfo", "Maximal fat oxidation (g/min)", "Fatmax (% of maximal oxygen uptake)")) |>
  gt(groupname_col = "measure") |>
  fmt_number(columns = mean:p80, rows = grepl("g/min", measure), decimals = 2) |>
  fmt_number(columns = mean:p80, rows = grepl("Fatmax", measure), decimals = 0) |>
  cols_label(
    population = "Group", sex = "Sex", n = "n", mean = "Mean", sd = "SD", p20 = "20th", p40 = "40th", p60 = "60th",
    p80 = "80th"
  ) |>
  tab_spanner("Percentile", columns = p20:p80) |>
  gt_whippr()
```

[TABLE]

The **percentiles** say where an athlete sits in the group: at the 80th
percentile (`p80`), 80% of the group has a lower value. They come from a
normal distribution with the mean and standard deviation of each group.
Use them for tests done with the same protocol: fasted, on a cycle
ergometer, after a usual mixed diet. Some limits, from the same review
([Maunder et al. 2018](https://doi.org/10.3389/fphys.2018.00599)):

- None of the studies used a high-fat or ketogenic diet, which raises
  fat oxidation, and in many of the studies of endurance-trained men a
  high-carbohydrate meal was eaten the evening before.
- Fat oxidation is usually higher in running than in cycling at the same
  intensity, so a treadmill test should not be read against this table.
- There is no group of endurance-trained women. MFO in g/min is higher
  in men, but per kg of fat-free mass it tends to be higher in women who
  are not obese. The Fatmax of overweight and obese women rests on 27
  participants.
- With training, MFO usually rises while Fatmax usually stays the same.

## In short

|  | What to do | What the studies found | Evidence |
|----|----|----|----|
| Reading the RER | Read fat and carbohydrate oxidation as the balance of the whole body, in a steady state. | The RER at the mouth reflects the tissues only with a stable bicarbonate pool; both fuels are burnt at every intensity. | Reviews ([Jeukendrup and Wallis 2005](https://doi.org/10.1055/s-2004-830512); [Brooks and Mercier 1994](https://doi.org/10.1152/jappl.1994.76.6.2253)) |
| Equations | Use those of Jeukendrup and Wallis (the default). | They assume the glycogen that is burnt during exercise. | Review ([Jeukendrup and Wallis 2005](https://doi.org/10.1055/s-2004-830512)); meta-analysis ([Hogan et al. 2026](https://doi.org/10.1249/mss.0000000000004027)) |
| Validity | Do not trust fat oxidation from about 75% of V̇O_(2max), or above an RER of 1. | Bicarbonate adds CO₂ that is not from oxidation. | Review ([Jeukendrup and Wallis 2005](https://doi.org/10.1055/s-2004-830512)) |
| Protocol | Step test after an overnight fast, steps of 3 min or more until the RER reaches 1. | 3-min steps gave the same Fatmax as 5-min steps, and fat oxidation at 3 min matched 6 min, in trained cyclists; sedentary participants may need 6 min. | Single study, n = 7 to 18 ([Achten et al. 2002](https://doi.org/10.1097/00005768-200201000-00015)); cohort, n = 73 cyclists ([Mougin et al. 2025](https://doi.org/10.1111/sms.70110)); review ([Maunder et al. 2018](https://doi.org/10.3389/fphys.2018.00599)) |
| Before the test | Keep the same for every test: a 10- to 12-h fast, the training of the day before and none before the test, the meals of the 48 h before (written down in g/kg of fat and carbohydrate) and the lab temperature. Note the menstrual cycle phase. | Carbohydrate 30 min before lowered fat oxidation up to the first ventilatory threshold; 2 h of cycling raised it in the first steps of the next test; diet, sex and duration had the largest effects on the RER. | Single studies, n = 17 and 14 ([Rothschild et al. 2021](https://doi.org/10.3390/nu13041291); [Stevenson et al. 2022](https://doi.org/10.1007/s00421-022-05036-9)); pooled analysis, 434 studies ([Rothschild et al. 2022](https://doi.org/10.1007/s40279-022-01727-7)); meta-analysis ([Hogan et al. 2026](https://doi.org/10.1249/mss.0000000000004027)) |
| Analysis | Fit a curve (the default); keep the measured step beside it. | Models are more reproducible; measured values err by up to one step. | Single study, n = 97 ([Chrzanowski-Smith et al. 2020](https://doi.org/10.1007/s00421-020-04397-3)); meta-analysis ([Hogan et al. 2026](https://doi.org/10.1249/mss.0000000000004027)); simulation (this article) |
| Window | The last 60 s of each step (the default). | With a curve, windows of 30 to 120 s gave the same result. | Single study, n = 151 ([Amaro-Gahete et al. 2019b](https://doi.org/10.1080/17461391.2019.1595160)) |
| Precision | Treat one test as approximate, and compare two tests only if they were done under the same conditions. | MFO and Fatmax varied by 3 to 26% between two tests, depending on the study. | Single studies, n = 97 and 15 ([Chrzanowski-Smith et al. 2020](https://doi.org/10.1007/s00421-020-04397-3); [Croci et al. 2014](https://doi.org/10.1371/journal.pone.0097930)); review ([Maunder et al. 2018](https://doi.org/10.3389/fphys.2018.00599)) |
| Fasted test, fed ride | Do not use the g/min or heart rate of a fasted test for a fed, hot or long ride. | Peak fat oxidation was 0.58 g/min in the test and 0.32 g/min in a fed ride (r = 0.83). At the same heart rate the power was lower in the heat; after 2 h of cycling the heart rate at the first ventilatory threshold was higher. | Single studies, n = 17, 10 and 14 ([Maunder et al. 2022](https://doi.org/10.1007/s00421-021-04820-3); [Charoensap et al. 2023](https://doi.org/10.1007/s00421-023-05225-0); [Stevenson et al. 2022](https://doi.org/10.1007/s00421-022-05036-9)) |
| Thresholds | Do not use Fatmax for a threshold, or the reverse. | Fatmax was 22 W below the first threshold on average. | Meta-analysis, 42 studies ([Hogan et al. 2026](https://doi.org/10.1249/mss.0000000000004027)) |
| Crossover | Say which definition you used: 50% (the default) or 70% (`crossover = 70`). | Defined by Brooks and Mercier; 70% is the Montpellier definition, at an RER of about 0.90. | Expert opinion ([Brooks and Mercier 1994](https://doi.org/10.1152/jappl.1994.76.6.2253)); single study, n = 14 ([Michallet et al. 2008](https://doi.org/10.1016/j.diabet.2008.04.004)) |
| Crossover precision | Treat a change smaller than 9 to 21% as within the test-to-test noise. | It varied by 9% between two treadmill tests, and by 14 to 21% between two cycling tests. | Single studies, n = 12 and 14 ([Marzouki et al. 2014](https://doi.org/10.1016/j.scispo.2014.07.013); [Michallet et al. 2008](https://doi.org/10.1016/j.diabet.2008.04.004)) |
| Totals of a bout | Add up only steady parts, below an RER of 1. | The gases reflect what is burnt only with a stable bicarbonate pool; CO₂ is stored for the first minutes of exercise. | Reviews ([Jeukendrup and Wallis 2005](https://doi.org/10.1055/s-2004-830512); [Rossiter 2011](https://doi.org/10.1002/cphy.c090010)) |

## References

Achten J, Gleeson M, Jeukendrup AE. Determination of the exercise
intensity that elicits maximal fat oxidation. Med Sci Sports Exerc.
2002;34(1):92-97.
[doi:10.1097/00005768-200201000-00015](https://doi.org/10.1097/00005768-200201000-00015)

Amaro-Gahete FJ, Sanchez-Delgado G, Jurado-Fasoli L, De-la-O A, Castillo
MJ, Helge JW, et al. Assessment of maximal fat oxidation during
exercise: a systematic review. Scand J Med Sci Sports.
2019a;29(7):910-921.
[doi:10.1111/sms.13424](https://doi.org/10.1111/sms.13424)

Amaro-Gahete FJ, Sanchez-Delgado G, Alcantara JMA, Martinez-Tellez B,
Acosta FM, Helge JW, et al. Impact of data analysis methods for maximal
fat oxidation estimation during exercise in sedentary adults. Eur J
Sport Sci. 2019b;19(9):1230-1239.
[doi:10.1080/17461391.2019.1595160](https://doi.org/10.1080/17461391.2019.1595160)

Brooks GA, Mercier J. Balance of carbohydrate and lipid utilization
during exercise: the “crossover” concept. J Appl Physiol.
1994;76(6):2253-2261.
[doi:10.1152/jappl.1994.76.6.2253](https://doi.org/10.1152/jappl.1994.76.6.2253)

Brun JF, Myzia J, Varlet-Marie E, Raynaud de Mauverger E, Mercier J.
Beyond the calorie paradigm: taking into account in practice the balance
of fat and carbohydrate oxidation during exercise? Nutrients.
2022;14(8):1605.
[doi:10.3390/nu14081605](https://doi.org/10.3390/nu14081605)

Charoensap T, Kilding AE, Maunder E. Carbohydrate, but not fat,
oxidation is reduced during moderate-intensity exercise performed in 33
vs. 18 °C at matched heart rates. Eur J Appl Physiol.
2023;123(9):2073-2085.
[doi:10.1007/s00421-023-05225-0](https://doi.org/10.1007/s00421-023-05225-0)

Chenevière X, Malatesta D, Peters EM, Borrani F. A mathematical model to
describe fat oxidation kinetics during graded exercise. Med Sci Sports
Exerc. 2009;41(8):1615-1625.
[doi:10.1249/MSS.0b013e31819e2f91](https://doi.org/10.1249/MSS.0b013e31819e2f91)

Chrzanowski-Smith OJ, Edinburgh RM, Thomas MP, Haralabidis N, Williams
S, Betts JA, et al. The day-to-day reliability of peak fat oxidation and
FATMAX. Eur J Appl Physiol. 2020;120(8):1745-1759.
[doi:10.1007/s00421-020-04397-3](https://doi.org/10.1007/s00421-020-04397-3)

Croci I, Borrani F, Byrne N, Wood R, Hickman I, Chenevière X, et
al. Reproducibility of Fatmax and fat oxidation rates during exercise in
recreationally trained males. PLoS One. 2014;9(6):e97930.
[doi:10.1371/journal.pone.0097930](https://doi.org/10.1371/journal.pone.0097930)

Frayn KN. Calculation of substrate oxidation rates in vivo from gaseous
exchange. J Appl Physiol. 1983;55(2):628-634.
[doi:10.1152/jappl.1983.55.2.628](https://doi.org/10.1152/jappl.1983.55.2.628)

Hogan C, Cross TJ, Tiong M, Pratheepan P, Blaxland A, Machan E, et
al. The agreement between Fatmax and the gas-exchange and blood lactate
thresholds: a systematic review and meta-analysis. Med Sci Sports Exerc.
2026;58(9):2145-2162.
[doi:10.1249/mss.0000000000004027](https://doi.org/10.1249/mss.0000000000004027)

Jeukendrup AE, Wallis GA. Measurement of substrate oxidation during
exercise by means of gas exchange measurements. Int J Sports Med.
2005;26(Suppl 1):S28-S37.
[doi:10.1055/s-2004-830512](https://doi.org/10.1055/s-2004-830512)

Marzouki H, Farhani Z, Gmada N, Tabka Z, Shephard RJ, Bouhlel E.
Relative and absolute reliability of the crossover and maximum fat
oxidation points during treadmill running. Sci Sports.
2014;29(6):e107-e114.
[doi:10.1016/j.scispo.2014.07.013](https://doi.org/10.1016/j.scispo.2014.07.013)

Maunder E, Plews DJ, Kilding AE. Contextualising maximal fat oxidation
during exercise: determinants and normative values. Front Physiol.
2018;9:599.
[doi:10.3389/fphys.2018.00599](https://doi.org/10.3389/fphys.2018.00599)

Maunder E, Plews DJ, Wallis GA, Brick MJ, Leigh WB, Chang WL, et
al. Peak fat oxidation is positively associated with vastus lateralis
CD36 content, fed-state exercise fat oxidation, and endurance
performance in trained males. Eur J Appl Physiol. 2022;122(1):93-102.
[doi:10.1007/s00421-021-04820-3](https://doi.org/10.1007/s00421-021-04820-3)

Mougin L, Bailey SJ, Burnley M, Pearce R, Mears SA, Zanini M. Factors
affecting VO2 and fat oxidation responses during step incremental
exercise. Scand J Med Sci Sports. 2025;35(8):e70110.
[doi:10.1111/sms.70110](https://doi.org/10.1111/sms.70110)

Michallet AS, Tonini J, Regnier J, Guinot M, Favre-Juvin A, Bricout V,
et al. Methodological aspects of crossover and maximum fat-oxidation
rate point determination. Diabetes Metab. 2008;34(5):514-523.
[doi:10.1016/j.diabet.2008.04.004](https://doi.org/10.1016/j.diabet.2008.04.004)

Péronnet F, Massicotte D. Table of nonprotein respiratory quotient: an
update. Can J Sport Sci. 1991;16(1):23-29.

Robles-Gonzalez L, Gutierrez-Hellin J, Aguilar-Navarro M, Ruiz-Moreno C,
Muñoz A, Del-Coso J, et al. Inter-day reliability of resting metabolic
rate and maximal fat oxidation during exercise in healthy men using the
Ergostik gas analyzer. Nutrients. 2021;13(12):4308.
[doi:10.3390/nu13124308](https://doi.org/10.3390/nu13124308)

Rossiter HB. Exercise: kinetic considerations for gas exchange. Compr
Physiol. 2011;1(1):203-244.
[doi:10.1002/cphy.c090010](https://doi.org/10.1002/cphy.c090010)

Rothschild JA, Kilding AE, Plews DJ. What should I eat before exercise?
Pre-exercise nutrition and the response to endurance exercise: current
prospective and future directions. Nutrients. 2020;12(11):3473.
[doi:10.3390/nu12113473](https://doi.org/10.3390/nu12113473)

Rothschild JA, Kilding AE, Broome SC, Stewart T, Cronin JB, Plews DJ.
Pre-exercise carbohydrate or protein ingestion influences substrate
oxidation but not performance or hunger compared with cycling in the
fasted state. Nutrients. 2021;13(4):1291.
[doi:10.3390/nu13041291](https://doi.org/10.3390/nu13041291)

Rothschild JA, Kilding AE, Stewart T, Plews DJ. Factors influencing
substrate oxidation during submaximal cycling: a modelling analysis.
Sports Med. 2022;52(11):2775-2795.
[doi:10.1007/s40279-022-01727-7](https://doi.org/10.1007/s40279-022-01727-7)

Stevenson JD, Kilding AE, Plews DJ, Maunder E. Prolonged cycling reduces
power output at the moderate-to-heavy intensity transition. Eur J Appl
Physiol. 2022;122(12):2673-2682.
[doi:10.1007/s00421-022-05036-9](https://doi.org/10.1007/s00421-022-05036-9)
