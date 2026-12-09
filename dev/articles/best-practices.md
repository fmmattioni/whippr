# Best practices, with the evidence

A time constant or a V̇O_(2max) is only as good as the test behind it.
whippr can clean the breaths, fit the model and check the fit, but it
cannot tell that two transitions started from different work rates, or
that the ramp was too steep for the participant. This article collects
what the papers say about running these tests and analysing them, as a
checklist.

#### Plan

- Number of transitions from your noise
- A ramp of 8 to 12 min
- Stages of 3 min for Fatmax

#### Transitions

- Same baseline work rate
- No heavy bout in the hour before
- Onset times recorded

#### Clean

- A rule, not the eye
- Three standard deviations
- Do not flag breaths of phase I

#### Analyse

- Fit from 20 s after the onset
- Phase II alone above the threshold
- Highest 30 s for V̇O_(2max)

#### Report

- The interval, not only the value
- The settings of the analysis
- The checks that warned

Read each point with its evidence in mind. Few come from guidelines:
most come from single studies in small groups, often of young men, and
some from simulations. The last column of each table says which: a
guideline, a meta-analysis or systematic review, a narrative review,
single studies (with the number of participants), a simulation, or no
study we found.

## Square-wave transitions

The time constant of one transition is too noisy to report on its own.
How many transitions you need depends on how noisy the breaths are and
how large the response is ([Lamarra et
al. 1987](https://doi.org/10.1152/jappl.1987.62.5.2003)), so work it out
before the test.
[`transitions_needed()`](https://fmmattioni.github.io/whippr/dev/reference/transitions_needed.md)
does it for a time constant of 30 s (its `tau` argument) and a target of
±5 s (`target`). With breath noise of 100 mL/min and a response of 500
mL/min, for example:

``` r

library(whippr)
library(dplyr)
library(gt)

plan <- transitions_needed(noise_sd = 100, amplitude = 500)

plan |>
  filter(transitions %in% c(1, 4, 8, 9)) |>
  mutate(enough = if_else(enough, "yes", "no")) |>
  gt() |>
  fmt_number(tau_interval, decimals = 1) |>
  cols_label(
    transitions = "Transitions", tau_interval = "95% interval of the time constant (± s)", enough = "Within ±5 s"
  ) |>
  gt_whippr()
```

| Transitions | 95% interval of the time constant (± s) | Within ±5 s |
|-------------|-----------------------------------------|-------------|
| 1           | 15.1                                    | no          |
| 4           | 7.5                                     | no          |
| 8           | 5.3                                     | no          |
| 9           | 5.0                                     | yes         |

Here 9 transitions are needed for a 95% interval within ±5 s of the time
constant (the last column). With a response twice as large, 3 would do.

|  | What to do | What the studies found | Evidence |
|----|----|----|----|
| How many | Plan the number of transitions from your noise and amplitude with [`transitions_needed()`](https://fmmattioni.github.io/whippr/dev/reference/transitions_needed.md). Aim for an interval of about ±5 s | Breath noise is random and uncorrelated, so the uncertainty falls with the square root of the number of transitions ([Lamarra et al. 1987](https://doi.org/10.1152/jappl.1987.62.5.2003)). Day-to-day 95% interval of tau: 8.3, 8.2, 4.7, 4.9 and 4.7 s with 1, 2, 3, 4 and 6 transitions ([Spencer et al. 2011](https://doi.org/10.1007/s00421-010-1653-x)). About 5 s is the smallest change that matters ([Benson et al. 2017](https://doi.org/10.1152/japplphysiol.00988.2016)) | Single studies (n = 9); simulation |
| Baseline | Start every transition you average from the same work rate | From a raised baseline, V̇O₂ rises more slowly to the same end work rate ([Brittain et al. 2001](https://doi.org/10.1007/s004210100514); [Bowen et al. 2011](https://doi.org/10.1113/expphysiol.2011.058321)) | Single studies (n = 7, 15) |
| Rest between | After a heavy transition, wait an hour before the next heavy one you will average with it | After heavy exercise the next heavy bout had a larger primary amplitude and a smaller slow component; the effect was still there after 45 min and gone after 60 min ([Burnley et al. 2006](https://doi.org/10.1152/japplphysiol.00475.2006)) | Single study (n = 9) |
| Several files | When the transitions are in several files, one per transition or per visit, analyse them together: give [`vo2_kinetics()`](https://fmmattioni.github.io/whippr/dev/reference/vo2_kinetics.md) a list with the data of each file, and the onsets of each file | The time constant of moderate transitions was similar when they were collected over six visits (27 ± 10 s for the first transition of each visit, 25 ± 12 s for the second) and when six were done in one visit (25 ± 11 s) ([Spencer et al. 2011](https://doi.org/10.1007/s00421-010-1653-x)). whippr does not know the time between two files: [`kinetics_checks()`](https://fmmattioni.github.io/whippr/dev/reference/kinetics_checks.md) looks at the rest between heavy bouts within each file only, so check the rest between files yourself | Single study (n = 9) |
| Phase I | Leave out the first 20 s of each transition (`fit_phase_1_length = 20`) | Removing the first 20 s gave the most accurate time constant; remove no more than that ([Benson et al. 2017](https://doi.org/10.1152/japplphysiol.00988.2016)) | Simulation |
| What to fit | Fit 5-s bins of the averaged transitions (the default), or all breaths together (`fit_data = "breaths"`). Do not fit the 1-s interpolated data, or do not trust its interval | The interval from 1-s interpolated data is artificially narrow ([Benson et al. 2017](https://doi.org/10.1152/japplphysiol.00988.2016)). Interval of tau from raw breaths 8 to 11 s, from the 1-s ensemble 3 to 5 s, from 5-s bins of it 5 to 8 s ([Keir et al. 2014](https://doi.org/10.1113/expphysiol.2014.080812)). [Moderate exercise](https://fmmattioni.github.io/whippr/dev/articles/kinetics-moderate.md) compares them on the example file | Simulation; single study (n = 18) |
| Heavy and severe | Fit phase II alone, up to where it ends, and describe the slow component apart | The end of phase II is found where tau and the amplitude start to rise with the length of the fit ([Rossiter et al. 2002](https://doi.org/10.1113/jphysiol.2001.012910); [Murgatroyd et al. 2011](https://doi.org/10.1152/japplphysiol.01092.2010)). One exponential over the whole transition takes part of the slow component into the time constant: see [heavy and severe exercise](https://fmmattioni.github.io/whippr/dev/articles/kinetics-heavy.md) | Single studies |
| Recovery | Leave out the first 20 s of the off-transient too | One exponential described the recovery after moderate and heavy exercise, two after very heavy and severe ([Özyener et al. 2001](https://doi.org/10.1111/j.1469-7793.2001.t01-1-00891.x)) | Single study |

See [moderate
exercise](https://fmmattioni.github.io/whippr/dev/articles/kinetics-moderate.md),
[heavy and severe
exercise](https://fmmattioni.github.io/whippr/dev/articles/kinetics-heavy.md)
and [checking a kinetics
analysis](https://fmmattioni.github.io/whippr/dev/articles/kinetics-checking.md).

## Cleaning the breaths

Breaths are removed when they lie far from the response: a cough, a
swallow, a sigh. The rule matters more than it seems, because each
breath left out or kept moves the fit.

|  | What to do | What the studies found | Evidence |
|----|----|----|----|
| Which rule | Remove breaths more than three standard deviations from the response (`cleaning_sd = 3`) | Lamarra et al. removed breaths more than three standard deviations from the mean of steady-state data ([Lamarra et al. 1987](https://doi.org/10.1152/jappl.1987.62.5.2003)). Three standard deviations, from the prediction bands of a fit ([Benson et al. 2017](https://doi.org/10.1152/japplphysiol.00988.2016); [Keir et al. 2014](https://doi.org/10.1113/expphysiol.2014.080812)). The simulation in [cleaning](https://fmmattioni.github.io/whippr/dev/articles/cleaning.md) shows what two and three standard deviations remove | Single studies; simulation |
| Phase I | Do not remove breaths in the first seconds after an onset (`cleaning_keep_early = 20`) | “Care was taken not to delete data in the early portion of the transition” ([Keir et al. 2014](https://doi.org/10.1113/expphysiol.2014.080812)); the paper gives no duration, so 20 s is whippr’s choice | Single study; 20 s is our choice |
| By hand | Clean by a rule first. If you must remove breaths by hand, keep the [`set_outliers()`](https://fmmattioni.github.io/whippr/dev/reference/set_outliers.md) call that [`run_manual_cleaner()`](https://fmmattioni.github.io/whippr/dev/reference/run_manual_cleaner.md) prints, so the cleaning can be repeated | No study we found; a rule applied to every breath can be repeated and reported, a breath removed by eye cannot | None found |

See [cleaning breath-by-breath
data](https://fmmattioni.github.io/whippr/dev/articles/cleaning.md).

## The incremental test

|  | What to do | What the studies found | Evidence |
|----|----|----|----|
| Length | Choose a ramp that ends in 8 to 12 min | The 8 to 12 min advice comes from finding the gas exchange threshold; for V̇O_(2max) itself, 5 to 26 min can work ([Poole and Jones 2017](https://doi.org/10.1152/japplphysiol.01063.2016)). In 16 trained adults, 8 to 10 min was best ([Yoon et al. 2007](https://doi.org/10.1249/mss.0b13e318054e304)) | Narrative review; single study (n = 16) |
| End of the test | When the file holds the recovery, leave it out of the test. Give `test_end` to [`incremental_normalize()`](https://fmmattioni.github.io/whippr/dev/reference/incremental_normalize.md) or [`vo2_max()`](https://fmmattioni.github.io/whippr/dev/reference/vo2_max.md) when you know when the test ended. Otherwise read the message that says where the end was found, and check it against your notes | The breaths of the recovery would lengthen the test and raise the peak work rate. Without `test_end`, the end is looked for in a marker of the file, then in a fall of the work rate, then in a fall of V̇O₂: rules of whippr, not of a paper (see [`incremental_normalize()`](https://fmmattioni.github.io/whippr/dev/reference/incremental_normalize.md)). In 10 ramp tests simulated with 3 min of recovery, the V̇O₂ rule placed the end within 6 s of the simulated one. Counting the recovery as part of the test gave a peak work rate of 423 W instead of 351 W | None found; a simulation of 10 ramps (code in the source of this page) |
| Averaging | Take the highest 30 s (the default), and report how you averaged | The averaging changes the value: from 6- to 60-breath averages, V̇O_(2max) fell 10% in the less fit and 6.7% in the trained participants; 15 to 20 breaths or seconds is likely preferable ([Martin-Rincon et al. 2019](https://doi.org/10.1111/sms.13495)). A 30-s average or a 15-breath average reduces the noise to a tenth ([Robergs et al. 2010](https://doi.org/10.2165/11319670-000000000-00000)) | Single study (n = 84); narrative review |
| Plateau | Test for a plateau in the final 50 W of a 20 to 40 W/min ramp | Slope over the final 50 W below half the submaximal slope: 1.4% false positives in submaximal windows, and a plateau in 35.7% of tests ([Niemeyer et al. 2020](https://doi.org/10.1007/s00421-019-04267-7)) | Single study (n = 42) |
| Secondary criteria | Do not confirm a V̇O_(2max) with the highest RER or heart rate, the blood lactate or the perceived exertion. You can report them: with `age`, `lactate` or `rpe`, [`vo2_max()`](https://fmmattioni.github.io/whippr/dev/reference/vo2_max.md) lists each criterion and whether it was met, and does not use it. A criterion that is not met warns that the test may have stopped early | Secondary criteria were met at intensities as low as 61% of V̇O_(2max) ([Midgley et al. 2009](https://doi.org/10.1139/H08-146)). On a ramp, V̇O₂ at an RER of 1.10 was 27% below V̇O_(2max), and the heart rate and lactate criteria rejected 3 and 6 of 8 tests, although 5 had shown a plateau: the authors reject them for ramp tests ([Poole et al. 2008](https://doi.org/10.1007/s00421-007-0596-3)). The highest RER and heart rate hardly differed between tests with and without a plateau ([Wagner et al. 2020](https://doi.org/10.1249/MSS.0000000000002344)). Higher cut-offs taken from data lower the risk of accepting a test that stopped early, but still do not show that V̇O₂ was maximal ([Knaier et al. 2019](https://doi.org/10.1249/MSS.0000000000001869); [Wagner et al. 2020](https://doi.org/10.1249/MSS.0000000000002344)). [`perform_max()`](https://fmmattioni.github.io/whippr/dev/reference/perform_max.md) gives the cut-offs and the evidence | Single studies (n = 20, 8, 526, 70) |
| Verification | When it matters that V̇O_(2max) was reached, add a verification bout above the peak work rate and compare with [`vo2_verification()`](https://fmmattioni.github.io/whippr/dev/reference/vo2_verification.md) | Across studies, the verification bout gave the same mean V̇O₂ as the test (difference 0.03 L/min); agreement within 2 to 3%, the test-retest reliability of V̇O_(2max), is the usual premise ([Costa et al. 2021](https://doi.org/10.1371/journal.pone.0247057)) | Meta-analysis |

See [V̇O_(2max), averaging, plateau and
verification](https://fmmattioni.github.io/whippr/dev/articles/vo2max.md).

## Thresholds, constant work rates and zones

The gas exchange threshold (GET) and the respiratory compensation point
(RCP) are found in an incremental test (see [from thresholds to training
zones](https://fmmattioni.github.io/whippr/dev/articles/thresholds-zones.md)).
They mark, as narrow transitions, the passage from moderate to heavy
exercise and, approximately, from heavy to severe exercise. V̇O₂ lags
behind the ramp, so the work rate at a V̇O₂ of the ramp is higher than
the constant work rate that elicits the same V̇O₂.

|  | What to do | What the studies found | Evidence |
|----|----|----|----|
| The lag | Measure it with a moderate step before the ramp (`incremental_mrt(method = "step")`) | The step method was the most reproducible: within-participant coefficient of variation 15%, against 56% and 58% for the linear and exponential methods ([Iannetta et al. 2019](https://doi.org/10.1249/MSS.0000000000001880)) | Single study (n = 12) |
| Finding the thresholds | Plot every variable against V̇O₂ ([`plot_thresholds()`](https://fmmattioni.github.io/whippr/dev/reference/plot_thresholds.md)), leave out the baseline and the first minute, check RER for an early turn point, and confirm each threshold in several panels | These are the steps that Keir et al. recommend for the estimated lactate threshold and the respiratory compensation point ([Keir et al. 2022](https://doi.org/10.1007/s40279-021-01581-z)) | Narrative review with expert recommendations |
| Above the threshold | Do not use the lag alone above the gas exchange threshold; correct it with `incremental_work_rate(method = "gap")`, or with `method = "step"` and a heavy bout (step-ramp-step) | The lag alone gave a work rate 17.1 ± 15.9 W too high above the threshold ([Caen et al. 2020](https://doi.org/10.1249/MSS.0000000000002328)); the shifted ramp “cannot be used to identify a power output for any target V̇O₂ above the lactate threshold” ([Keir et al. 2018](https://doi.org/10.1139/apnm-2017-0826)). A step-ramp-step protocol predicted the maximal metabolic steady state ([Iannetta et al. 2020](https://doi.org/10.1249/MSS.0000000000002343)) | Single studies (n = 9, 10); narrative review |
| Heart rate zones | Take the heart rate of the ramp at the moment of each threshold, not at the corrected work rate, and expect it to drift up during a session | At the RCP it was within 2 ± 5 beats/min of the end of a 30-min bout at the maximal lactate steady state, and 13 to 15 beats/min lower at the corrected work rate ([Caen et al. 2021](https://doi.org/10.1007/s00421-021-04620-9)). Heart rate rose in every domain during constant exercise ([Zuccarelli et al. 2018](https://doi.org/10.1249/MSS.0000000000001612); [Teso et al. 2025](https://doi.org/10.3390/sports13020045)) | Single studies (n = 19, 17, 101); not tested at the GET |

See [ramp response time and constant work
rates](https://fmmattioni.github.io/whippr/dev/articles/ramp-mrt.md).

## Fat oxidation and Fatmax

|  | What to do | What the studies found | Evidence |
|----|----|----|----|
| Protocol | A step test with stages of 3 min or more, while RER is below 1 | Stages of 3 min and 35 W gave the same Fatmax as stages of 5 min ([Achten et al. 2002](https://doi.org/10.1097/00005768-200201000-00015)) | Single study (n = 18 and 7) |
| Which data | Average the last 60 s of each stage (`average_last = 60`) | The last 60 s was the most common window, in 39% of 112 studies ([Amaro-Gahete et al. 2019a](https://doi.org/10.1111/sms.13424)); windows of 30 to 120 s gave the same values with a polynomial fit ([Amaro-Gahete et al. 2019b](https://doi.org/10.1080/17461391.2019.1595160)) | Systematic review; single study (n = 151) |
| Intensity | Read fat oxidation above about 75% of V̇O_(2max) with care | Fat oxidation from gas exchange starts to deviate from isotope methods at about 75% of V̇O_(2max) ([Jeukendrup and Wallis 2005](https://doi.org/10.1055/s-2004-830512)) | Narrative review |
| Reliability | Expect Fatmax to vary from day to day | Within-participant coefficient of variation 21% for the peak fat oxidation and 26% for Fatmax ([Chrzanowski-Smith et al. 2020](https://doi.org/10.1007/s00421-020-04397-3)) | Single study (n = 97) |
| Crossover | Say which definition you used: 50% (the default) or 70% of the energy from carbohydrate | Brooks and Mercier defined the crossover as the intensity where carbohydrate predominates ([Brooks and Mercier 1994](https://doi.org/10.1152/jappl.1994.76.6.2253)); the Montpellier group uses 70%. Its day-to-day coefficient of variation was 9% on a treadmill ([Marzouki et al. 2014](https://doi.org/10.1016/j.scispo.2014.07.013)), 14 to 21% on a cycle ergometer ([Michallet et al. 2008](https://doi.org/10.1016/j.diabet.2008.04.004)) | Conceptual review; single studies (n = 12, 14) |
| Thresholds | Do not use Fatmax in place of the first threshold | Fatmax was 5.78% of V̇O_(2max) below the lactate or gas exchange threshold; they “should not be used interchangeably” ([Hogan et al. 2026](https://doi.org/10.1249/mss.0000000000004027)) | Meta-analysis (42 studies) |

See [fat and carbohydrate use, and
Fatmax](https://fmmattioni.github.io/whippr/dev/articles/fatmax.md).

## Resting metabolic rate

|  | What to do | What the studies found | Evidence |
|----|----|----|----|
| Preparation | Fast for 7 h, no caffeine for 4 h, no moderate or vigorous exercise for 12 to 48 h; rest 30 min lying, at 22 to 25 °C | The recommendations of the Academy of Nutrition and Dietetics, each with its grade ([Fullmer et al. 2015](https://doi.org/10.1016/j.jand.2015.04.003)) | Systematic review |
| Which data | Leave out the first 5 min, then take a 5-min window in which V̇O₂ and V̇CO₂ each vary by 10% or less ([`resting_metabolic_rate()`](https://fmmattioni.github.io/whippr/dev/reference/resting_metabolic_rate.md)) | The 5-min steady state with a coefficient of variation below 10% ([Compher et al. 2006](https://doi.org/10.1016/j.jada.2006.02.009)); 4 min may be enough ([Fullmer et al. 2015](https://doi.org/10.1016/j.jand.2015.04.003)) | Systematic reviews |
| Predicted value | Compare with Mifflin-St Jeor, and expect a measured value to differ from it | It predicted within 10% in 82% of nonobese and 70% of obese adults, the best of the equations compared ([Frankenfield et al. 2005](https://doi.org/10.1016/j.jada.2005.02.005)) | Systematic review |

## Lab tests

|  | What to do | What the studies found | Evidence |
|----|----|----|----|
| MAOD | About 10 submaximal bouts of 4 min between 30 and 90% of V̇O_(2max), the line through resting V̇O₂, and an exhausting bout of 2 to 3 min ([`maod()`](https://fmmattioni.github.io/whippr/dev/reference/maod.md)) | At least 10 submaximal points were needed ([Medbø et al. 1988](https://doi.org/10.1152/jappl.1988.64.1.50)); short bouts avoid the slow component, and the method may not be reliable for a single participant ([Noordhof et al. 2010](https://doi.org/10.2165/11530390-000000000-00000)) | Single study (n = 11); narrative review |
| EPOC | Give the resting V̇O₂ as the baseline and record until V̇O₂ is back to it: minutes after moderate exercise, about 20 min or more after heavy ([`epoc()`](https://fmmattioni.github.io/whippr/dev/reference/epoc.md)) | One exponential after moderate and heavy exercise, two after very heavy and severe ([Özyener et al. 2001](https://doi.org/10.1111/j.1469-7793.2001.t01-1-00891.x)); EPOC rises with intensity and duration ([Børsheim and Bahr 2003](https://doi.org/10.2165/00007256-200333140-00002)) | Single study (n = 6); narrative review |
| Two tests | Judge a change against the test-retest noise of your own lab (`incremental_compare(cv = ...)`) | The typical error of V̇O_(2max) was 2.5% in 13 athletes tested on consecutive days ([Knaier et al. 2019](https://doi.org/10.1249/MSS.0000000000001869)); the method is that of Hopkins ([2000](https://doi.org/10.2165/00007256-200030010-00001)) | Single study (n = 13); narrative review |
| V̇O₂ from heart rate | Only with a calibration of the same participant, within the heart rates of the calibration ([`vo2_from_heart_rate()`](https://fmmattioni.github.io/whippr/dev/reference/vo2_from_heart_rate.md)) | Even with a calibration, the exercise energy of single participants was 40% below to 19% above the measured value ([Ceesay et al. 1989](https://doi.org/10.1079/bjn19890107)); without one, 95% limits of agreement of -13 to +25 kJ/min ([Keytel et al. 2005](https://doi.org/10.1080/02640410470001730089)) | Single studies (n = 20, 17) |
| ACSM equations | Use them for teaching and planning, not as a measured value ([`acsm_vo2()`](https://fmmattioni.github.io/whippr/dev/reference/acsm_vo2.md)) | Walking and running were within about 4% over 1600 m ([Hall et al. 2004](https://doi.org/10.1249/01.mss.0000147584.87788.0e)); arm cycling differed by 28% in women ([Mookerjee et al. 2005](https://doi.org/10.1007/s00421-005-1397-1)) | Single studies (n = 24, 60) |

## Other indices

|  | What to do | What the studies found | Evidence |
|----|----|----|----|
| V̇_(E)/V̇CO₂ slope | Fit it on averages of 10 s or more, over the whole test in patients and up to the respiratory compensation point in healthy participants | Breath-by-breath data gave a lower slope than 10- to 60-s averages ([Arena et al. 2003](https://doi.org/10.1378/chest.124.2.720)). Use all exercise data in patients ([Guazzi et al. 2016](https://doi.org/10.1161/CIR.0000000000000406)); up to the compensation point for the reference values of healthy participants ([Sun et al. 2002](https://doi.org/10.1164/rccm.2202033)) | Guideline; single studies |
| Efficiency | Compute cycling efficiency only from stages with RER at or below 1 | Gross and delta efficiency need the energy from gas exchange, which is no longer valid above RER 1 ([Moseley and Jeukendrup 2001](https://doi.org/10.1097/00005768-200104000-00017)) | Single study |
| Running economy | Report the energy cost (kcal/kg/km), not only the oxygen cost | The energy cost rose across speeds while the oxygen cost did not, and should be the primary measure ([Shaw et al. 2014](https://doi.org/10.1249/MSS.0000000000000311)) | Single study (n = 172) |
| Reference values | Choose the reference values that match your test and population, and say which | There is no single ideal set of reference values ([Takken et al. 2019](https://doi.org/10.1080/14779072.2019.1627874)); whippr ships FRIEND ([Kaminsky et al. 2022](https://doi.org/10.1016/j.mayocp.2021.08.020)) | Systematic review |

See [other indices and reference
values](https://fmmattioni.github.io/whippr/dev/articles/test-indices.md).

## What to report

whippr returns the settings of each analysis with its result, so they
can go into the methods of a paper or a report:

- For kinetics: the number of transitions, and of visits when they were
  done on several days, how they were cleaned (`cleaning_sd`), what was
  fitted (`fit_data`, `fit_bin_average`), the window
  (`fit_phase_1_length`, the end of the fit), the model, and the 95%
  interval of each parameter.
  [`kinetics_checks()`](https://fmmattioni.github.io/whippr/dev/reference/kinetics_checks.md)
  lists what to mention if a check warned.
- For V̇O_(2max): the averaging (`averaging` column), whether there was a
  plateau and how it was tested, the test duration, and how the end of
  the test was set when the file holds the recovery.
- For any value read from the ramp: the method of
  [`incremental_mrt()`](https://fmmattioni.github.io/whippr/dev/reference/incremental_mrt.md)
  and of
  [`incremental_work_rate()`](https://fmmattioni.github.io/whippr/dev/reference/incremental_work_rate.md).

## References

Achten J, Gleeson M, Jeukendrup AE. Determination of the exercise
intensity that elicits maximal fat oxidation. Med Sci Sports Exerc.
2002;34(1):92-97.
[doi:10.1097/00005768-200201000-00015](https://doi.org/10.1097/00005768-200201000-00015)

Amaro-Gahete FJ, Sanchez-Delgado G, Alcantara JMA, et al. Impact of data
analysis methods for maximal fat oxidation estimation during exercise in
sedentary adults. Eur J Sport Sci. 2019;19(9):1230-1239.
[doi:10.1080/17461391.2019.1595160](https://doi.org/10.1080/17461391.2019.1595160)

Amaro-Gahete FJ, Sanchez-Delgado G, Jurado-Fasoli L, et al. Assessment
of maximal fat oxidation during exercise: a systematic review. Scand J
Med Sci Sports. 2019;29(7):910-921.
[doi:10.1111/sms.13424](https://doi.org/10.1111/sms.13424)

Arena R, Myers J, Aslam SS, Varughese EB, Peberdy MA. Technical
considerations related to the minute ventilation/carbon dioxide output
slope in patients with heart failure. Chest. 2003;124(2):720-727.
[doi:10.1378/chest.124.2.720](https://doi.org/10.1378/chest.124.2.720)

Benson AP, Bowen TS, Ferguson C, Murgatroyd SR, Rossiter HB. Data
collection, handling, and fitting strategies to optimize accuracy and
precision of oxygen uptake kinetics estimation from breath-by-breath
measurements. J Appl Physiol. 2017;123(1):227-242.
[doi:10.1152/japplphysiol.00988.2016](https://doi.org/10.1152/japplphysiol.00988.2016)

Bowen TS, Murgatroyd SR, Cannon DT, et al. A raised metabolic rate slows
pulmonary O₂ uptake kinetics on transition to moderate-intensity
exercise in humans independently of work rate. Exp Physiol.
2011;96(10):1049-1061.
[doi:10.1113/expphysiol.2011.058321](https://doi.org/10.1113/expphysiol.2011.058321)

Brittain CJ, Rossiter HB, Kowalchuk JM, Whipp BJ. Effect of prior
metabolic rate on the kinetics of oxygen uptake during
moderate-intensity exercise. Eur J Appl Physiol. 2001;86(2):125-134.
[doi:10.1007/s004210100514](https://doi.org/10.1007/s004210100514)

Brooks GA, Mercier J. Balance of carbohydrate and lipid utilization
during exercise: the “crossover” concept. J Appl Physiol.
1994;76(6):2253-2261.
[doi:10.1152/jappl.1994.76.6.2253](https://doi.org/10.1152/jappl.1994.76.6.2253)

Børsheim E, Bahr R. Effect of exercise intensity, duration and mode on
post-exercise oxygen consumption. Sports Med. 2003;33(14):1037-1060.
[doi:10.2165/00007256-200333140-00002](https://doi.org/10.2165/00007256-200333140-00002)

Burnley M, Doust JH, Jones AM. Time required for the restoration of
normal heavy exercise V̇O₂ kinetics following prior heavy exercise. J
Appl Physiol. 2006;101(5):1320-1327.
[doi:10.1152/japplphysiol.00475.2006](https://doi.org/10.1152/japplphysiol.00475.2006)

Caen K, Boone J, Bourgois JG, Colosio AL, Pogliaghi S. Translating ramp
V̇O₂ into constant power output: a novel strategy that minds the gap. Med
Sci Sports Exerc. 2020;52(9):2020-2028.
[doi:10.1249/MSS.0000000000002328](https://doi.org/10.1249/MSS.0000000000002328)

Caen K, Pogliaghi S, Lievens M, et al. Ramp vs. step tests: valid
alternatives to determine the maximal lactate steady-state intensity?
Eur J Appl Physiol. 2021;121(7):1899-1907.
[doi:10.1007/s00421-021-04620-9](https://doi.org/10.1007/s00421-021-04620-9)

Ceesay SM, Prentice AM, Day KC, et al. The use of heart rate monitoring
in the estimation of energy expenditure: a validation study using
indirect whole-body calorimetry. Br J Nutr. 1989;61(2):175-186.
[doi:10.1079/bjn19890107](https://doi.org/10.1079/bjn19890107)

Chrzanowski-Smith OJ, Edinburgh RM, Thomas MP, et al. The day-to-day
reliability of peak fat oxidation and FATMAX. Eur J Appl Physiol.
2020;120(8):1745-1759.
[doi:10.1007/s00421-020-04397-3](https://doi.org/10.1007/s00421-020-04397-3)

Compher C, Frankenfield D, Keim N, et al. Best practice methods to apply
to measurement of resting metabolic rate in adults: a systematic review.
J Am Diet Assoc. 2006;106(6):881-903.
[doi:10.1016/j.jada.2006.02.009](https://doi.org/10.1016/j.jada.2006.02.009)

Costa VAB, Midgley AW, Carroll S, et al. Is a verification phase useful
for confirming maximal oxygen uptake in apparently healthy adults? A
systematic review and meta-analysis. PLoS One. 2021;16(2):e0247057.
[doi:10.1371/journal.pone.0247057](https://doi.org/10.1371/journal.pone.0247057)

Frankenfield D, Roth-Yousey L, Compher C. Comparison of predictive
equations for resting metabolic rate in healthy nonobese and obese
adults: a systematic review. J Am Diet Assoc. 2005;105(5):775-789.
[doi:10.1016/j.jada.2005.02.005](https://doi.org/10.1016/j.jada.2005.02.005)

Fullmer S, Benson-Davies S, Earthman CP, et al. Evidence Analysis
Library review of best practices for performing indirect calorimetry in
healthy and non-critically ill individuals. J Acad Nutr Diet.
2015;115(9):1417-1446.e2.
[doi:10.1016/j.jand.2015.04.003](https://doi.org/10.1016/j.jand.2015.04.003)

Guazzi M, Arena R, Halle M, Piepoli MF, Myers J, Lavie CJ. 2016 focused
update: clinical recommendations for cardiopulmonary exercise testing
data assessment in specific patient populations. Circulation.
2016;133(24):e694-711.
[doi:10.1161/CIR.0000000000000406](https://doi.org/10.1161/CIR.0000000000000406)

Hall C, Figueroa A, Fernhall B, et al. Energy expenditure of walking and
running: comparison with prediction equations. Med Sci Sports Exerc.
2004;36(12):2128-2134.
[doi:10.1249/01.mss.0000147584.87788.0e](https://doi.org/10.1249/01.mss.0000147584.87788.0e)

Hogan C, Cross TJ, Tiong M, et al. The agreement between Fatmax and the
gas-exchange and blood lactate thresholds: a systematic review and
meta-analysis. Med Sci Sports Exerc. 2026;58(9):2145-2162.
[doi:10.1249/mss.0000000000004027](https://doi.org/10.1249/mss.0000000000004027)

Hopkins WG. Measures of reliability in sports medicine and science.
Sports Med. 2000;30(1):1-15.
[doi:10.2165/00007256-200030010-00001](https://doi.org/10.2165/00007256-200030010-00001)

Iannetta D, Inglis EC, Pogliaghi S, Murias JM, Keir DA. A
“step-ramp-step” protocol to identify the maximal metabolic steady
state. Med Sci Sports Exerc. 2020;52(9):2011-2019.
[doi:10.1249/MSS.0000000000002343](https://doi.org/10.1249/MSS.0000000000002343)

Iannetta D, Murias JM, Keir DA. A simple method to quantify the V̇O₂ mean
response time of ramp-incremental exercise. Med Sci Sports Exerc.
2019;51(5):1080-1086.
[doi:10.1249/MSS.0000000000001880](https://doi.org/10.1249/MSS.0000000000001880)

Jeukendrup AE, Wallis GA. Measurement of substrate oxidation during
exercise by means of gas exchange measurements. Int J Sports Med.
2005;26(Suppl 1):S28-S37.
[doi:10.1055/s-2004-830512](https://doi.org/10.1055/s-2004-830512)

Kaminsky LA, Arena R, Myers J, et al. Updated reference standards for
cardiorespiratory fitness measured with cardiopulmonary exercise
testing: data from the Fitness Registry and the Importance of Exercise
National Database (FRIEND). Mayo Clin Proc. 2022;97(2):285-293.
[doi:10.1016/j.mayocp.2021.08.020](https://doi.org/10.1016/j.mayocp.2021.08.020)

Keir DA, Iannetta D, Mattioni Maturana F, et al. Identification of
non-invasive exercise thresholds: methods, strategies, and an online
app. Sports Med. 2022;52(2):237-255.
[doi:10.1007/s40279-021-01581-z](https://doi.org/10.1007/s40279-021-01581-z)

Keir DA, Murias JM, Paterson DH, Kowalchuk JM. Breath-by-breath
pulmonary O₂ uptake kinetics: effect of data processing on confidence in
estimating model parameters. Exp Physiol. 2014;99(11):1511-1522.
[doi:10.1113/expphysiol.2014.080812](https://doi.org/10.1113/expphysiol.2014.080812)

Keir DA, Paterson DH, Kowalchuk JM, Murias JM. Using ramp-incremental
V̇O₂ responses for constant-intensity exercise selection. Appl Physiol
Nutr Metab. 2018;43(9):882-892.
[doi:10.1139/apnm-2017-0826](https://doi.org/10.1139/apnm-2017-0826)

Keytel L, Goedecke J, Noakes T, et al. Prediction of energy expenditure
from heart rate monitoring during submaximal exercise. J Sports Sci.
2005;23(3):289-297.
[doi:10.1080/02640410470001730089](https://doi.org/10.1080/02640410470001730089)

Knaier R, Niemeyer M, Wagner J, et al. Which cutoffs for secondary
V̇O_(2max) criteria are robust to diurnal variations? Med Sci Sports
Exerc. 2019;51(5):1006-1013.
[doi:10.1249/MSS.0000000000001869](https://doi.org/10.1249/MSS.0000000000001869)

Lamarra N, Whipp BJ, Ward SA, Wasserman K. Effect of interbreath
fluctuations on characterizing exercise gas exchange kinetics. J Appl
Physiol. 1987;62(5):2003-2012.
[doi:10.1152/jappl.1987.62.5.2003](https://doi.org/10.1152/jappl.1987.62.5.2003)

Martin-Rincon M, González-Henríquez JJ, Losa-Reyna J, et al. Impact of
data averaging strategies on V̇O_(2max) assessment: mathematical modeling
and reliability. Scand J Med Sci Sports. 2019;29(10):1473-1488.
[doi:10.1111/sms.13495](https://doi.org/10.1111/sms.13495)

Marzouki H, Farhani Z, Gmada N, et al. Relative and absolute reliability
of the crossover and maximum fat oxidation points during treadmill
running. Sci Sports. 2014;29(6):e107-e114.
[doi:10.1016/j.scispo.2014.07.013](https://doi.org/10.1016/j.scispo.2014.07.013)

Medbø JI, Mohn AC, Tabata I, et al. Anaerobic capacity determined by
maximal accumulated O₂ deficit. J Appl Physiol. 1988;64(1):50-60.
[doi:10.1152/jappl.1988.64.1.50](https://doi.org/10.1152/jappl.1988.64.1.50)

Michallet AS, Tonini J, Regnier J, et al. Methodological aspects of
crossover and maximum fat-oxidation rate point determination. Diabetes
Metab. 2008;34(5):514-523.
[doi:10.1016/j.diabet.2008.04.004](https://doi.org/10.1016/j.diabet.2008.04.004)

Midgley AW, Carroll S, Marchant D, McNaughton LR, Siegler J. Evaluation
of true maximal oxygen uptake based on a novel set of standardized
criteria. Appl Physiol Nutr Metab. 2009;34(2):115-123.
[doi:10.1139/H08-146](https://doi.org/10.1139/H08-146)

Mookerjee S, Surmacz C, Till M, et al. Validation of an equation for
predicting energy cost of arm ergometry in women. Eur J Appl Physiol.
2005;95(2-3):115-120.
[doi:10.1007/s00421-005-1397-1](https://doi.org/10.1007/s00421-005-1397-1)

Moseley L, Jeukendrup AE. The reliability of cycling efficiency. Med Sci
Sports Exerc. 2001;33(4):621-627.
[doi:10.1097/00005768-200104000-00017](https://doi.org/10.1097/00005768-200104000-00017)

Murgatroyd SR, Ferguson C, Ward SA, Whipp BJ, Rossiter HB. Pulmonary O₂
uptake kinetics as a determinant of high-intensity exercise tolerance in
humans. J Appl Physiol. 2011;110(6):1598-1606.
[doi:10.1152/japplphysiol.01092.2010](https://doi.org/10.1152/japplphysiol.01092.2010)

Niemeyer M, Bergmann TGJ, Beneke R. Oxygen uptake plateau: calculation
artifact or physiological reality? Eur J Appl Physiol.
2020;120(1):231-242.
[doi:10.1007/s00421-019-04267-7](https://doi.org/10.1007/s00421-019-04267-7)

Noordhof DA, de Koning JJ, Foster C. The maximal accumulated oxygen
deficit method: a valid and reliable measure of anaerobic capacity?
Sports Med. 2010;40(4):285-302.
[doi:10.2165/11530390-000000000-00000](https://doi.org/10.2165/11530390-000000000-00000)

Özyener F, Rossiter HB, Ward SA, Whipp BJ. Influence of exercise
intensity on the on- and off-transient kinetics of pulmonary oxygen
uptake in humans. J Physiol. 2001;533(3):891-902.
[doi:10.1111/j.1469-7793.2001.t01-1-00891.x](https://doi.org/10.1111/j.1469-7793.2001.t01-1-00891.x)

Poole DC, Jones AM. Measurement of the maximum oxygen uptake V̇O_(2max):
V̇O_(2peak) is no longer acceptable. J Appl Physiol.
2017;122(4):997-1002.
[doi:10.1152/japplphysiol.01063.2016](https://doi.org/10.1152/japplphysiol.01063.2016)

Poole DC, Wilkerson DP, Jones AM. Validity of criteria for establishing
maximal O₂ uptake during ramp exercise tests. Eur J Appl Physiol.
2008;102(4):403-410.
[doi:10.1007/s00421-007-0596-3](https://doi.org/10.1007/s00421-007-0596-3)

Robergs RA, Dwyer D, Astorino T. Recommendations for improved data
processing from expired gas analysis indirect calorimetry. Sports Med.
2010;40(2):95-111.
[doi:10.2165/11319670-000000000-00000](https://doi.org/10.2165/11319670-000000000-00000)

Rossiter HB, Ward SA, Kowalchuk JM, Howe FA, Griffiths JR, Whipp BJ.
Dynamic asymmetry of phosphocreatine concentration and O₂ uptake between
the on- and off-transients of moderate- and high-intensity exercise in
humans. J Physiol. 2002;541(3):991-1002.
[doi:10.1113/jphysiol.2001.012910](https://doi.org/10.1113/jphysiol.2001.012910)

Shaw AJ, Ingham SA, Folland JP. The valid measurement of running economy
in runners. Med Sci Sports Exerc. 2014;46(10):1968-1973.
[doi:10.1249/MSS.0000000000000311](https://doi.org/10.1249/MSS.0000000000000311)

Spencer MD, Murias JM, Lamb HP, Kowalchuk JM, Paterson DH. Are the
parameters of V̇O₂, heart rate and muscle deoxygenation kinetics affected
by serial moderate-intensity exercise transitions in a single day? Eur J
Appl Physiol. 2011;111(4):591-600.
[doi:10.1007/s00421-010-1653-x](https://doi.org/10.1007/s00421-010-1653-x)

Sun XG, Hansen JE, Garatachea N, Storer TW, Wasserman K. Ventilatory
efficiency during exercise in healthy subjects. Am J Respir Crit Care
Med. 2002;166(11):1443-1448.
[doi:10.1164/rccm.2202033](https://doi.org/10.1164/rccm.2202033)

Takken T, Mylius CF, Paap D, et al. Reference values for cardiopulmonary
exercise testing in healthy subjects - an updated systematic review.
Expert Rev Cardiovasc Ther. 2019;17(6):413-426.
[doi:10.1080/14779072.2019.1627874](https://doi.org/10.1080/14779072.2019.1627874)

Teso M, Colosio AL, Loi M, et al. Predicting heart rate slow component
dynamics: a model across exercise intensities, age, and sex. Sports.
2025;13(2):45.
[doi:10.3390/sports13020045](https://doi.org/10.3390/sports13020045)

Wagner J, Niemeyer M, Infanger D, et al. New data-based cutoffs for
maximal exercise criteria across the lifespan. Med Sci Sports Exerc.
2020;52(9):1915-1923.
[doi:10.1249/MSS.0000000000002344](https://doi.org/10.1249/MSS.0000000000002344)

Yoon BK, Kravitz L, Robergs R. V̇O_(2max), protocol duration, and the V̇O₂
plateau. Med Sci Sports Exerc. 2007;39(7):1186-1192.
[doi:10.1249/mss.0b13e318054e304](https://doi.org/10.1249/mss.0b13e318054e304)

Zuccarelli L, Porcelli S, Rasica L, et al. Comparison between slow
components of HR and V̇O₂ kinetics: functional significance. Med Sci
Sports Exerc. 2018;50(8):1649-1657.
[doi:10.1249/MSS.0000000000001612](https://doi.org/10.1249/MSS.0000000000001612)
