#' Simulate a VO2 response
#'
#' Simulates the breath-by-breath VO2 of cycling for any sequence of loads: a constant load, intervals, repeated
#' transitions, steps, a ramp, a step-ramp-step, a bout to exhaustion, a recovery. The simulated data hold VO2 and the
#' work rate, read by the VO2 functions of whippr (kinetics, VO2max, ramp tests, MAOD, EPOC) as a real file would be,
#' and the response without the breath-to-breath noise comes with them, so you can see what an analysis recovers and
#' what it misses. VCO2, ventilation and heart rate are not simulated. It is a teaching tool: the model is simple, and
#' its parameters are typical values, not those of one participant.
#'
#' @param duration The duration of each block of the exercise, in seconds. A block ends earlier, at exhaustion, when
#'   it is given a duration longer than it can last (see `w_prime` and `drift`).
#' @param work_rate The work rate at the start of each block, in W.
#' @param work_rate_end The work rate at the end of each block, in W, for a ramp. Default to `work_rate`: each block
#'   is a constant load.
#' @param body_mass Body mass, in kg. It sets the VO2 of cycling at 0 W. Default to `70`.
#' @param gain The rise in VO2 per watt in the moderate domain, in mL/min/W. A less efficient cyclist has a higher
#'   gain. Default to `10`.
#' @param unloaded The VO2 of cycling at 0 W, in mL/min. Default (`NULL`) is `5.89 * body_mass + 140`, measured in
#'   77 men aged 34 to 74 (Hansen et al., 1984).
#' @param time_delay,tau The time delay and the time constant of phase II, the rise of VO2 that reflects the muscles,
#'   in seconds. Defaults to `20` and `25`. The time delay is also the duration of phase I, in steps from unloaded
#'   cycling: 19 s (Whipp et al., 1982), 19.8 s (standard deviation 3.4; Benson et al., 2017) and 20 s (7) in young
#'   adults (Murias et al., 2011). The time constant is within the 20 to 30 s of healthy young adults in cycling
#'   (Poole and Jones, 2012; Benson et al., 2017).
#' @param phase1_fraction,phase1_tau Phase I, the first rise of VO2, which comes from more blood flowing through the
#'   lungs before the blood from the working muscles reaches them: the share of the moderate rise (`gain` times the
#'   change of work rate) that starts at once, and its time constant, in seconds. Defaults to `0.25` and `5`. In
#'   steps from unloaded cycling the share was 19% (Whipp et al., 1982), 25% (standard deviation 5.5, in 6 trained
#'   male cyclists; Benson et al., 2013) and 28% (Benson et al., 2017). `phase1_tau` is a choice of whippr: no time
#'   constant of phase I from unloaded cycling was found. From rest it averaged 0.5 s in steps to 50 W and 1.4 s to
#'   100 W, shorter than one breath (6 young men; Lador et al., 2006), and from unloaded cycling the rise is smoother
#'   (Whipp et al., 1982). `phase1_fraction = 0` gives the model without phase I.
#' @param work_rate_get The work rate at the gas exchange threshold, in W: above it a slow component adds to VO2.
#'   Default to `150`.
#' @param heavy_gain The rise in VO2 per watt above `work_rate_get` once the slow component is complete, in
#'   mL/min/W. Default to `14.2`, as in [incremental_work_rate()].
#' @param slow_delay,slow_tau The time delay and the time constant of the slow component, in seconds. Defaults to
#'   `150` and `170`, close to the means in heavy exercise of Özyener et al. (2001), 154 (standard deviation 55) and
#'   170 s.
#' @param work_rate_cp The critical power, the work rate above which VO2 does not settle (the boundary of the severe
#'   domain), in W: the slow component then rises until VO2 reaches `vo2max`, and the work that can be done above it
#'   is limited to `w_prime`. Default to `220`.
#' @param w_prime W', the work that can be done above `work_rate_cp`, in kJ: exhaustion comes when it is spent (Jones
#'   et al., 2010). Default to `20`: the means of three groups of healthy young adults in cycling were 14.6 kJ (8
#'   men; Poole et al., 1988), 19.5 kJ (9 men and 2 women; Hill et al., 2002) and 22.5 kJ (11 men; Black et al.,
#'   2017), and the single values of young adults lie between about 10 and 30 kJ (Poole et al., 2016, Figure 5).
#'   `Inf` switches exhaustion off.
#' @param vo2max The highest VO2, in mL/min. Default to `3500`.
#' @param drift,drift_start The slow drift of VO2 in long exercise: how fast VO2 rises at a constant work rate up to
#'   `work_rate_get`, in % per hour, and when the drift starts, in seconds from the start of the simulation. Defaults
#'   to `2` and `1200` (20 min). In the moderate domain VO2 rose by about 2.6% per hour from 20 min to the end at
#'   3.5 h (11 men; Black et al., 2017, read off their Figure 3A), by 5.5% from 30 to 180 min with water, about 2.2%
#'   per hour (16 trained cyclists and triathletes; Norte et al., 2026, Table 1), and by 3.4% from 15 to 120 min,
#'   about 1.9% per hour, a rise that was not significant (14 trained cyclists and triathletes; Stevenson et al.,
#'   2022). The drift starts once the slow component of the heavy domain has settled, within about 10 to 20 min
#'   (Burnley and Jones, 2007). It is faster in the heavy domain, and it can end the exercise (see Details). `drift =
#'   0` switches it off.
#' @param noise The standard deviation of the breath-to-breath fluctuations, in mL/min. Default to `70`: Benson et
#'   al. (2017) drew it from a mean of 68 mL/min, from 22 participants (Lamarra et al., 1987, found 70 to 109).
#' @param seed A number for the random numbers, so that the same call gives the same breaths. Default to `NULL`.
#'
#' @details
#' VO2 follows the work rate in two phases (Whipp et al., 1982), modelled as Benson et al. (2017, equation 1) did. A
#' share `phase1_fraction` of the move toward the steady state, `unloaded + gain * work_rate`, starts at once, with
#' the time constant `phase1_tau` (phase I). The rest starts after `time_delay` and moves with the time constant `tau`
#' (phase II; Whipp et al., 1981). Both phases follow every change of work rate: a step, each step of a step test, a
#' recovery. In a ramp they add up to one lag, the mean response time: `phase1_fraction * phase1_tau + (1 -
#' phase1_fraction) * (time_delay + tau)`, 35 s with the defaults. One exponential fitted from 20 s, after phase I,
#' still finds `tau`, but with a time delay of about 12 s, shorter than `time_delay`: the fitted curve starts from
#' the baseline, so it must start earlier to meet the data that phase I has already lifted. Above `work_rate_get` a
#' slow component is added: once the work
#' rate has stayed above `work_rate_get` for `slow_delay` seconds, it moves with `slow_tau` toward
#' `(heavy_gain - gain) * (work_rate - work_rate_get)`, so that VO2 settles later and higher than the moderate gain
#' predicts (Barstow and Molé, 1991). In bouts above the threshold shorter than `slow_delay`, such as short intervals,
#' this simple model gives no slow component, although VO2 may drift up over a session of intervals. Above
#' `work_rate_cp` it does not settle: it keeps the pace it starts with, and VO2 rises until `vo2max` (Poole et al.,
#' 1988). The fluctuations from breath to breath are independent and normal (Lamarra et al., 1987). Breathing quickens
#' with VO2, at `8 + 8 * VO2` breaths per minute with VO2 in L/min (Benson et al., 2017, from moderate exercise).
#'
#' @details # The drift of long exercise
#'
#' In long exercise VO2 creeps up at the same work rate: a little in the moderate domain, faster close to the
#' critical power (Black et al., 2017). From `drift_start`, VO2 is multiplied by `1 + D`, and D grows each second at a
#' rate set by the work rate of that second:
#'
#' * `drift` % per hour at or below `work_rate_get`;
#' * `drift * 2^(4 * x)` % per hour in the heavy domain, with `x = (work_rate - work_rate_get) / (work_rate_cp -
#'   work_rate_get)`: the rate doubles in each quarter of the heavy domain, up to 32% per hour at the critical power
#'   with the defaults. This curve is a choice of whippr, drawn through two measured values: about 4% per hour at a
#'   quarter of the heavy domain, where VO2 rose from 64 to 68% of VO2peak between 10-15 and 115-120 min, 3.6% per
#'   hour (16 trained men; Clark et al., 2019), and, at 83% of it, 9% per
#'   hour from 20 to 30 min and 27% per hour from 20 min to the end (11 men; Black et al., 2017, read off their
#'   Figure 3A);
#' * nothing above `work_rate_cp`, where W' ends the exercise.
#'
#' D never falls: in a recovery it keeps what it reached, and grows at the rate of the recovery work rate. How fast the
#' drift goes away after exercise is not known. When the drift takes VO2 to `vo2max` at or below the critical power,
#' exhaustion comes (see below). With the defaults, after 5 min at 20 W, a bout at 100 W gains 2% per hour and does
#' not end; at 219 W it ends after 45 min, at 210 W after 72 min, at 200 W after 2.1 h, at 190 W after 3.7 h and at
#' 180 W after 6.5 h; at 170 W and below VO2 does not reach `vo2max` in 10 h.
#'
#' @details # Exhaustion
#'
#' Above the critical power the work that can be done is a fixed amount, W' (`w_prime`): at a constant work rate the
#' time to exhaustion is `W' / (work rate - critical power)`, with W' in J (Jones et al., 2010; Poole et al., 2016).
#' With the defaults, 300 W last `20000 / (300 - 220)` = 250 s. In the simulation each second above `work_rate_cp`
#' draws the work done above it from W', and exhaustion comes when W' is spent. In a ramp this sets the peak work
#' rate. At or below the critical power, exhaustion comes when the drift of long exercise takes VO2 to `vo2max`.
#'
#' At exhaustion the block ends. The simulation moves on to the next block that stays at or below `work_rate_cp`,
#' for example a recovery, and it ends when there is none. A bout to exhaustion is therefore a block with a duration
#' longer than it can last. A message says when exhaustion came and why, and the result keeps the time and the work
#' rate (see `Value`).
#'
#' Below `work_rate_cp`, W' is restored by the gap to it in each second, up to its full size: 60 s at 50 W give back
#' `60 * (220 - 50)` = 10200 J. This is the straight-line rule of the critical power model for intermittent exercise
#' (Jones et al., 2010, equations 22 and 23). Jones et al. note that it has not been verified that W' is restored
#' along a straight line.
#'
#' @details # What the model leaves out
#'
#' * **The shape of phase I.** Its share and its time constant are the same at every change of work rate. Phase I is
#'   shorter from a loaded baseline, 15.9 s against 19.8 s from unloaded cycling in the simulations of Benson et al.
#'   (2017), and probably in recovery, where little is known of it (Özyener et al., 2001). From rest it is larger,
#'   39% of the rise against 19% from 0 W (Whipp et al., 1982), but the model has no rest.
#' * **The recovery of the slow component.** It falls with `slow_tau`, faster than the 460 to 539 s that Özyener et
#'   al. (2001) found after very heavy and severe exercise, and it gives a second component after heavy exercise,
#'   where they found one enough.
#' * **The time at VO2max before exhaustion.** Close to the critical power VO2 reaches `vo2max` early and stays
#'   there until exhaustion: with the defaults, for 10 min at 240 W and for 2.3 min at 300 W. In 11 adults, VO2max
#'   was held for 5 s to 5.3 min on average in bouts that lasted 2.2 to 9.3 min (Hill et al., 2002, Table 1).
#' * **The restoring of W'.** With the straight-line rule the whole W' is back after 100 s at 20 W, whatever was done
#'   before. No slower, curved model is used.
#' * **The shape of the drift.** It rises in a straight line from `drift_start`. Measured VO2 did not change from
#'   10-15 to 35-40 min in the heavy domain (Clark et al., 2019), was flat for an hour in the moderate domain (Black
#'   et al., 2017), and rose later: the line overstates the first hour and understates the third. From 30 to 180 min
#'   in the moderate domain, VO2 rose by 5.5% with water and by 2.1% with 120 g of carbohydrate per hour, a
#'   difference that was not significant (16 trained cyclists and triathletes; Norte et al., 2026). The drift also
#'   differs between participants; the model has one rate for everyone.
#' * **Priming.** A heavy bout changes the response to the next one: after 10 min of rest the amplitude of phase II
#'   rose from 2.42 to 2.53 L/min and the slow component fell from 0.44 to 0.21 L/min, with the same time constant,
#'   and the effect lasted up to 45 to 60 min (9 men; Burnley et al., 2006). The model keeps no memory of earlier
#'   exercise besides W' and the drift.
#' * **The thresholds do not move.** In reality the end-test power of a 3-min all-out test, an estimate of the
#'   critical power, fell by 9% after 2 h in the heavy domain with a placebo drink, but not with 60 g of carbohydrate
#'   per hour (Clark et al., 2019). The critical power fell by 15% after 3 h in the moderate domain with water and by
#'   4% with 120 g of carbohydrate per hour (Norte et al., 2026). The power at the first ventilatory threshold fell
#'   from 217 to 196 W after 2 h just below it (14 trained cyclists and triathletes; Stevenson et al., 2022). A long
#'   bout can therefore slide into the next domain.
#' * **The end of exercise below the critical power.** It comes only when VO2 reaches `vo2max`, later than measured.
#'   Black et al. (2017) set a heavy bout at 92% of the critical power, 83% of the way from the gas exchange threshold
#'   to it: it lasted 43.5 min (standard deviation 16.2; 20.5 to 67.4 min), and VO2 at the end was only 87% of
#'   VO2peak. At the same place in the heavy domain, 208 W, the defaults last 80 min. Heavy exercise can last up to
#'   3 to 4 h (Burnley and Jones, 2007), and exercise below the gas exchange threshold lasted 211 min (standard
#'   deviation 57; Black et al., 2017); in the model a bout at 170 W or below runs on for more than 10 h.
#'
#' @details # The defaults
#'
#' The defaults describe a fit young adult of 70 kg on a cycle ergometer: VO2 rises by 10 mL/min per watt (9.3 to
#' 10.3 in Hansen et al., 1984 and 1987), the gas exchange threshold is at 150 W (59% of VO2max), the critical power
#' at 220 W, and W' is 20 kJ. A ramp of 25 W/min from 20 W then ends at 349 W, so the critical power is 63% of the
#' peak work rate of the ramp: it was 64% (standard deviation 7) in the men of Black et al. (2017), in a ramp of 30
#' W/min. VO2 reaches `vo2max` about 2 min before the end of that ramp.
#'
#' @return a [tibble][tibble::tibble-package] read as a file would be by [read_data()], with the columns `t` (s),
#'   `work_rate` (W), `VO2` (the breaths, mL/min) and `VO2_noise_free` (the response without the breath-to-breath
#'   noise, mL/min). Its attribute `simulation` holds the parameters, the `protocol` as it was performed, and
#'   `exhaustion`: a data frame with the `time` (s) and the `work_rate` (W) of each exhaustion, without rows when there
#'   was none.
#'
#' @references
#' Benson, A. P., Grassi, B., & Rossiter, H. B. (2013). A validated model of oxygen uptake and circulatory dynamic
#' interactions at exercise onset in humans. Journal of Applied Physiology, 115(5), 743-755.
#' \doi{10.1152/japplphysiol.00184.2013}
#'
#' Benson, A. P., Bowen, T. S., Ferguson, C., Murgatroyd, S. R., & Rossiter, H. B. (2017). Data collection, handling,
#' and fitting strategies to optimize accuracy and precision of oxygen uptake kinetics estimation from
#' breath-by-breath measurements. Journal of Applied Physiology, 123(1), 227-242.
#' \doi{10.1152/japplphysiol.00988.2016}
#'
#' Barstow, T. J., & Molé, P. A. (1991). Linear and nonlinear characteristics of oxygen uptake kinetics during heavy
#' exercise. Journal of Applied Physiology, 71(6), 2099-2106. \doi{10.1152/jappl.1991.71.6.2099}
#'
#' Black, M. I., Jones, A. M., Blackwell, J. R., Bailey, S. J., Wylie, L. J., McDonagh, S. T. J., Thompson, C.,
#' Kelly, J., Sumners, P., Mileva, K. N., Bowtell, J. L., & Vanhatalo, A. (2017). Muscle metabolic and neuromuscular
#' determinants of fatigue during cycling in different exercise intensity domains. Journal of Applied Physiology,
#' 122(3), 446-459. \doi{10.1152/japplphysiol.00942.2016}
#'
#' Burnley, M., Doust, J. H., & Jones, A. M. (2006). Time required for the restoration of normal heavy exercise VO2
#' kinetics following prior heavy exercise. Journal of Applied Physiology, 101(5), 1320-1327.
#' \doi{10.1152/japplphysiol.00475.2006}
#'
#' Burnley, M., & Jones, A. M. (2007). Oxygen uptake kinetics as a determinant of sports performance. European
#' Journal of Sport Science, 7(2), 63-79. \doi{10.1080/17461390701456148}
#'
#' Clark, I. E., Vanhatalo, A., Thompson, C., Joseph, C., Black, M. I., Blackwell, J. R., Wylie, L. J., Tan, R.,
#' Bailey, S. J., Wilkins, B. W., Kirby, B. S., & Jones, A. M. (2019). Dynamics of the power-duration relationship
#' during prolonged endurance exercise and influence of carbohydrate ingestion. Journal of Applied Physiology, 127(3),
#' 726-736. \doi{10.1152/japplphysiol.00207.2019}
#'
#' Hansen, J. E., Sue, D. Y., & Wasserman, K. (1984). Predicted values for clinical exercise testing. American Review
#' of Respiratory Disease, 129(2 Pt 2), S49-S55. \doi{10.1164/arrd.1984.129.2P2.S49}
#'
#' Hansen, J. E., Sue, D. Y., Oren, A., & Wasserman, K. (1987). Relation of oxygen uptake to work rate in normal men
#' and men with circulatory disorders. American Journal of Cardiology, 59(6), 669-674.
#' \doi{10.1016/0002-9149(87)91190-8}
#'
#' Hill, D. W., Poole, D. C., & Smith, J. C. (2002). The relationship between power and the time to achieve VO2max.
#' Medicine & Science in Sports & Exercise, 34(4), 709-714. \doi{10.1097/00005768-200204000-00023}
#'
#' Jones, A. M., Vanhatalo, A., Burnley, M., Morton, R. H., & Poole, D. C. (2010). Critical power: implications for
#' determination of VO2max and exercise tolerance. Medicine & Science in Sports & Exercise, 42(10), 1876-1890.
#' \doi{10.1249/MSS.0b013e3181d9cf7f}
#'
#' Lador, F., Azabji Kenfack, M., Moia, C., Cautero, M., Morel, D. R., Capelli, C., & Ferretti, G. (2006).
#' Simultaneous determination of the kinetics of cardiac output, systemic O2 delivery, and lung O2 uptake at exercise
#' onset in men. American Journal of Physiology - Regulatory, Integrative and Comparative Physiology, 290(4),
#' R1071-R1079. \doi{10.1152/ajpregu.00366.2005}
#'
#' Lamarra, N., Whipp, B. J., Ward, S. A., & Wasserman, K. (1987). Effect of interbreath fluctuations on
#' characterizing exercise gas exchange kinetics. Journal of Applied Physiology, 62(5), 2003-2012.
#' \doi{10.1152/jappl.1987.62.5.2003}
#'
#' Murias, J. M., Spencer, M. D., Kowalchuk, J. M., & Paterson, D. H. (2011). Influence of phase I duration on phase
#' II VO2 kinetics parameter estimates in older and young adults. American Journal of Physiology - Regulatory,
#' Integrative and Comparative Physiology, 301(1), R218-R224. \doi{10.1152/ajpregu.00060.2011}
#'
#' Norte, B. R., Slinn, M. M., Johnson, K. O., Mahon, E., Shepherd, S. O., Strauss, J. A., & Louis, J. B. (2026).
#' Graded carbohydrate ingestion up to 120 g/h attenuates the reduction in critical power following 3 h of
#' moderate-intensity exercise in a dose-dependent manner. Scandinavian Journal of Medicine & Science in Sports,
#' 36(6), e70326.
#' \doi{10.1111/sms.70326}
#'
#' Özyener, F., Rossiter, H. B., Ward, S. A., & Whipp, B. J. (2001). Influence of exercise intensity on the on- and
#' off-transient kinetics of pulmonary oxygen uptake in humans. Journal of Physiology, 533(3), 891-902.
#' \doi{10.1111/j.1469-7793.2001.t01-1-00891.x}
#'
#' Poole, D. C., & Jones, A. M. (2012). Oxygen uptake kinetics. Comprehensive Physiology, 2(2), 933-996.
#' \doi{10.1002/cphy.c100072}
#'
#' Poole, D. C., Burnley, M., Vanhatalo, A., Rossiter, H. B., & Jones, A. M. (2016). Critical power: an important
#' fatigue threshold in exercise physiology. Medicine & Science in Sports & Exercise, 48(11), 2320-2334.
#' \doi{10.1249/MSS.0000000000000939}
#'
#' Poole, D. C., Ward, S. A., Gardner, G. W., & Whipp, B. J. (1988). Metabolic and respiratory profile of the upper
#' limit for prolonged exercise in man. Ergonomics, 31(9), 1265-1279. \doi{10.1080/00140138808966766}
#'
#' Stevenson, J. D., Kilding, A. E., Plews, D. J., & Maunder, E. (2022). Prolonged cycling reduces power output at the
#' moderate-to-heavy intensity transition. European Journal of Applied Physiology, 122(12), 2673-2682.
#' \doi{10.1007/s00421-022-05036-9}
#'
#' Whipp, B. J., Davis, J. A., Torres, F., & Wasserman, K. (1981). A test to determine parameters of aerobic function
#' during exercise. Journal of Applied Physiology, 50(1), 217-221. \doi{10.1152/jappl.1981.50.1.217}
#'
#' Whipp, B. J., Ward, S. A., Lamarra, N., Davis, J. A., & Wasserman, K. (1982). Parameters of ventilatory and gas
#' exchange dynamics during exercise. Journal of Applied Physiology, 52(6), 1506-1513.
#' \doi{10.1152/jappl.1982.52.6.1506}
#'
#' @export
#'
#' @examples
#' ## 6 minutes at 20 W, 10 minutes at 100 W (moderate), 6 minutes of recovery at 20 W
#' moderate <- simulate_vo2(duration = c(360, 600, 360), work_rate = c(20, 100, 20), seed = 1)
#'
#' ## the same at 200 W (heavy): VO2 keeps rising after 3 minutes, the slow component
#' heavy <- simulate_vo2(duration = c(360, 600, 360), work_rate = c(20, 200, 20), seed = 1)
#'
#' ## the same at 100 W for a less efficient cyclist: a higher VO2 for the same work rate
#' less_efficient <- simulate_vo2(
#'   duration = c(360, 600, 360), work_rate = c(20, 100, 20), gain = 11.5, seed = 1
#' )
#'
#' ## three 6-minute transitions from 20 to 100 W, for a kinetics analysis
#' transitions <- simulate_vo2(duration = rep(360, 6), work_rate = rep(c(20, 100), 3), seed = 1)
#'
#' ## 8 intervals of 1 minute at 300 W with 1 minute at 50 W, after a warm-up
#' intervals <- simulate_vo2(
#'   duration = c(600, rep(60, 16)), work_rate = c(100, rep(c(300, 50), 8)), seed = 1
#' )
#'
#' ## a step test: 3-minute steps of 30 W from 50 W
#' steps <- simulate_vo2(duration = rep(180, 8), work_rate = seq(50, 260, by = 30), seed = 1)
#'
#' ## a ramp of 25 W/min to exhaustion after 4 minutes at 20 W: given 20 minutes, it ends at 349 W
#' ramp <- simulate_vo2(
#'   duration = c(240, 1200), work_rate = c(20, 20), work_rate_end = c(20, 520), seed = 1
#' )
#' attr(ramp, "simulation")$exhaustion
#'
#' ## 5 minutes at 20 W, 300 W to exhaustion (after 250 s), and 10 minutes of recovery at 20 W
#' to_exhaustion <- simulate_vo2(duration = c(300, 3600, 600), work_rate = c(20, 300, 20), seed = 1)
#'
#' ## 4 hours at 210 W, just below the critical power: the drift of long exercise
#' ## takes VO2 to VO2max after 72 min
#' long <- simulate_vo2(duration = c(300, 14400), work_rate = c(20, 210), seed = 1)
#' attr(long, "simulation")$exhaustion
simulate_vo2 <- function(
  duration,
  work_rate,
  work_rate_end = work_rate,
  body_mass = 70,
  gain = 10,
  unloaded = NULL,
  time_delay = 20,
  tau = 25,
  phase1_fraction = 0.25,
  phase1_tau = 5,
  work_rate_get = 150,
  heavy_gain = 14.2,
  slow_delay = 150,
  slow_tau = 170,
  work_rate_cp = 220,
  w_prime = 20,
  vo2max = 3500,
  drift = 2,
  drift_start = 1200,
  noise = 70,
  seed = NULL
) {
  if (length(work_rate) != length(duration) || length(work_rate_end) != length(duration)) {
    stop("Give one `work_rate` (and `work_rate_end`) for each `duration`.", call. = FALSE)
  }
  if (any(duration <= 0)) stop("Each `duration` must be longer than 0 s.", call. = FALSE)
  if (!is.numeric(w_prime) || length(w_prime) != 1 || is.na(w_prime) || w_prime <= 0) {
    stop("`w_prime` must be one positive number, in kJ (`Inf` for no exhaustion).", call. = FALSE)
  }
  if (length(phase1_fraction) != 1 || !isTRUE(phase1_fraction >= 0 && phase1_fraction <= 1)) {
    stop("`phase1_fraction` must be one number from 0 to 1.", call. = FALSE)
  }
  if (length(drift) != 1 || !isTRUE(drift >= 0)) stop("`drift` must be one number of 0 or more.", call. = FALSE)
  if (is.null(unloaded)) unloaded <- 5.89 * body_mass + 140
  if (!is.null(seed)) {
    ## the random numbers of the session are left as they were
    if (exists(".Random.seed", globalenv())) {
      old_seed <- get(".Random.seed", globalenv())
      on.exit(assign(".Random.seed", old_seed, globalenv())) # nolint: object_name_linter.
    } else {
      on.exit(rm(".Random.seed", envir = globalenv()))
    }
    set.seed(seed)
  }

  ## the response is followed second by second, then read at the breaths
  step <- 1
  delayed <- function(x, delay) c(rep(x[1], min(length(x), round(delay / step))), x)[seq_along(x)]
  ## a first-order response to `target`, from its first value, with the time constant `tau`; the target is taken in
  ## the middle of each second, so that a ramp is followed without half a second of extra lag
  follow <- function(target, tau) {
    keep <- exp(-step / tau)
    middle <- (c(target[1], target[-length(target)]) + target) / 2
    as.numeric(stats::filter((1 - keep) * middle, keep, method = "recursive", init = target[1]))
  }
  ## exhaustion at or below the critical power comes from VO2, so it is found after the response: the blocks are then
  ## cut at that second and the response is followed again (what came before does not change)
  ends <- numeric()
  repeat {
    tolerated <- limit_of_tolerance(
      data.frame(duration, work_rate, work_rate_end), work_rate_cp, 1000 * w_prime, ends
    )
    blocks <- tolerated$blocks
    ## the corners of the protocol: the start and the end of each block, joined by straight lines
    start <- c(0, cumsum(blocks$duration)[-nrow(blocks)])
    protocol <- data.frame(
      time = c(rbind(start, start + blocks$duration)), work_rate = c(rbind(blocks$work_rate, blocks$work_rate_end))
    )
    time <- seq(min(protocol$time), max(protocol$time), by = step)
    ## between the last corner at or before each second and the next one; at a step, the later row counts
    k <- findInterval(time, protocol$time)
    after <- pmin(k + 1, nrow(protocol))
    span <- protocol$time[after] - protocol$time[k]
    share <- ifelse(span > 0, (time - protocol$time[k]) / span, 0)
    watts <- protocol$work_rate[k] + share * (protocol$work_rate[after] - protocol$work_rate[k])

    ## phase I: a share of the change starts at once, with a short time constant; phase II, the rest, after the time
    ## delay (Benson et al., 2017, equation 1, applied to every change of work rate)
    moderate <- unloaded + gain * watts
    fast <- follow(phase1_fraction * moderate, phase1_tau) +
      follow(delayed((1 - phase1_fraction) * moderate, time_delay), tau)
    ## the slow component starts once the work rate has stayed above the threshold for `slow_delay` seconds without
    ## a break, and falls from the moment it drops below (both components of the recovery start at the end of
    ## exercise; Özyener et al., 2001)
    ## shortcut: bouts above the threshold shorter than `slow_delay`, as in short intervals, get no slow component
    above_threshold <- watts > work_rate_get
    run <- stats::ave(as.numeric(above_threshold), cumsum(!above_threshold), FUN = cumsum) * step
    active <- run > slow_delay
    above <- delayed(watts, slow_delay)
    slow_target <- ifelse(active, (heavy_gain - gain) * pmax(above - work_rate_get, 0), 0)
    severe <- active & above > work_rate_cp
    slow <- numeric(length(time))
    slow[1] <- if (severe[1]) 0 else slow_target[1]
    for (i in seq_along(time)[-1]) {
      ## above the severe boundary the slow component does not slow down as it nears its target: it keeps rising at
      ## the pace it starts with, until VO2 reaches VO2max
      rise <- if (severe[i - 1]) slow_target[i - 1] else slow_target[i - 1] - slow[i - 1]
      slow[i] <- slow[i - 1] + rise * (1 - exp(-step / slow_tau))
      ## nothing builds up above VO2max, so that recovery starts from VO2max
      slow[i] <- max(0, min(slow[i], vo2max - fast[i]))
    }
    ## the drift of long exercise: from `drift_start`, VO2 is multiplied by 1 + D, and D grows by `drift` % per hour
    ## up to the threshold, twice as fast in each quarter of the heavy domain, and not at all above the critical
    ## power, where W' ends the exercise
    ## shortcut: the doubling is a curve of our own through about 4%/h at a quarter of the heavy domain (Clark et
    ## al., 2019) and 9 to 27%/h at 83% of it (Black et al., 2017)
    ## shortcut: D never falls, as how fast the drift goes back after exercise is not known
    heavy <- ifelse(watts > work_rate_get, (watts - work_rate_get) / (work_rate_cp - work_rate_get), 0)
    rate <- ifelse(watts > work_rate_cp, 0, drift * 2^(4 * heavy)) / 100 / 3600
    drifted <- cumsum(ifelse(time > drift_start, rate * step, 0))
    vo2 <- (fast + slow) * (1 + drifted)
    ## exhaustion at or below the critical power: the drift takes VO2 up to VO2max
    tired <- which(
      time > max(ends, -Inf) & watts <= work_rate_cp & drifted > 0 & vo2 >= vo2max & c(FALSE, diff(vo2) > 0)
    )[1]
    if (is.na(tired)) break
    ends <- c(ends, time[tired])
  }
  exhaustion <- tolerated$exhaustion
  for (i in seq_len(nrow(exhaustion))) {
    message(sprintf(
      "Exhaustion at %.0f s, at %.0f W: %s %s",
      exhaustion$time[i], exhaustion$work_rate[i],
      if (exhaustion$work_rate[i] > work_rate_cp) {
        sprintf("the work done above the critical power (%g W) reached W' (%g kJ).", work_rate_cp, w_prime)
      } else {
        sprintf("with the drift of long exercise, VO2 reached VO2max (%g mL/min).", vo2max)
      },
      if (exhaustion$time[i] < sum(blocks$duration)) {
        "The simulation goes on with the next block at or below the critical power."
      } else {
        "The simulation ends there."
      }
    ))
  }
  noise_free <- pmin(vo2, vo2max)

  ## each breath lasts 60 / (8 + 8 * VO2 in L/min) s (Benson et al., 2017)
  ## shortcut: give or take 20% at random, a spread of our own
  breaths <- min(time)
  while (utils::tail(breaths, 1) < max(time)) {
    now <- stats::approx(time, noise_free, xout = utils::tail(breaths, 1))$y
    breaths <- c(breaths, utils::tail(breaths, 1) + 60 / (8 + 8 * now / 1000) * stats::runif(1, 0.8, 1.2))
  }
  breaths <- breaths[breaths > min(time) & breaths <= max(time)]
  vo2_noise_free <- stats::approx(time, noise_free, xout = breaths)$y
  data <- tibble::tibble(
    t = round(breaths, 1),
    ## the work rate of the second the breath falls in
    work_rate = round(stats::approx(time, watts, xout = breaths, method = "constant")$y),
    VO2 = round(vo2_noise_free + stats::rnorm(length(breaths), 0, noise)),
    VO2_noise_free = round(vo2_noise_free, 1)
  )
  new_whippr_tibble(data, list(
    read_data = TRUE, data_status = "raw data", time_column = "t",
    units = c(t = "s", work_rate = "W", VO2 = "mL/min", VO2_noise_free = "mL/min"),
    simulation = list(
      protocol = protocol, body_mass = body_mass, gain = gain, unloaded = unloaded, time_delay = time_delay, tau = tau,
      phase1_fraction = phase1_fraction, phase1_tau = phase1_tau, work_rate_get = work_rate_get,
      heavy_gain = heavy_gain, slow_delay = slow_delay, slow_tau = slow_tau, work_rate_cp = work_rate_cp,
      w_prime = w_prime, vo2max = vo2max, drift = drift, drift_start = drift_start, noise = noise,
      exhaustion = exhaustion
    )
  ))
}

## The blocks as they can be performed, and when exhaustion came. Work above the critical power draws on W' at the
## rate of the gap to it, and exhaustion comes when W' is spent; work below it restores W' at the rate of the gap,
## up to its full size (Jones et al., 2010, equations 22 and 23). Exhaustion also comes at the times in `ends`, when
## simulate_vo2() found that the drift took VO2 to VO2max. At exhaustion the block ends, and the blocks that go above
## the critical power are skipped until one does not.
limit_of_tolerance <- function(blocks, work_rate_cp, w_prime, ends = numeric()) {
  left <- w_prime
  exhausted <- FALSE
  performed <- blocks[0, ]
  exhaustion <- data.frame(time = numeric(), work_rate = numeric())
  for (b in seq_len(nrow(blocks))) {
    block <- blocks[b, ]
    if (exhausted && max(block$work_rate, block$work_rate_end) > work_rate_cp) next
    elapsed <- sum(performed$duration)
    ## second by second, with the work rate in the middle of each second (the last one may be shorter)
    second <- seq_len(ceiling(block$duration))
    lasts <- pmin(second, block$duration) - second + 1
    slope <- (block$work_rate_end - block$work_rate) / block$duration
    watts <- block$work_rate + slope * (second - 1 + lasts / 2)
    balance <- Reduce(
      function(left, drawn) min(w_prime, left - drawn), (watts - work_rate_cp) * lasts, left, accumulate = TRUE
    )[-1]
    spent <- which(balance <= 0 & watts > work_rate_cp)[1]
    tired <- ends[ends > elapsed & ends <= elapsed + block$duration][1] - elapsed
    exhausted <- !is.na(spent) || !is.na(tired)
    if (exhausted) {
      block$duration <- min(spent, tired, block$duration, na.rm = TRUE)
      block$work_rate_end <- block$work_rate + slope * block$duration
      exhaustion[nrow(exhaustion) + 1, ] <- c(elapsed + block$duration, block$work_rate_end)
    }
    left <- max(balance[ceiling(block$duration)], 0)
    performed <- rbind(performed, block)
  }
  list(blocks = performed, exhaustion = exhaustion)
}
