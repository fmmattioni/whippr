## Reference values shipped with whippr. The numbers are typed here as printed in the papers, so that they
## can be checked against them; run this file from the package root to rebuild `data/`.

# FRIEND 2022 ---------------------------------------------------------------------------------------------
# Kaminsky, L. A., Arena, R., Myers, J., et al. (2022). Updated reference standards for cardiorespiratory
# fitness measured with cardiopulmonary exercise testing: data from the Fitness Registry and the Importance
# of Exercise National Database (FRIEND). Mayo Clinic Proceedings, 97(2), 285-293.
# Percentiles: Table 3 (page 6 of the PDF). n, mean and SD: Table 4 (page 7), the rows for RER >= 1.0, the
# criterion of Table 3. VO2peak in mL/kg/min. The rows were read from the text of the PDF by a script and
# checked against a second, independent transcription: all 252 percentiles and 28 sample sizes agree.
friend_rows <- "
mode      sex    age_group  n    mean sd   p10  p20  p30  p40  p50  p60  p70  p80  p90
  treadmill male   20-29  1278 45.2 11.8 28.6 35.2 40.0 43.6 46.5 49.0 51.9 54.5 58.6
  treadmill male   30-39  1473 40.0 11.8 24.9 29.8 33.5 37.0 39.7 43.4 46.4 50.0 55.5
  treadmill male   40-49  2119 35.8 10.8 22.1 26.7 29.7 32.4 35.3 37.9 40.9 45.2 50.8
  treadmill male   50-59  2082 30.2  9.7 18.6 22.2 24.5 26.9 29.2 31.8 34.3 38.3 43.4
  treadmill male   60-69  1663 25.4  8.3 15.8 18.5 20.7 22.8 24.6 26.5 28.7 32.0 37.1
  treadmill male   70-79   776 21.2  6.5 13.6 15.9 17.3 19.1 20.6 22.2 23.8 25.9 29.4
  treadmill male   80-89   173 17.9  3.9 12.9 14.8 16.1 16.6 17.6 18.4 20.0 21.4 22.8
  treadmill female 20-29  1142 36.3 10.2 22.5 27.2 30.8 34.0 36.6 39.0 41.8 44.8 49.0
  treadmill female 30-39  1043 29.5  9.0 18.6 21.9 24.2 26.4 28.3 31.0 33.6 37.0 42.1
  treadmill female 40-49  1372 26.6  8.1 17.2 19.7 21.8 23.9 25.7 27.7 30.0 33.0 37.8
  treadmill female 50-59  1457 23.8  6.6 16.5 18.5 20.1 21.5 22.9 24.6 26.3 28.4 32.4
  treadmill female 60-69  1045 20.0  5.5 13.4 15.4 17.0 18.3 19.6 20.9 22.4 24.3 27.3
  treadmill female 70-79   549 17.5  4.2 12.3 14.0 15.2 16.2 17.2 18.3 19.6 20.8 22.8
  treadmill female 80-89   106 15.9  4.8 11.4 12.6 13.7 14.7 15.4 16.0 17.3 18.4 20.8
  cycle     male   20-29   367 45.1 13.3 28.8 34.5 37.4 40.8 44.0 48.3 52.8 57.0 62.2
  cycle     male   30-39   251 32.4 12.8 19.1 22.6 25.7 27.9 30.2 31.6 35.5 39.0 50.5
  cycle     male   40-49   446 28.9  9.0 19.8 21.9 23.8 25.4 27.4 29.0 31.4 35.1 41.9
  cycle     male   50-59   601 26.2  8.8 17.2 20.2 22.0 23.1 24.5 26.3 28.4 31.6 37.1
  cycle     male   60-69   465 22.7  7.3 14.7 17.5 19.1 20.7 21.7 23.3 24.5 27.0 31.4
  cycle     male   70-79   257 18.9  6.4 11.0 14.7 16.0 17.1 18.3 19.4 20.6 22.6 26.2
  cycle     male   80-89    52 13.8  5.1  8.4  9.7 11.1 12.2 13.2 14.6 16.2 17.3 18.7
  cycle     female 20-29   411 32.0 10.6 18.8 21.9 25.6 28.9 31.6 34.3 37.5 40.9 46.0
  cycle     female 30-39   377 23.0  8.5 15.0 17.0 18.6 19.9 21.6 22.9 24.5 27.0 32.0
  cycle     female 40-49   674 20.0  6.0 13.7 15.4 16.6 17.9 18.8 20.3 21.8 23.5 27.3
  cycle     female 50-59  1115 17.6  4.5 13.0 14.3 15.2 16.1 16.9 17.8 18.9 20.4 22.4
  cycle     female 60-69   750 16.1  3.6 12.2 13.4 14.2 15.0 15.7 16.4 17.4 18.5 20.3
  cycle     female 70-79   308 14.4  3.0 10.7 12.0 12.9 13.6 14.5 15.0 15.9 16.8 18.0
  cycle     female 80-89    27 11.7  4.2  7.8  8.7  9.4 10.1 10.9 11.3 12.9 14.3 18.1
"
friend_reference <- utils::read.table(text = friend_rows, header = TRUE, stringsAsFactors = FALSE)
friend_reference <- tibble::as_tibble(friend_reference)

# Maunder 2018 --------------------------------------------------------------------------------------------
# Maunder, E., Plews, D. J., & Kilding, A. E. (2018). Contextualising maximal fat oxidation during exercise:
# determinants and normative values. Frontiers in Physiology, 9, 599. Tables 1 and 2 (page 7): cycle
# ergometer, after an overnight fast. MFO in g/min, Fatmax in % of VO2max.
fatmax_rows <- "
measure population                              sex     n   mean sd   p20  p40  p60  p80
mfo     'endurance-trained, lean'               male    201 0.53 0.16 0.40 0.49 0.58 0.67
mfo     'recreationally active, lean'           male    105 0.46 0.14 0.34 0.42 0.49 0.58
mfo     'recreationally active, lean'           female  68  0.35 0.12 0.25 0.32 0.38 0.45
mfo     'overweight or obese'                   male    193 0.28 0.14 0.16 0.24 0.31 0.39
mfo     'overweight or obese'                   female  144 0.16 0.05 0.12 0.15 0.17 0.20
fatmax  'endurance-trained, lean'               male    201 56   8    49   54   58   63
fatmax  'recreationally active, lean'           male    67  51   8    44   48   53   58
fatmax  'recreationally active, lean'           female  38  50   10   41   47   52   58
fatmax  'overweight or obese'                   male    190 43   18   28   38   47   57
fatmax  'overweight or obese'                   female  27  61   10   52   58   64   70
"
fatmax_reference <- tibble::as_tibble(utils::read.table(text = fatmax_rows, header = TRUE, stringsAsFactors = FALSE))

save(friend_reference, file = "data/friend_reference.rda", compress = "xz", version = 2)
save(fatmax_reference, file = "data/fatmax_reference.rda", compress = "xz", version = 2)
