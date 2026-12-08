write_file <- function(lines, extension = ".csv") {
  path <- tempfile(fileext = extension)
  writeLines(lines, path)
  path
}

test_that("the example files are read without warnings", {
  expect_silent(df <- read_data(system.file("example_cosmed.xlsx", package = "whippr")))
  expect_s3_class(df, "whippr")
  expect_equal(attr(df, "time_column"), "t")
  expect_equal(attr(df, "units")[c("t", "VO2", "HR")], c(t = "s", VO2 = "ml/min", HR = "bpm"))
  expect_equal(attr(df, "read_report")$time, "clock")

  # environment data sit beside the table
  ramp <- read_data(system.file("ramp_cosmed.xlsx", package = "whippr"))
  metadata <- attr(ramp, "metadata")
  expect_equal(metadata$field, c("pressure", "temperature", "humidity"))
  expect_equal(metadata$unit, c("mmHg", "degrees C", "%"))
})

test_that("a text file with participant data, units and odd values is read", {
  path <- write_file(c(
    "Name:,Test Person,,,",
    "Sex:,M,,,",
    "Height (cm):,180,,,",
    "Weight:,75.5 kg,,,",
    "Temperature,21.5,C,,",
    "Age:,,Protocol:,ramp,",
    ",,,,",
    "t,VO2,VCO2,HR,Marker",
    "s,ml/min,ml/min,bpm,",
    "5,1000,800,100,",
    "10,1100,'>.39',-,",
    "15,1200,900,n/a,",
    "20,1250,950,err,",
    "25,1300,1000,105,",
    "30,1350,1050,106,"
  ))
  df <- read_data(path)

  # the empty column is left out
  expect_named(df, c("t", "VO2", "VCO2", "HR"))
  expect_equal(df$t, seq(5, 30, 5))
  expect_equal(df$VCO2[2], 0.39)
  expect_equal(df$HR, c(100, NA, NA, NA, 105, 106))
  expect_match(attr(df, "read_report")$notes, "Not read as numbers and set to NA: err.", fixed = TRUE)
  expect_equal(attr(df, "units"), c(t = "s", VO2 = "ml/min", VCO2 = "ml/min", HR = "bpm"))

  metadata <- attr(df, "metadata")
  expect_equal(metadata$field, c("last_name", "sex", "height", "weight", "temperature", "protocol"))
  expect_equal(metadata$value, c("Test Person", "M", "180", "75.5", "21.5", "ramp"))
  expect_equal(metadata$unit, c(NA, NA, "cm", "kg", "C", NA))
})

test_that("semicolons, decimal commas and clock times are read", {
  path <- write_file(c(
    "Time;VO2;VCO2;RER",
    "0:10 min;1,25;1,00;0,80",
    "0:20 min;1,30;1,05;0,81",
    "0:30 min;1,35;1,10;0,81",
    "0:40 min;1,40;1,15;0,82",
    "0:50 min;1,45;1,20;0,83",
    "1:00 min;1,50;1,25;0,83"
  ), extension = ".txt")
  df <- read_data(path)

  expect_equal(df$Time, seq(10, 60, 10))
  expect_equal(df$VO2[1:2], c(1.25, 1.30))
})

test_that("pages are joined, events are kept and time is made cumulative", {
  page <- function(header, units, values) {
    times <- c("00:10", "00:20", "00:30", "00:40", "00:50", "01:00", "01:00", "00:10", "00:20", "00:30")
    rows <- paste(times, values, sep = "\t")
    rows[7] <- "01:00\tLoad"
    c("Last Name:\t", "First Name:\t", "", "", "", "", header, units, rows)
  }
  path <- write_file(c(
    page("t-ph\tVO2\tVCO2\tHR", "min\tml/min\tml/min\t1/min", "500\t400\t80"),
    "",
    page("t-ph\tVE\tBF\tRER", "min\tL/min\t1/min\t", "20\t15\t0.80")
  ), extension = ".XLS")
  df <- read_data(path)

  expect_named(df, c("t-ph", "VO2", "VCO2", "HR", "VE", "BF", "RER"))
  expect_equal(df[["t-ph"]], seq(10, 90, 10))
  expect_equal(attr(df, "events"), data.frame(time = 60, label = "Load"))
  expect_match(attr(df, "read_report")$notes, "joined|cumulative")
})

test_that("names over several rows, gas conditions and repeated names are handled", {
  path <- write_file(c(
    "POWER,TIME,VO2,VO2,VE/,HR",
    "OUTPUT,,STPD,,VO2,",
    "W,min,L/min,ml/kg/min,,bpm",
    "------,------,------,------,------,------",
    "20,0.25,1.0,13,25,90",
    "20,0.50,1.1,14,25,92",
    "40,0.75,1.2,15,26,95",
    "40,1.00,1.3,16,26,97",
    "60,1.25,1.4,17,27,99",
    "60,1.50,1.5,18,27,101"
  ))
  df <- read_data(path)

  # time comes first even when it is not the first column of the file
  expect_named(df, c("TIME", "POWER OUTPUT", "VO2 (L/min STPD)", "VO2 (ml/kg/min)", "VE/VO2", "HR"))
  expect_equal(df$TIME, seq(15, 90, 15))
  expect_equal(df[["POWER OUTPUT"]], c(20, 20, 40, 40, 60, 60))
  expect_equal(attr(df, "read_report")$time, "minutes")
})

test_that("a header between a summary and the data is found", {
  path <- write_file(c(
    "733,2021100000,10/22/2021,18:21:47,XX,1,45,177,89.2",
    "733,Rest,,,5.6,498,409,0.8,76",
    "733,WmUp,,,9.4,841,643,0.8,95",
    "733,AT,,,,,,,",
    "733,Peak,2145,2175,40.4,3600,3718,1,188",
    ",,time(sec),time(sec),VO2/W,VO2,VCO2,R,HR",
    "733,Rest,60,60,6,531,491,0.9,80",
    "733,Rest,120,120,4.4,396,313,0.8,79",
    "733,Rest,180,180,4.9,433,338,0.8,76",
    "30,Exec,240,60,8,800,700,0.9,90",
    "50,Exec,300,120,10,1000,900,0.9,100",
    "70,Exec,360,180,12,1200,1100,0.9,110"
  ))
  df <- read_data(path)

  # of the two time columns, the one that runs through the whole test is the time
  expect_named(df, c("time(sec)", "V1", "V2", "time(sec)_1", "VO2/W", "VO2", "VCO2", "R", "HR"))
  expect_equal(df[["time(sec)"]], seq(60, 360, 60))
  expect_equal(df$V2, rep(c("Rest", "Exec"), each = 3))
  expect_equal(df$VO2, c(531, 396, 433, 800, 1000, 1200))
})

test_that("the time and work rate columns can be chosen", {
  path <- write_file(c(
    "SEC,TIME,VO2,Load",
    "15,0:18,1000,50",
    "30,0:33,1100,50",
    "45,0:48,1200,75",
    "60,1:03,1300,75",
    "75,1:18,1400,100"
  ))

  expect_equal(read_data(path)$SEC, seq(15, 75, 15))

  df <- read_data(path, time_column = "TIME", work_rate_column = "Load")
  expect_named(df, c("TIME", "SEC", "VO2", "work_rate"))
  expect_equal(df$TIME, c(18, 33, 48, 63, 78))

  expect_error(read_data(path, time_column = "Zeit"), "was not found")
  expect_error(read_data(path, work_rate_column = "Power"), "does not exist")
})

test_that("time is read in seconds from every format", {
  seconds <- function(x, unit = NA, name = "t") time_to_seconds(x, unit, name)$seconds

  expect_equal(seconds(c("0:17", "1:03")), c(17, 63))
  expect_equal(seconds(c("00:00:04,8", "01:02:03.5")), c(4.8, 3723.5))
  # Excel stores time as a fraction of a day
  expect_equal(seconds(c("1.1574074074074073E-5", "2.3148148148148147E-5"), "s"), c(1, 2))
  expect_equal(seconds(c("0.5", "1", "1.5"), "min"), c(30, 60, 90))
  # minutes and seconds typed as hours and minutes
  expect_equal(seconds(c("0.5", "1.0", "1.5"), "min:sec"), c(720, 1440, 2160))
  expect_equal(seconds(c("5", "10", "15"), "s"), c(5, 10, 15))
  expect_equal(cumulative_time(c(10, 20, 60, 10, 20)), c(10, 20, 60, 70, 80))
})

test_that("a file without a table or a missing file gives a clear error", {
  expect_error(read_data(write_file(c("just some text", "and more text"))), "No data table was found")
  expect_error(read_data("does-not-exist.xlsx"), "does not exist")
  expect_error(read_data(system.file("example_cosmed.xlsx", package = "whippr"), sheet = "Results"), "was not found")
})

test_that("text encodings are handled", {
  text <- paste(c(
    "Größe:;180 cm;;",
    "t;VO2;VCO2;HR",
    paste(seq(5, 30, 5), 1000, 800, 100, sep = ";")
  ), collapse = "\n")
  utf8 <- charToRaw(enc2utf8(text))
  contents <- list(
    utf8 = utf8,
    utf8_with_bom = c(as.raw(c(0xef, 0xbb, 0xbf)), utf8),
    latin1 = iconv(text, "UTF-8", "latin1", toRaw = TRUE)[[1]],
    utf16 = c(as.raw(c(0xff, 0xfe)), iconv(text, "UTF-8", "UTF-16LE", toRaw = TRUE)[[1]])
  )

  for (bytes in contents) {
    path <- tempfile(fileext = ".csv")
    writeBin(bytes, path)
    df <- read_data(path)

    expect_named(df, c("t", "VO2", "VCO2", "HR"))
    expect_equal(df$t, seq(5, 30, 5))
    expect_equal(
      attr(df, "metadata")[, c("field", "value", "unit")], data.frame(field = "height", value = "180", unit = "cm")
    )
  }
})

test_that("a table without names is read, with the first column as time", {
  df <- read_data(write_file(paste(seq(5, 30, 5), 1000, 800, sep = ",")))
  expect_named(df, c("V1", "V2", "V3"))
  expect_equal(attr(df, "time_column"), "V1")
})

test_that("dates and times stored by Excel as numbers are written out", {
  expect_equal(excel_date_time("test_date", "44491"), "2021-10-22")
  expect_equal(excel_date_time("test_time", "0.5"), "12:00:00")
  expect_equal(excel_date_time("weight", "70.099999999999994"), "70.1")
  expect_equal(excel_date_time("test_date", "22.10.2021"), "22.10.2021")
})

test_that("events listed below the table are read, in seconds", {
  path <- write_file(c(
    "TIME,VO2,VCO2,HR",
    "min,L/min,L/min,bpm",
    "0.25,1.0,0.8,90",
    "0.50,1.1,0.9,92",
    "0.75,1.2,1.0,95",
    "1.00,1.3,1.1,97",
    "1.25,1.4,1.2,99",
    "1.50,1.5,1.3,101",
    ",,,",
    "Max VO2,1.5,L/min,",
    ",,,",
    "Events,,,",
    "0.5,Start Exercise,,",
    "1.25,RPE 6,,",
    ",,,",
    "Summary,,,"
  ))
  df <- read_data(path)

  expect_equal(nrow(df), 6)
  expect_equal(attr(df, "events"), data.frame(time = c(30, 75), label = c("Start Exercise", "RPE 6")))
})

test_that("room conditions given for every row are added to the metadata", {
  rows <- paste(
    seq(5, 30, 5), 1000, 800, c(21.4, 21.5, 21.5, 21.5, 21.6, 21.6), 40, 750, c(120, 130, 150, 160, 170, 180), sep = ","
  )
  header <- c("t,VO2,VCO2,Amb. Temp.,Device Temp.,PB,BP", "s,ml/min,ml/min,C,C,mmHg,mmHg")

  metadata <- attr(read_data(write_file(c(header, rows))), "metadata")
  expect_equal(metadata$field, c("temperature", "pressure"))
  expect_equal(metadata$value, c("21.5", "750"))
  expect_equal(metadata$unit, c("C", "mmHg"))
  expect_equal(metadata$label, c("Amb. Temp.", "PB"))

  # what is written beside the table comes first
  metadata <- attr(read_data(write_file(c("Barometric Pressure (mmHg):,760,,,,,", ",,,,,,", header, rows))), "metadata")
  expect_equal(metadata$value[metadata$field == "pressure"], "760")

  # a column that changes during the test is not a condition of the room
  blood_pressure <- sub("PB,BP", "Load,BP", header)
  metadata <- attr(read_data(write_file(c(blood_pressure, rows))), "metadata")
  expect_equal(metadata$field, "temperature")
})

test_that("a csv written by write.csv() with only the time and one signal is read", {
  path <- tempfile(fileext = ".csv")
  utils::write.csv(data.frame(t = seq(0, 60, 3), VO2 = 1000 + seq(0, 60, 3)), path, row.names = FALSE)
  df <- read_data(path)
  expect_named(df, c("t", "VO2"))
  expect_equal(nrow(df), 21)
  expect_equal(df$VO2[2], 1003)
})

test_that("an ID beside the table is a value, not a unit", {
  rows <- paste(seq(5, 30, 5), 1000, 800, 120, sep = ";")
  metadata <- attr(read_data(write_file(c("ID;S01", "Age;30", "", "t;VO2;VCO2;HR", rows))), "metadata")
  expect_equal(metadata$value[metadata$field == "id"], "S01")
})

test_that("the time column is found from its values when its name says nothing", {
  set.seed(1)
  path <- tempfile(fileext = ".csv")
  breaths <- data.frame(
    T = round(21 + stats::rnorm(40, 0, 0.2), 1), Elapsed = round(cumsum(stats::runif(40, 2, 4)), 1),
    VO2 = round(1000 + stats::rnorm(40, 0, 50)), VCO2 = round(900 + stats::rnorm(40, 0, 50))
  )
  utils::write.csv(breaths, path, row.names = FALSE)
  df <- read_data(path)
  # `T`, a temperature, does not rise through the test: `Elapsed` does
  expect_equal(attr(df, "time_column"), "Elapsed")
  expect_equal(names(df)[1], "Elapsed")
  expect_match(attr(df, "read_report")$notes, "`Elapsed` was taken as the time", all = FALSE)
  # and `T` keeps its values: it is not turned into seconds
  expect_equal(df$T, breaths$T)
  expect_false(identical(attr(df, "units")[["T"]], "s"))

  # a column named as a time and rising is taken without a note
  names(breaths)[2] <- "Time"
  utils::write.csv(breaths, path, row.names = FALSE)
  df <- read_data(path)
  expect_equal(attr(df, "time_column"), "Time")
  expect_false(any(grepl("was taken as the time", attr(df, "read_report")$notes)))
})

test_that("the metadata of the file are printed above the data", {
  df <- read_data(system.file("example_cosmed.xlsx", package = "whippr"))
  expect_output(print(df, n = 1), "# Metadata: temperature 21 .*C, pressure 666 mmHg")
})

test_that("a summary without the time column prints as a plain table", {
  df <- read_data(system.file("example_cosmed.xlsx", package = "whippr"))
  counted <- df[, c("VO2", "VCO2")]
  expect_false(any(grepl("Time column", capture.output(print(counted)))))
})

test_that("a clock in whole seconds that repeats seconds with fast breathing stays the time column", {
  set.seed(2)
  path <- tempfile(fileext = ".csv")
  seconds <- floor(cumsum(stats::runif(400, 0.6, 1.1)))
  clock <- sprintf("%02d:%02d", seconds %/% 60, seconds %% 60)
  breaths <- data.frame(
    t = clock, VO2 = round(stats::rnorm(400, 3000, 100)), VCO2 = round(stats::rnorm(400, 3200, 100)),
    EEtot = round(cumsum(stats::runif(400, 0.03, 0.06)), 3)
  )
  expect_gt(mean(diff(seconds) == 0), 0.1)
  utils::write.csv(breaths, path, row.names = FALSE)
  df <- read_data(path)
  expect_equal(attr(df, "time_column"), "t")
  expect_equal(df$EEtot, breaths$EEtot)
})

test_that("a decimal comma in every field does not make the comma the delimiter", {
  values <- c("2,50", "1,36", "1,09")
  for (delimiter in c(";", "\t")) {
    rows <- vapply(0:9, function(i) {
      paste(sprintf("%.2f", c(2.5 + 3 * i, 1.36 + i / 100, 1.09)), collapse = delimiter)
    }, character(1))
    df <- read_data(write_file(c(paste("t", "VO2", "VCO2", sep = delimiter), chartr(".", ",", rows)), ".txt"))
    expect_named(df, c("t", "VO2", "VCO2"))
    expect_equal(df$t, 2.5 + 3 * 0:9)
    expect_equal(df$VO2[1:2], c(1.36, 1.37))
  }
})

test_that("a delimiter inside quotes does not split the field", {
  path <- tempfile(fileext = ".csv")
  breaths <- data.frame(t = seq(5, 50, 5), Marker = "", VO2 = 1001:1010, VCO2 = 901:910)
  breaths$Marker[3] <- "Load, 100 W"
  names(breaths)[3] <- "VO2 (ml/min, STPD)"
  utils::write.csv(breaths, path, row.names = FALSE)
  df <- read_data(path)

  expect_named(df, c("t", "Marker", "VO2 (ml/min, STPD)", "VCO2"))
  expect_equal(df$Marker[3], "Load, 100 W")
  expect_equal(df[["VO2 (ml/min, STPD)"]], 1001:1010)
  expect_equal(df$VCO2, 901:910)
})

test_that("commas between thousands are not read as decimal commas", {
  vo2 <- round(seq(600, 2400, length.out = 10))
  rows <- paste(seq(5, 50, 5), formatC(vo2, format = "d", big.mark = ","), 800, sep = "\t")
  df <- read_data(write_file(c("t\tVO2\tVCO2", rows), ".txt"))
  expect_equal(df$VO2, vo2)
  expect_match(attr(df, "read_report")$notes, "thousands: VO2", all = FALSE)
})

test_that("units in parentheses or brackets are read, and times in minutes or milliseconds become seconds", {
  minutes <- seq(0.25, 2.5, 0.25)
  table <- function(units, time = minutes) c("Time,VO2,VCO2,HR", units, paste(time, 1.2, 1.0, 120, sep = ","))

  df <- read_data(write_file(table("(min),(l/min),(l/min),(bpm)")))
  expect_equal(df$Time, minutes * 60)
  expect_equal(attr(df, "units")[["VO2"]], "l/min")
  expect_true(in_litres(df, "VO2"))

  expect_equal(read_data(write_file(table("[min],[l/min],[l/min],[bpm]")))$Time, minutes * 60)
  for (unit in c("mins", "min.", "minutes")) {
    expect_equal(read_data(write_file(table(paste0(unit, ",l/min,l/min,bpm"))))$Time, minutes * 60)
  }
  expect_equal(read_data(write_file(table("ms,l/min,l/min,bpm", time = minutes * 60000)))$Time, minutes * 60)
})

test_that("events after a restart of the time are in the cumulative time", {
  times <- sprintf("00:%02d", rep(seq(10, 60, 10), 2))
  rows <- append(paste(times, 501:512, 400, 80, sep = "\t"), "00:30\tRPE 15", after = 9)
  df <- read_data(write_file(c("t-ph\tVO2\tVCO2\tHR", "min\tml/min\tml/min\t1/min", rows), ".txt"))

  expect_equal(df[["t-ph"]], seq(10, 120, 10))
  expect_equal(attr(df, "events"), data.frame(time = 90, label = "RPE 15"))

  # a drop that is not a restart leaves the time as it is
  dropped <- c(seq(100, 600, 50), seq(570, 900, 50))
  df <- read_data(write_file(c("t,VO2,VCO2", paste(dropped, 1000, 800, sep = ","))))
  expect_equal(df$t, dropped)
  expect_false(any(grepl("restarted", attr(df, "read_report")$notes)))
})

test_that("a file without a time column gives a clear error", {
  rows <- paste("rest", rep(c(301, 305, 299, 310), 5), rep(c(251, 260, 249, 255), 5), 70, sep = ",")
  expect_error(read_data(write_file(c("Phase,VO2,VCO2,HR", rows))), "No time column")
  expect_error(read_data(write_file(c("Phase,VO2,VCO2,HR", rows)), time_column = "Phase"), "holds no time")
  # numbers that do not rise are not taken as the time
  expect_error(read_data(write_file(c("VO2,VCO2,HR", sub("^rest,", "", rows)))), "No time column")
})

test_that("a time without a unit is read as minutes only when breaths are less than half a unit apart", {
  set.seed(3)
  seconds <- round(cumsum(stats::runif(150, 0.6, 1.1)), 2)
  rows <- paste(seconds, 3000, 3100, sep = ",")
  expect_equal(read_data(write_file(c("t,VO2,VCO2", rows)))$t, seconds)

  minutes <- round(seconds / 60, 4)
  df <- read_data(write_file(c("t,VO2,VCO2", paste(minutes, 3000, 3100, sep = ","))))
  expect_equal(df$t, round(minutes * 60, 3))
  expect_equal(attr(df, "read_report")$time, "minutes (guessed from the values)")
})
