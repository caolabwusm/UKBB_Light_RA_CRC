library(tidyverse)
library(lubridate)
library(data.table)

light <- read_rds("UKBBLight15minRAW.rds")

light$date <- as_date(substr(light$timestamp, 1, 10))
light$time <- substr(light$timestamp, 12, 19)

light <- light[, .(
  eid,
  nonwearscore,
  clippingscore,
  lightmean,
  date,
  time
)]

light[clippingscore > 0.01 | nonwearscore >= 1, lightmean := NA_real_]

light[, calibrateLight := 10^(lightmean / 341)][
  , calibrateLight2 := fifelse(
    !is.na(calibrateLight) & calibrateLight <= 2.4,
    21.55 * calibrateLight - 4.54 * calibrateLight^2,
    fifelse(!is.na(calibrateLight), 10.71 * calibrateLight, NA_real_)
  )
][
  , calibrateLight3 := calibrateLight2 - 17.01
]

light[, lowLux := NA_integer_]
light[, highLux := NA_integer_]

light[!is.na(calibrateLight3) & calibrateLight3 < 10, lowLux := 1L]
light[is.na(lowLux) & !is.na(calibrateLight2), lowLux := 0L]

light[!is.na(calibrateLight3) & calibrateLight3 > 6000, highLux := 1L]
light[is.na(highLux) & !is.na(calibrateLight2), highLux := 0L]

light$eid <- as.numeric(light$eid)
setkey(light, eid, date)

cohort <- read_csv("LightQC_part6_summary.csv")
cohort <- filter(cohort, !is.na(L5VALUE) & !is.na(M10VALUE))
cohort$eid <- cohort$ID
cohort <- setDT(cohort, key = "eid")

part2Day <- read_csv("part2_daysummary.csv")
part2Day$date <- ymd(part2Day$calendar_date)
part2Day$time <- format(part2Day$start_time, "%H:%M:%S")
part2Day$validHours <- part2Day$`N valid hours`
part2Day$eid <- part2Day$ID
part2Day <- setDT(part2Day, key = c("eid", "date"))

lightV2 <- light[part2Day, nomatch = 0]
lightV2 <- lightV2[validHours >= 16 & !is.na(calibrateLight3)]

lightHighLow <- lightV2[
  ,
  .(
    validMeasure = sum(!is.na(calibrateLight3)),
    lowTot = sum(lowLux == 1, na.rm = TRUE),
    highTot = sum(highLux == 1, na.rm = TRUE)
  ),
  by = eid
]

lightHighLow[
  ,
  `:=`(
    lowPer = lowTot / validMeasure,
    highPer = highTot / validMeasure,
    anyPer = (lowTot + highTot) / validMeasure,
    lowExclude = as.integer((lowTot / validMeasure) > 0.80),
    highExclude = as.integer((highTot / validMeasure) > 0.80),
    anyExclude = as.integer(((lowTot + highTot) / validMeasure) > 0.75),
    finalExclude = as.integer((lowTot / validMeasure) > 0.80 | (highTot / validMeasure) > 0.80)
  )
]

excludeEids <- lightHighLow[finalExclude == 1, eid]
newCohort <- cohort[!eid %in% excludeEids]
newLight <- light[eid %in% newCohort$eid]

newLight2 <- newLight[!is.na(calibrateLight3), {
  timeSeconds <- as.numeric(as.POSIXct(paste("1970-01-01", time), format = "%Y-%m-%d %H:%M:%S")) -
    as.numeric(as.POSIXct("1970-01-01 00:00:00", format = "%Y-%m-%d %H:%M:%S"))
  timePeriod <- floor(((timeSeconds - 0) / 900) / 2) + 1
  tempData <- data.table(
    date = date,
    timePeriod = timePeriod,
    calibrateLight3 = calibrateLight3
  )
  periodStats <- tempData[
    ,
    .(
      periodSum = sum(calibrateLight3, na.rm = TRUE),
      periodCount = .N,
      periodDays = uniqueN(date)
    ),
    by = timePeriod
  ]
  periodStats[, periodMedian := periodSum / periodCount]
  allPeriods <- data.table(timePeriod = 1:48)
  result <- merge(allPeriods, periodStats, by = "timePeriod", all.x = TRUE)
  result[is.na(periodMedian), periodMedian := 0]
  result[is.na(periodCount), periodCount := 0]
  result[is.na(periodDays), periodDays := 0]
  notValidPeriods <- as.integer(any(result$periodDays < 2 & result$periodCount > 0))
  periodMedians <- setNames(result$periodMedian, paste0("periodMedian", 1:48))
  c(list(notValidPeriods = notValidPeriods), as.list(periodMedians))
}, by = eid]

exclude <- newLight2[notValidPeriods == 1]

analyticCohort <- merge(newCohort, newLight2, by = "eid", all = FALSE)
analyticCohort <- analyticCohort[notValidPeriods == 0]

cols <- c("eid", paste0("periodMedian", 1:48))
analyticCohort <- analyticCohort[, ..cols]

write_rds(
  analyticCohort,
  "newukbbLight48Bin.rds"
)
