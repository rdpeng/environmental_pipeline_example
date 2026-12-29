## NMMMAPS pipeline example

library(tidyverse)
library(purrr)
library(lubridate)
library(ggplot2)

source("viz-statements.R")

## EPA PM2.5 Monitor data 1999--2005
infiles <- dir(path = "data", pattern = glob2rx("daily_*.zip"),
               full.names = TRUE)
csvfiles <- sub("zip$", "csv", infiles) |>
    basename()
cl <- "ccciiddccccDcciddddddcccccccD"

mons <- map2(infiles, csvfiles, function(fzip, fcsv) {
    message(fzip)
    d0 <- read_csv(unz(fzip, fcsv), progress = FALSE,
                   col_types = cl) |>
        select(`State Code`, `County Code`, `Site Num`,
               `Date Local`, `Arithmetic Mean`,
               Latitude, Longitude, `State Name`, `County Name`,
               `City Name`) |>
        mutate(fips = paste0(`State Code`, `County Code`),
               id = paste(fips, `Site Num`, sep = ".")) |>
        rename(date = `Date Local`,
               lat = Latitude,
               lon = Longitude,
               value = `Arithmetic Mean`,
               state = `State Name`,
               county = `County Name`,
               city = `City Name`)
    pm <- d0 |>
        select(id, fips, date, value)
    meta <- d0 |>
        select(id, lat, lon, state, county, city) |>
        distinct()
    list(pm = pm, meta = meta)
})

meta <- read_csv("data/nmmaps_cities.csv") |>
    filter(city == "ny") |>
    select(city, fips)

pollution <- map(mons, "pm") |>
    bind_rows() |>
    inner_join(meta, by = join_by("fips")) |>
    group_by(date) |>
    summarize(pm25 = mean(value, na.rm = TRUE),
              .groups = "drop")


setClass(
    Class = "has_date",
    slots = c(
        data = "data.frame"
    ),
    validity = function(object) {
        dat <- object@data
        if(!isTRUE("date" %in% names(dat)))
            return("pollution data does not have 'date' column")
        TRUE
    }
)

setClass(
    Class = "has_pm25",
    slots = c(
        data = "data.frame"
    ),
    validity = function(object) {
        dat <- object@data
        if(!isTRUE("pm25" %in% names(dat)))
            return("pollution data does not have 'pm25' column")
        TRUE
    }
)

setClass(
    Class = "pm25_in_range",
    slots = c(
        premise_has_pm25 = "has_pm25"
    ),
    validity = function(object) {
        dat <- object@premise_has_pm25@data
        f <- fivenum(dat$pm25)
        if(isTRUE(f[1] < 0))
            return("pm25 data has negative values")
        if(isTRUE(f[5] > 300))
            return("pm25 data has suspiciously high values")
        TRUE
    }
)

setClass(
    Class = "dates_in_range",
    slots = c(
        premise_has_date = "has_date"
    ),
    validity = function(object) {
        dat <- object@premise_has_date@data
        if(isTRUE(year(min(dat$date)) < 1999)
           || isTRUE(year(max(dat$date)) > 2005))
            return("dates of data out of expected range of 1999 to 2005")
        TRUE
    }
)

setClass(
    Class = "data_daily",
    slots = c(
        premise_dates_in_range = "dates_in_range"
    ),
    validity = function(object) {
        dat <- object@premise_dates_in_range@premise_has_date@data
        if(!isTRUE(nrow(dat) > 2000))
            return("number of rows not consistent with daily data")
        TRUE
    }
)
setClass(
    Class = "pollution_data_ok",
    slots = c(
        data = "data.frame",
        premise_pm25_in_range = "pm25_in_range",
        premise_data_daily = "data_daily"
    )
)

## Verify pollution data are ok
p <- new(
    "pollution_data_ok",
    data = pollution,
    premise_data_daily = new(
        "data_daily",
        premise_dates_in_range = new(
            "dates_in_range",
            premise_has_date = new(
                "has_date",
                data = pollution
            )
        )
    ),
    premise_pm25_in_range = new(
        "pm25_in_range",
        premise_has_pm25 = new("has_pm25",
                               data = pollution)
    )
)

## NMMAPS Mortality data

dat0 <- read_csv("data/ny.csv.gz")

mortality <- dat0 |>
    select(death, date) |>
    filter(date >= "1999-01-01") |>
    group_by(date) |>
    summarize(death = sum(death),
              .groups = "drop")

setClass(
    Class = "has_death",
    slots = c(
        data = "data.frame"
    ),
    validity = function(object) {
        if(!isTRUE("death" %in% names(object@data)))
            return("mortality data does not have 'death' column")
        TRUE
    }
)

setClass(
    Class = "mortality_distribution_ok",
    slots = c(
        premise_has_death = "has_death"
    ),
    validity = function(object) {
        dat <- object@premise_has_death@data
        y <- dat$death
        f <- fivenum(y)
        if(isTRUE(min(f) < 0))
            return("some mortality values < 0")
        if(isTRUE(max(f) > 700))
            return("some mortality values very high")
        TRUE
    }
)

setClass(
    Class = "mortality_data_ok",
    slots = c(
        data = "data.frame",
        premise_data_daily = "data_daily",
        premise_mortality_distribution_ok = "mortality_distribution_ok"
    )
)

## Verify mortality data are ok
m <- new(
    "mortality_data_ok",
    data = mortality,
    premise_data_daily = new(
        "data_daily",
        premise_dates_in_range = new(
            "dates_in_range",
            premise_has_date = new(
                "has_date",
                data = mortality
            )
        )
    ),
    premise_mortality_distribution_ok = new(
        "mortality_distribution_ok",
        premise_has_death = new(
            "has_death",
            data = mortality
        )
    )
)


## Temperature and dew point data

weather <- dat0 |>
    select(date, tmpd, dptp) |>
    distinct() |>
    filter(year(date) >= 1999)

setClass(
    Class = "has_temp",
    slots = c(
        data = "data.frame"
    ),
    validity = function(object) {
        if(!isTRUE("tmpd" %in% names(object@data)))
            return("weather is missing 'tmpd' column")
        TRUE
    }
)

setClass(
    Class = "temp_distribution_ok",
    slots = c(
        premise_has_temp = "has_temp"
    ),
    validity = function(object) {
        dat <- object@premise_has_temp@data
        f <- fivenum(dat$tmpd)
        if(isTRUE(min(f) < -40))
            return("some suspiciously cold values in temperature data")
        if(isTRUE(max(f) > 120))
            return("some suspiciously high values in temperature data")
        TRUE
    }
)

setClass(
    Class = "weather_data_ok",
    slots = c(
        data = "data.frame",
        premise_data_daily = "data_daily",
        premise_temp_distribution_ok = "temp_distribution_ok"
    )
)

## Verify weather data are ok
w <- new(
    "weather_data_ok",
    data = weather,
    premise_data_daily = new(
        "data_daily",
        premise_dates_in_range = new(
            "dates_in_range",
            premise_has_date = new(
                "has_date",
                data = weather
            )
        )
    )
)

## Merge data together

setClass(
    Class = "mortality_pollution_merge_ok",
    slots = c(
        data = "data.frame",
        premise_pollution_data_ok = "pollution_data_ok",
        premise_mortality_data_ok = "mortality_data_ok"
    ),
    validity = function(object) {
        dat <- object@data
        pollution <- object@premise_pollution_data_ok@data
        mortality <- object@premise_mortality_data_ok@data
        if(!isTRUE(nrow(dat) > 0))
            return("merged data frame has 0 rows")
        if(isTRUE(nrow(dat) > nrow(pollution))
           || isTRUE(nrow(dat) > nrow(mortality)))
            return("merged data frame has more rows than a source data frame")
        TRUE
    }
)

## Check that mortality and pollution data merge ok
mp <- new(
    "mortality_pollution_merge_ok",
    data = inner_join(mortality, pollution,
                     join_by("date")),
    premise_pollution_data_ok = p,
    premise_mortality_data_ok = m
)


setClass(
    Class = "all_data_merge_ok",
    slots = c(
        data = "data.frame",
        premise_mortality_pollution_merge_ok = "mortality_pollution_merge_ok",
        premise_weather_data_ok = "weather_data_ok"
    ),
    validity = function(object) {
        dat <- object@data
        mp <- object@premise_mortality_pollution_merge_ok@data
        weather <- object@premise_weather_data_ok@data

        if(!isTRUE(nrow(dat) > 0))
            return("merged data frame has 0 rows")
        if(isTRUE(nrow(dat) > nrow(mp))
           || isTRUE(nrow(dat) > nrow(weather)))
            return("merged data frame has more rows than a source data frame")
        TRUE
    }
)

## Merge all data together and verify
mpw <- new(
    "all_data_merge_ok",
    data = inner_join(mp@data, weather, join_by("date")),
    premise_mortality_pollution_merge_ok = mp,
    premise_weather_data_ok = w
)

mpw |>
    statements() |>
    plot()





















