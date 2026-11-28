# Empty workspace ---------------------------------------------------------
rm(list = ls())

# Load packages -------------------------------------------------------------
library(data.table)
library(httr2)
library(lubridate)
library(collapse)
library(tinyplot)
library(plyr)
# library(tidygeocoder)
library(ragg)
library(showtext)

# Get coordinates ---------------------------------------------------------
# coord <- geo(city = "Zams", country = "Austria")
coord <- data.frame(city = "Zams", country = "Austria", lat = 47.158, long = 10.589)

# Get elevation -----------------------------------------------------------
elev <- request("https://api.open-meteo.com/v1/elevation") |>
  req_url_query(latitude = coord$lat, longitude = coord$long) |>
  req_retry(max_tries = 5, retry_on_failure = TRUE) |>
  req_timeout(60) |>
  req_perform() |>
  resp_body_json(simplifyVector = TRUE) |>
  _$elevation

# Build requests (don't perform yet) ---------------------------------------
req_ens <- request("https://ensemble-api.open-meteo.com/v1/ensemble") |>
  req_url_query(
    latitude = coord$lat,
    longitude = coord$long,
    elevation = elev,
    hourly = "snowfall",
    models = "ecmwf_aifs025_ensemble",
    timezone = "Europe/Berlin",
    forecast_days = 15
  ) |>
  req_retry(max_tries = 5, retry_on_failure = TRUE) |>
  req_timeout(60)

req_sing <- request("https://api.open-meteo.com/v1/forecast") |>
  req_url_query(
    latitude = coord$lat,
    longitude = coord$long,
    elevation = elev,
    hourly = "snowfall",
    models = "ecmwf_ifs",
    timezone = "Europe/Berlin",
    forecast_days = 15
  ) |>
  req_retry(max_tries = 5, retry_on_failure = TRUE) |>
  req_timeout(60)

req_arome <- request("https://api.open-meteo.com/v1/forecast") |>
  req_url_query(
    latitude = coord$lat,
    longitude = coord$long,
    elevation = elev,
    hourly = "snowfall",
    models = "geosphere_arome_austria",
    timezone = "Europe/Berlin",
    forecast_days = 15
  ) |>
  req_retry(max_tries = 5, retry_on_failure = TRUE) |>
  req_timeout(60)

# Perform both requests concurrently ----------------------------------------
resps <- req_perform_parallel(list(req_ens, req_sing, req_arome))

aifs_ens <- resp_body_json(resps[[1]], simplifyVector = TRUE)
ifs_sing <- resp_body_json(resps[[2]], simplifyVector = TRUE)
arome <- resp_body_json(resps[[3]], simplifyVector = TRUE)

# Build data.table directly - no unlist loop, no extra copy ----------------
aifs_ens <- setDT(aifs_ens$hourly)[, time := ymd_hm(time, tz = "Europe/Berlin")]
ifs_sing <- setDT(ifs_sing$hourly)[, time := ymd_hm(time, tz = "Europe/Berlin")]
arome <- setDT(arome$hourly)[, time := ymd_hm(time, tz = "Europe/Berlin")]

aifs_ens_long <- melt(
  data = aifs_ens,
  id.vars = "time",
  measure.vars = patterns("^snowfall"),
  variable.name = "member"
)

ifs_sing_long <- melt(
  data = ifs_sing,
  id.vars = "time",
  measure.vars = patterns("^snowfall"),
  variable.name = "member"
)

arome_long <- melt(
  data = arome,
  id.vars = "time",
  measure.vars = patterns("^snowfall"),
  variable.name = "member"
)

# Cumulative sum -----------------------------------------------------------
aifs_ens_long[, cum_value := fcumsum(value), by = .(member)]
ifs_sing_long[, cum_value := fcumsum(value), by = .(member)]
arome_long[, cum_value := fcumsum(value), by = .(member)]

# Percentile bands --------------------------------------------------------
bands <- aifs_ens_long[,
  .(
    min = fmin(cum_value),
    p10 = fquantile(cum_value, 0.1),
    p25 = fquantile(cum_value, 0.25),
    p50 = fquantile(cum_value, 0.5),
    p75 = fquantile(cum_value, 0.75),
    p90 = fquantile(cum_value, 0.9),
    max = fmax(cum_value)
  ),
  by = .(time)
]
bands <- na.omit(bands)

# Plot --------------------------------------------------------------------
tinytheme(gap.main = 2)
dir.create("output", showWarnings = FALSE)

showtext_opts(dpi = 300)
showtext_auto()
agg_png(
  filename = "output/snowfall-forecast.png",
  width = 12,
  height = 8,
  res = 300,
  units = "in"
)
tinyplot(
  p50 ~ time,
  data = bands,
  type = "l",
  ylim = range(0, round_any(max(bands$max), 10, ceiling) + 5, na.rm = TRUE),
  col = "black", # "#2D6BA9",
  lwd = 2,
  empty = TRUE,
  xlab = NA,
  ylab = NA,
  xaxs = "i",
  yaxs = "i",
  axes = FALSE,
  legend = FALSE,
  lighten = FALSE
)

title("Accumulated Snowfall [cm]", line = 3, adj = 0)

mtext(
  paste0(
    "ECMWF AIFS ENS Prediction (51 Members); Init: ",
    format(Sys.time(), "%Y-%m-%d %H:%M:%S", tz = "UTC"), " UTC",
    "\n",
    coord$city,
    ", ",
    coord$country,
    "; Elevation: ",
    elev,
    " m Lat: ",
    round(coord$lat, 3),
    " Lon: ",
    round(coord$long, 3)
  ),
  line = 0.75,
  adj = 0
)

axis(
  1,
  at = range(min(bands$time), max(bands$time)),
  labels = FALSE,
  lwd = 2,
  lwd.ticks = 0
)

axis(
  1,
  at = seq(min(bands$time), max(bands$time), "1 day"),
  labels = FALSE,
  lwd = 0,
  lwd.ticks = 1
)

axis(
  1,
  at = seq(min(bands$time), max(bands$time), "2 days"),
  labels = format(seq(min(bands$time), max(bands$time), "2 days"), "%d %b"),
  lwd = 0,
  lwd.ticks = 1
)


hours_6seq <- seq(min(bands$time), max(bands$time), "6 hours")
minor_ticks <- hours_6seq[format(hours_6seq, "%H:%M") != "00:00"]

axis(
  1,
  at = minor_ticks,
  labels = FALSE,
  tcl = -0.25, # Makes minor ticks shorter so they look distinct
  lwd = 0,
  lwd.ticks = 1
)

axis(
  2,
  at = seq(0, round_any(max(bands$max), 10, ceiling), 10),
  tick = FALSE,
  las = 1,
  mgp = c(3, 1, 0)
)

abline(
  h = seq(10, round_any(max(bands$max), 10, ceiling), 10),
  col = "grey90",
  lty = 1,
  lwd = 1
)

tinyplot_add(
  type = type_ribbon(alpha = 0.4),
  ymin = bands$min,
  ymax = bands$max,
  fill = "#A5C8B6", # "#D0E4FF",
  col = NA,
  empty = FALSE
)

tinyplot_add(
  type = type_ribbon(alpha = 0.4),
  ymin = bands$p10,
  ymax = bands$p90,
  fill = "#7AAF9A", # "#99BFEF",
  col = NA,
  empty = FALSE
)

tinyplot_add(
  type = type_ribbon(alpha = 0.4),
  ymin = bands$p25,
  ymax = bands$p75,
  fill = "#409170", # "#5295D4",
  col = NA,
  empty = FALSE
)

tinyplot_add(
  type = type_ribbon(alpha = 0.4),
  ymin = bands$min,
  ymax = bands$p10,
  fill = "#A5C8B6", # "#D0E4FF",
  col = NA,
  empty = FALSE
)

tinyplot_add(
  type = type_ribbon(alpha = 0.4),
  ymin = bands$p10,
  ymax = bands$p25,
  fill = "#7AAF9A", # "#99BFEF",
  col = NA,
  empty = FALSE
)

tinyplot_add(
  type = type_ribbon(alpha = 0.4),
  ymin = bands$p25,
  ymax = bands$p50,
  fill = "#409170", # "#5295D4",
  col = NA,
  empty = FALSE
)

tinyplot_add(
  type = type_ribbon(alpha = 0.4),
  ymin = bands$p90,
  ymax = bands$max,
  fill = "#A5C8B6", # "#CDE7F7", # "#D0E4FF",
  col = NA,
  empty = FALSE
)

tinyplot_add(
  type = type_ribbon(alpha = 0.4),
  ymin = bands$p75,
  ymax = bands$p90,
  fill = "#7AAF9A", # "#9CCDEE", # "#99BFEF",
  col = NA,
  empty = FALSE
)

tinyplot_add(
  type = type_ribbon(alpha = 0.4),
  ymin = bands$p50,
  ymax = bands$p75,
  fill = "#409170", # "#5BA3D0", # "#5295D4",
  col = NA,
  empty = FALSE
)

# tinyplot_add(
#   cum_value ~ time,
#   type = "l",
#   data = ifs_sing_long,
#   col = "blue",
#   empty = FALSE
# )

tinyplot_add(empty = FALSE)

tinyplot_add(
  cum_value ~ time,
  type = "l",
  data = arome_long,
  col = "red",
  empty = FALSE
)
dev.off()
showtext_auto(FALSE)
