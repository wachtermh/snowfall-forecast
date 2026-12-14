# Empty workspace ---------------------------------------------------------
rm(list = ls())

# Load packages -------------------------------------------------------------
library(data.table)
library(httr2)
library(lubridate)
library(collapse)
# library(tidygeocoder)
library(highcharter)
library(htmltools)
library(bslib)

# Locations to compare (one row = one panel) ---------------------------------
# Each panel has its own coordinates and elevation.
# Set elev = NA to look the elevation up from the coordinates (Open-Meteo
# elevation API); set a number to use that elevation instead (e.g. to forecast
# for a mountain station at a height different from the model terrain).
# Replace lat/long of the second row with the coordinates of your second spot
# (currently identical to the first row).
# Optional: look coordinates up with tidygeocoder, e.g.
# geo(city = "Zams", country = "Austria")
locs <- data.frame(
  city = c("Zams", "Zams"),
  country = c("Austria", "Austria"),
  lat = c(47.157867, 47.145620),
  long = c(10.589388, 10.625389),
  elev = c(767, 2208)
)

# Get elevation from coordinates ----------------------------------------------
# One request for all locations (the API accepts comma-separated lists)
get_elevation <- function(lat, long) {
  request("https://api.open-meteo.com/v1/elevation") |>
    req_url_query(latitude = lat, longitude = long, .multi = "comma") |>
    req_retry(max_tries = 3) |>
    req_perform() |>
    resp_body_json(simplifyVector = TRUE) |>
    _$elevation
}

# Only fill in the rows where no elevation was given
need_elev <- is.na(locs$elev)
if (any(need_elev)) {
  locs$elev[need_elev] <- get_elevation(
    locs$lat[need_elev],
    locs$long[need_elev]
  )
  message(
    "Looked up elevation for: ",
    paste0(
      locs$city[need_elev],
      " = ",
      locs$elev[need_elev],
      " m",
      collapse = ", "
    )
  )
}

# Build requests (don't perform yet) ---------------------------------------
make_req <- function(url, model, lat, long, elev, days = 15) {
  request(url) |>
    req_url_query(
      latitude = lat,
      longitude = long,
      elevation = elev,
      hourly = "snowfall",
      models = model,
      timezone = "Europe/Vienna",
      forecast_days = days
    ) |>
    req_retry(max_tries = 3)
}

# 3 requests (AIFS ensemble, IFS, C-LAEF) per location (loc = one row of `locs`)
build_reqs <- function(loc) {
  list(
    make_req(
      "https://ensemble-api.open-meteo.com/v1/ensemble",
      "ecmwf_aifs025_ensemble",
      loc$lat,
      loc$long,
      loc$elev
    ),
    make_req(
      "https://api.open-meteo.com/v1/forecast",
      "ecmwf_ifs",
      loc$lat,
      loc$long,
      loc$elev
    ),
    make_req(
      "https://api.open-meteo.com/v1/forecast",
      "geosphere_claef_austria",
      loc$lat,
      loc$long,
      loc$elev
    )
  )
}

# Perform all requests concurrently ------------------------------------------
reqs <- unlist(
  lapply(seq_len(nrow(locs)), function(i) build_reqs(locs[i, ])),
  recursive = FALSE
)
resps <- req_perform_parallel(reqs)

# Helpers ---------------------------------------------------------------------
# Highcharts works in UTC milliseconds. Treating the Vienna wall-clock time
# as UTC makes axis labels and tooltips show local (Vienna) time.
to_ms <- function(x) as.numeric(force_tz(x, "UTC")) * 1000

parse_hourly <- function(resp) {
  dt <- setDT(resp_body_json(resp, simplifyVector = TRUE)$hourly)
  dt[, time := ymd_hm(time, tz = "Europe/Vienna")]
  dt
}

to_long <- function(dt) {
  melt(
    data = dt,
    id.vars = "time",
    measure.vars = patterns("^snowfall"),
    variable.name = "member"
  )
}

# Cumulative sum of a single run; NAs dropped BEFORE the cumsum so NAs at the
# start or after the model horizon can't turn the whole series into NA
cum_df <- function(long) {
  as.data.frame(
    long[!is.na(value), .(t = to_ms(time), y = cumsum(value))]
  )
}

# Process one location (i = row index into `locs`) -----------------------------
process_loc <- function(i) {
  loc <- locs[i, ]
  r <- resps[(3 * (i - 1) + 1):(3 * i)]
  
  # AIFS ensemble -> cumulative sum -> percentile bands
  ens_long <- to_long(parse_hourly(r[[1]]))
  ens_long[, cum_value := fcumsum(value), by = .(member)]
  
  bands <- ens_long[,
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
  bands[, t := to_ms(time)]
  
  ifs <- cum_df(to_long(parse_hourly(r[[2]])))
  c_laef <- cum_df(to_long(parse_hourly(r[[3]])))
  
  message(
    loc$city,
    " (",
    loc$lat,
    ", ",
    loc$long,
    ") ",
    loc$elev,
    " m: C-LAEF rows = ",
    nrow(c_laef),
    ", IFS rows = ",
    nrow(ifs)
  )
  
  list(
    city = loc$city,
    country = loc$country,
    lat = loc$lat,
    long = loc$long,
    elev = loc$elev,
    bands = as.data.frame(bands),
    ifs = ifs,
    c_laef = c_laef
  )
}

res <- lapply(seq_len(nrow(locs)), process_loc)

# Axis / colour settings ---------------------------------------------------------
day_ms <- 24 * 3600 * 1000

# Colours (same as the original; lightest = outer band)
col_outer <- "#A5C8B6"
col_mid <- "#7AAF9A"
col_inner <- "#409170"

init <- format(Sys.time(), "%Y-%m-%d %H:%M:%S", tz = "Europe/Vienna")

# Chart function ------------------------------------------------------------------
make_chart <- function(r) {
  bands <- r$bands
  
  # Each panel gets its own y-axis range (at least 10 cm so a dry panel
  # doesn't collapse to a flat axis)
  y_top <- max(10, ceiling(max(bands$max, na.rm = TRUE) / 10) * 10)
  
  subtitle_txt <- paste0(
    "ECMWF AIFS ENS Prediction (51 Members); Init: ",
    init,
    "<br>",
    r$city,
    ", ",
    r$country,
    "; Elevation: ",
    r$elev,
    " m",
    " Lat: ",
    round(r$lat, 3),
    " Lon: ",
    round(r$long, 3)
  )
  
  hc <- highchart() |>
    hc_chart(backgroundColor = "white", spacingTop = 15) |>
    hc_title(
      text = paste0("Accumulated Snowfall [cm] - ", r$elev, " m"),
      align = "left",
      style = list(fontWeight = "bold")
    ) |>
    hc_subtitle(text = subtitle_txt, align = "left") |>
    hc_xAxis(
      type = "datetime",
      title = list(text = ""),
      gridLineWidth = 0, # no vertical grid lines
      minorGridLineWidth = 0,
      min = min(bands$t),
      max = max(bands$t),
      startOnTick = FALSE,
      endOnTick = FALSE,
      tickInterval = day_ms, # major tick every day
      minorTickInterval = 6 * 3600 * 1000, # minor tick every 6 hours
      tickLength = 6,
      minorTickLength = 3,
      minorTickWidth = 1,
      tickWidth = 1,
      lineWidth = 2,
      lineColor = "black",
      labels = list(format = "{value:%d %b}", step = 2) # label every 2 days
    ) |>
    hc_yAxis(
      title = list(text = ""), # remove the axis title (NULL is dropped, so Highcharts shows its default "Values")
      min = 0,
      max = y_top + 5,
      tickPositions = seq(0, y_top, 10),
      gridLineColor = "#E5E5E5",
      gridLineWidth = 1,
      minorGridLineWidth = 0,
      endOnTick = FALSE,
      lineWidth = 0
    ) |>
    # Ensemble bands (outer -> inner), semi-transparent like alpha = 0.4
    hc_add_series(
      data = bands,
      type = "arearange",
      hcaes(x = t, low = min, high = max),
      name = "Min - Max",
      color = col_outer,
      fillOpacity = 0.6,
      lineWidth = 0,
      zIndex = 0
    ) |>
    hc_add_series(
      data = bands,
      type = "arearange",
      hcaes(x = t, low = p10, high = p90),
      name = "P10 - P90",
      color = col_mid,
      fillOpacity = 0.6,
      lineWidth = 0,
      zIndex = 1
    ) |>
    hc_add_series(
      data = bands,
      type = "arearange",
      hcaes(x = t, low = p25, high = p75),
      name = "P25 - P75",
      color = col_inner,
      fillOpacity = 0.6,
      lineWidth = 0,
      zIndex = 2
    ) |>
    # Median
    hc_add_series(
      data = bands,
      type = "line",
      hcaes(x = t, y = p50),
      name = "Ensemble median",
      color = "black",
      lineWidth = 2,
      zIndex = 3
    )
  
  # IFS single run (hidden by default; click legend to show)
  if (nrow(r$ifs) > 0) {
    hc <- hc |>
      hc_add_series(
        data = r$ifs,
        type = "line",
        hcaes(x = t, y = y),
        name = "ECMWF IFS",
        color = "blue",
        lineWidth = 1.5,
        zIndex = 4,
        visible = FALSE
      )
  } else {
    warning("IFS has no non-NA snowfall values at ", r$elev, " m - skipped")
  }
  
  # C-LAEF
  if (nrow(r$c_laef) > 0) {
    hc <- hc |>
      hc_add_series(
        data = r$c_laef,
        type = "line",
        hcaes(x = t, y = y),
        name = "C-LAEF AlpeAdria",
        color = "red",
        lineWidth = 2,
        zIndex = 5
      )
  } else {
    warning(
      "C-LAEF has no non-NA snowfall values at ",
      r$elev,
      " m - skipped"
    )
  }
  
  hc |>
    hc_plotOptions(
      series = list(
        animation = FALSE,
        marker = list(enabled = FALSE),
        states = list(hover = list(lineWidthPlus = 0))
      )
    ) |>
    hc_tooltip(
      shared = TRUE,
      formatter = JS(
        r"(
        function() {
          var pts = {};
          this.points.forEach(function(p) { pts[p.series.name] = p; });

          var row = function(p, label, v) {
            return '<span style="color:' + p.series.color + '">&#9679;</span> ' +
                   label + ': <b>' + v.toFixed(1) + ' cm</b><br/>';
          };

          var s = '<b>' + Highcharts.dateFormat('%a %d %b %H:%M', this.x) + '</b><br/>';
          var r = pts['Min - Max'];
          var q = pts['P25 - P75'];
          var m = pts['Ensemble median'];

          if (r) s += row(r, 'Max', r.point.high);
          if (q) s += row(q, 'P75', q.point.high);
          if (m) s += row(m, 'Median', m.y);
          if (q) s += row(q, 'P25', q.point.low);
          if (r) s += row(r, 'Min', r.point.low);

          ['ECMWF IFS', 'C-LAEF AlpeAdria'].forEach(function(n) {
            if (pts[n]) s += row(pts[n], n, pts[n].y);
          });
          return s;
        }
        )"
      )
    ) |>
    hc_legend(enabled = TRUE, align = "center", verticalAlign = "bottom") |>
    hc_credits(enabled = FALSE) |>
    hc_exporting(enabled = TRUE)
}

charts <- lapply(res, make_chart)

# Side by side ------------------------------------------------------------------
grid <- layout_column_wrap(!!!charts, width = 1/2)

page <- page_fluid(grid)

# Save ----------------------------------------------------------------------
dir.create("output", showWarnings = FALSE)
save_html(page, "output/snowfall-forecast.html", libdir = "lib")
