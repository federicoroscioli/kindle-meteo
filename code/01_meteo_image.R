rm(list = ls())
gc()
set.seed(666)
options(scipen = 999)

# Daily weather image for the Kindle 4 (600 x 800 pixels, greyscale).
# Input:  Open-Meteo forecast (free, no API key)
# Output: output/meteo.png, and output/meteo.txt with the date of the forecast
# Run from the project root: Rscript code/01_meteo_image.R

library(jsonlite)
library(png)

out_file  <- "output/meteo.png"
date_file <- "output/meteo.txt"

# ---- 1. Places ----
# Altitude is passed to Open-Meteo so that temperatures are corrected to the
# height of the village: in the mountains the model grid can be far off.
# This script is public on GitHub, so the exact point near Montemonaco is not
# written here: it is read from the file .Renviron on the Mac and from the
# "secrets" on GitHub. Without them we use the centre of the village.
private <- Sys.getenv(c("METEO_LAT", "METEO_LON", "METEO_ALT"))
if (any(private == "")) private <- c(42.8987, 13.3302, 988)
private <- as.numeric(private)

places <- data.frame(
  name = c("Roma", "Montemonaco", "Courmayeur"),
  lat  = c(41.8919, private[1], 45.7966),
  lon  = c(12.5113, private[2], 6.9689),
  alt  = c(54, private[3], 1215),
  mountain = c(FALSE, TRUE, TRUE)
)

# ---- 2. Download the forecast ----
# One request for all three places. If it fails the script stops here, so the
# previous image is never overwritten with an empty one.
url <- paste0(
  "https://api.open-meteo.com/v1/forecast",
  "?latitude=", paste(places$lat, collapse = ","),
  "&longitude=", paste(places$lon, collapse = ","),
  "&elevation=", paste(places$alt, collapse = ","),
  "&timezone=Europe%2FRome&forecast_days=4",
  "&daily=weather_code,temperature_2m_max,temperature_2m_min,",
  "precipitation_probability_max,precipitation_sum,snowfall_sum,",
  "wind_speed_10m_max,wind_gusts_10m_max,sunrise,sunset",
  "&hourly=freezing_level_height"
)
forecast <- fromJSON(url, simplifyDataFrame = FALSE)

# ---- 3. Italian labels ----
# Written by hand because the server may not have the Italian locale.
days   <- c("domenica", "luned\u00ec", "marted\u00ec", "mercoled\u00ec",
            "gioved\u00ec", "venerd\u00ec", "sabato")
months <- c("gennaio", "febbraio", "marzo", "aprile", "maggio", "giugno", "luglio",
            "agosto", "settembre", "ottobre", "novembre", "dicembre")

# WMO weather codes used by Open-Meteo, their description and the icon to draw
wmo <- data.frame(
  code = c(0, 1, 2, 3, 45, 48, 51, 53, 55, 56, 57, 61, 63, 65, 66, 67,
           71, 73, 75, 77, 80, 81, 82, 85, 86, 95, 96, 99),
  text = c("Sereno", "Quasi sereno", "Poco nuvoloso", "Coperto", "Nebbia", "Nebbia gelata",
           "Pioviggine", "Pioviggine", "Pioviggine", "Pioviggine gelata", "Pioviggine gelata",
           "Pioggia debole", "Pioggia", "Pioggia forte", "Pioggia gelata", "Pioggia gelata",
           "Neve debole", "Neve", "Neve forte", "Nevischio",
           "Rovesci deboli", "Rovesci", "Rovesci forti", "Rovesci di neve", "Forti rovesci di neve",
           "Temporale", "Temporale, grandine", "Temporale, grandine"),
  icon = c("sun", "sun", "partly", "cloud", "fog", "fog", rep("rain", 10),
           rep("snow", 4), rep("rain", 3), rep("snow", 2), rep("storm", 3))
)

# ---- 4. Icon function ----
# Draws one weather icon centred on (x, y), about 2 * s pixels wide.
# It is a function because the same icons are drawn 12 times (3 places x 4 days).
# Icons are drawn with simple shapes so they do not depend on installed fonts.
draw_icon <- function(icon, x, y, s) {
  lw <- s / 14   # line width grows with the icon
  if (icon %in% c("sun", "partly")) {
    # with clouds, the sun is smaller and sits behind, at the top right
    sx <- if (icon == "sun") x else x + 0.35 * s
    sy <- if (icon == "sun") y else y + 0.35 * s
    r  <- if (icon == "sun") 0.45 * s else 0.32 * s
    a  <- seq(0, 2 * pi, length.out = 9)[-9]
    segments(sx + 1.35 * r * cos(a), sy + 1.35 * r * sin(a),
             sx + 1.95 * r * cos(a), sy + 1.95 * r * sin(a), lwd = lw * 1.3)
    symbols(sx, sy, circles = r, inches = FALSE, add = TRUE, bg = "white", lwd = lw * 1.3)
  }
  if (icon != "sun") {
    # cloud: black shapes first, then slightly smaller filled ones on top,
    # which leaves only the outer outline
    cy   <- if (icon %in% c("cloud", "partly")) y - 0.15 * s else y + 0.15 * s
    fill <- if (icon %in% c("cloud", "rain", "storm")) "grey75" else "white"
    cx   <- x + c(-0.48, -0.05, 0.45) * s
    cyy  <- cy + c(0, 0.20, 0.02) * s
    r    <- c(0.30, 0.42, 0.32) * s
    b    <- 0.05 * s
    symbols(cx, cyy, circles = r, inches = FALSE, add = TRUE, bg = "black", fg = "black")
    rect(x - 0.48 * s, cy - 0.30 * s, x + 0.45 * s, cy, col = "black", border = NA)
    symbols(cx, cyy, circles = r - b, inches = FALSE, add = TRUE, bg = fill, fg = fill)
    rect(x - 0.48 * s, cy - 0.30 * s + b, x + 0.45 * s, cy + 0.1 * s, col = fill, border = NA)
  }
  px <- x + c(-0.42, 0, 0.42) * s
  if (icon == "rain")
    segments(px + 0.08 * s, y - 0.32 * s, px - 0.08 * s, y - 0.75 * s, lwd = lw * 1.8)
  if (icon == "snow")
    for (a in c(0, pi / 3, 2 * pi / 3))
      segments(px - 0.15 * s * cos(a), y - 0.52 * s - 0.15 * s * sin(a),
               px + 0.15 * s * cos(a), y - 0.52 * s + 0.15 * s * sin(a), lwd = lw * 1.1)
  if (icon == "storm")
    polygon(x + c(0.10, -0.22, -0.02, -0.14, 0.24, 0.04) * s,
            y + c(-0.05, -0.48, -0.48, -0.90, -0.36, -0.36) * s, col = "black")
  if (icon == "fog")
    segments(x - 0.7 * s, y - c(0.32, 0.52, 0.72) * s,
             x + 0.7 * s, y - c(0.32, 0.52, 0.72) * s, lwd = lw * 1.5)
}

# ---- 5. Draw the page ----
# One plot unit = one pixel, with (0, 0) at the bottom left.
# We draw to a temporary file and convert it to greyscale in step 6.
tmp_file <- tempfile(fileext = ".png")
png(tmp_file, width = 600, height = 800, res = 72, type = "cairo", bg = "white")
par(mar = c(0, 0, 0, 0), xaxs = "i", yaxs = "i", family = "sans")
plot(NULL, xlim = c(0, 600), ylim = c(0, 800), axes = FALSE, xlab = "", ylab = "")

# Header: date of the forecast on the left, time of the update on the right
today <- as.Date(forecast[[1]]$daily$time[1])
today_label <- paste(days[as.POSIXlt(today)$wday + 1], as.POSIXlt(today)$mday,
                     months[as.POSIXlt(today)$mon + 1])
substr(today_label, 1, 1) <- toupper(substr(today_label, 1, 1))
text(16, 775, today_label, adj = c(0, 0.5), cex = 2.3, font = 2)
text(584, 773, paste("agg.", format(Sys.time(), "%H:%M", tz = "Europe/Rome")),
     adj = c(1, 0.5), cex = 1.3)

for (p in 1:nrow(places)) {
  d   <- forecast[[p]]$daily
  top <- 750 - (p - 1) * 250   # each place gets a band of 250 pixels

  # Black title bar: place and altitude
  rect(0, top - 32, 600, top, col = "black", border = NA)
  text(16, top - 16, places$name[p], adj = c(0, 0.5), cex = 1.7, font = 2, col = "white")
  text(584, top - 16, paste(places$alt[p], "m"), adj = c(1, 0.5), cex = 1.3, col = "white")

  # Today: icon, description, maximum and minimum
  w <- wmo[match(d$weather_code[1], wmo$code), ]
  draw_icon(w$icon, 70, top - 82, 46)
  text(16, top - 142, w$text, adj = c(0, 0.5), cex = 1.4, font = 2)
  text(215, top - 70, paste0(round(d$temperature_2m_max[1]), "\u00b0"), cex = 4.2, font = 2)
  text(215, top - 112, paste0("min ", round(d$temperature_2m_min[1]), "\u00b0"), cex = 1.7)

  # Today: details. Mountain places show snow and freezing level,
  # Rome shows sunrise and sunset instead.
  labels <- c("Pioggia", "Vento / raffiche")
  values <- c(paste0(d$precipitation_probability_max[1], "%  ",
                     format(round(d$precipitation_sum[1], 1), decimal.mark = ","), " mm"),
              paste0(round(d$wind_speed_10m_max[1]), " / ", round(d$wind_gusts_10m_max[1]), " km/h"))
  if (places$mountain[p]) {
    # precipitation_sum includes melted snow, so it is not only rain
    labels[1] <- "Precipitazioni"
    # freezing level: lowest and highest value of the first 24 hours (today)
    zero <- round(range(forecast[[p]]$hourly$freezing_level_height[1:24]) / 100) * 100
    labels <- c(labels, "Neve", "Zero termico")
    values <- c(values,
                paste(format(round(d$snowfall_sum[1], 1), decimal.mark = ","), "cm"),
                paste0(zero[1], "\u2013", zero[2], " m"))
  } else {
    labels <- c(labels, "Alba", "Tramonto")
    values <- c(values, substr(d$sunrise[1], 12, 16), substr(d$sunset[1], 12, 16))
  }
  y <- top - 52 - 26 * (0:3)
  text(300, y, labels, adj = c(0, 0.5), cex = 1.3)
  text(584, y, values, adj = c(1, 0.5), cex = 1.4, font = 2)

  # Next three days, in three columns
  segments(16, top - 160, 584, top - 160, col = "grey50")
  for (i in 2:4) {
    left <- (i - 2) * 200
    if (i > 2) segments(left, top - 170, left, top - 240, col = "grey50")
    draw_icon(wmo$icon[match(d$weather_code[i], wmo$code)], left + 48, top - 203, 28)
    day <- as.Date(d$time[i])
    text(left + 90, top - 178, paste(substr(days[as.POSIXlt(day)$wday + 1], 1, 3),
                                     as.POSIXlt(day)$mday), adj = c(0, 0.5), cex = 1.4)
    text(left + 90, top - 203, paste0(round(d$temperature_2m_min[i]), "\u00b0 / ",
                                      round(d$temperature_2m_max[i]), "\u00b0"),
         adj = c(0, 0.5), cex = 1.5, font = 2)
    # for snowy days the centimetres matter more than the probability
    extra <- if (d$snowfall_sum[i] >= 1) paste("neve", round(d$snowfall_sum[i]), "cm")
             else paste0("prec. ", d$precipitation_probability_max[i], "%")
    text(left + 90, top - 227, extra, adj = c(0, 0.5), cex = 1.2)
  }
}
dev.off()

# ---- 6. Save as 8-bit greyscale ----
# The Kindle's image viewer (eips) needs a greyscale PNG, while png() writes
# colour. All our colours are greys, so one channel is enough.
img <- readPNG(tmp_file)
writePNG(img[, , 1], out_file)

# The Kindle reads this date to know whether the image is really from today
writeLines(as.character(today), date_file)
