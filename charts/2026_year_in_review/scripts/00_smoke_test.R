# Smoke test for the shared renderer: Brent price from FRED on both grounds. Not part of the gallery.
source(file.path(dirname(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1])), "lib_render.R"))
f <- yir_fetch("https://fred.stlouisfed.org/graph/fredgraph.csv?id=DCOILBRENTEU", "fred/DCOILBRENTEU.csv")
d <- utils::read.csv(f, stringsAsFactors = FALSE); names(d) <- c("date", "value")
d$date <- as.Date(d$date); d$value <- suppressWarnings(as.numeric(d$value)); d <- d[!is.na(d$value) & d$date >= as.Date("2024-01-01"), ]
yir_render("00_smoke_brent", "01_hormuz", function() ggplot(d, aes(date, value)) + geom_line(colour = YIR_COL[["oil"]], linewidth = 0.6) +
  yir_theme(family = FAM) + labs(x = NULL, y = "USD per barrel"), body_h = 2.6,
  title = "Smoke test: Brent crude", subtitle = "Daily, USD per barrel", source = "Source: EIA via FRED (DCOILBRENTEU).",
  data = d, meta = list(finding = sprintf("Latest %s: $%.1f", max(d$date), tail(d$value, 1))))
