library(data.table)

FILE <- "/Users/brian/Desktop/2026_Spring/TSA/Final Project/LD2011_2014.txt"

# --- 1. Read (timestamp as character to avoid DST parse issues) ---
cat("Reading data... (~1-2 min)\n")
raw <- fread(
  FILE,
  sep       = ";",
  dec       = ",",
  header    = TRUE,
  colClasses = c("character", rep("numeric", 370)),
  col.names = c("timestamp", paste0("MT_", sprintf("%03d", 1:370)))
)
cat("Raw rows:", nrow(raw), "\n")

# --- 2. Extract date from string (no timezone issues) ---
raw[, date := substr(timestamp, 1, 10)]

# --- 3. Find clients with non-zero data from 2011-01-01 ---
jan1 <- raw[date == "2011-01-01"]
nonzero_from_start <- names(which(sapply(
  paste0("MT_", sprintf("%03d", 1:370)),
  function(col) sum(jan1[[col]]) > 0
)))
cat("Clients with data from 2011-01-01:", length(nonzero_from_start), "\n")

# --- 4. Select target client ---
target <- if ("MT_320" %in% nonzero_from_start) "MT_320" else nonzero_from_start[1]
cat("Selected:", target, "\n")

# --- 5. Aggregate to daily kWh (sum of 15-min kW / 4) ---
daily <- raw[
  date >= "2011-01-01" & date <= "2014-12-31",
  .(daily_kwh = sum(get(target)) / 4),
  by = date
][order(date)]

cat("Daily observations:", nrow(daily), "\n")
cat("Date range:", daily$date[1], "to", daily$date[nrow(daily)], "\n")
cat("Zero days:", sum(daily$daily_kwh == 0), "\n")
cat("NA days:  ", sum(is.na(daily$daily_kwh)), "\n")
cat("\nSummary:\n")
print(summary(daily$daily_kwh))

# Flag partial day (2011-01-01 has 95 readings instead of 96 — <2% error, keep)
readings_per_day <- raw[date >= "2011-01-01" & date <= "2014-12-31", .N, by = date]
bad_days <- readings_per_day[N != 96]
if (nrow(bad_days) > 0) {
  cat("\nDays with != 96 readings (DST or boundary):\n")
  print(bad_days)
}

# --- 6. Save ---
saveRDS(daily, "/Users/brian/Desktop/2026_Spring/TSA/Final Project/daily_series.rds")
write.csv(daily, "/Users/brian/Desktop/2026_Spring/TSA/Final Project/daily_series.csv",
          row.names = FALSE)
cat("\nSaved: daily_series.rds / daily_series.csv\n")
print(head(daily, 5))
print(tail(daily, 5))
