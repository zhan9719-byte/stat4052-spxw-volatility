# Sensitivity to the original requirement that tomorrow's quote remain in the
# cleaned OTM universe. Origin-day quotes and strike neighbors stay fixed.
# Use --rebuild-from-raw to regenerate the compact lookup. SPXW_RAW_ZIP
# can point to a local archive in place of downloading the vendor sample.
cutoff <- as.Date("2022-11-01")
q <- read.csv("data/processed/spxw_quotes.csv.gz", stringsAsFactors = FALSE)
q$date <- as.Date(q$date)
calendar <- sort(unique(q$date))
q$target_date <- calendar[match(q$date, calendar) + 1L]
q <- q[!is.na(q$target_date) & q$target_date >= cutoff, ]
q <- q[order(q$date, q$expiration, q$type, q$K), ]
chain <- interaction(q$date, q$expiration, q$type, drop = TRUE)
n <- nrow(q)
keep <- which(c(FALSE, chain[-1L] == chain[-n]) & c(chain[-1L] == chain[-n], FALSE))
lo <- keep - 1L
hi <- keep + 1L
w <- (q$K[keep] - q$K[lo]) / (q$K[hi] - q$K[lo])
stopifnot(all(w > 0 & w < 1))
origin <- data.frame(target_date = q$target_date[keep], contract = q$contract[keep],
                     own = 100 * q$vendor_iv[keep],
                     neighbor = 100 * ((1-w) * q$vendor_iv[lo] + w * q$vendor_iv[hi]))
lookup_file <- "data/processed/eligibility_next_quotes.csv.gz"
archive_sha <- "8517b069f4d41e44f950dc79a3cdab694359b0fae91664190011e39dd8e48b76"
raw_url <- "https://historicaldata.net/file/options_sample_2022H2.zip"
if (!file.exists(lookup_file) || "--rebuild-from-raw" %in% commandArgs(trailingOnly = TRUE)) {
  archive <- Sys.getenv("SPXW_RAW_ZIP", unset = "build/options_sample_2022H2.zip")
  if (!file.exists(archive)) {
    dir.create(dirname(archive), recursive = TRUE, showWarnings = FALSE)
    options(timeout = max(600L, getOption("timeout")))
    download.file(raw_url, archive, mode = "wb")
  }
  stopifnot(identical(digest::digest(file = archive, algo = "sha256"), archive_sha))
  dates <- sort(unique(as.character(origin$target_date)))
  wanted <- c("contract", "quote_date", "bid", "ask", "iv", "iv_flag")
  # Read immutable official CSV members directly. Restriction by origin keys
  # only reduces package size; it never determines who has a valid target.
  read_day <- function(day) {
    member <- paste0("day_by_date/", day, "_options.csv")
    h <- unz(archive, member, open = "r")
    header <- strsplit(readLines(h, n = 1L), ",", fixed = TRUE)[[1]]
    close(h)
    stopifnot(all(wanted %in% header))
    types <- ifelse(header %in% wanted, "character", "NULL")
    h <- unz(archive, member, open = "r")
    on.exit(close(h))
    x <- read.csv(h, colClasses = types, stringsAsFactors = FALSE, na.strings = c("", "NA"))
    keys <- origin$contract[as.character(origin$target_date) == day]
    x <- x[x$contract %in% keys, wanted, drop = FALSE]
    stopifnot(all(x$quote_date == day), !anyDuplicated(x$contract))
    x
  }
  snapshot <- do.call(rbind, lapply(dates, read_day))
  h <- gzfile(lookup_file, "wt"); write.csv(snapshot, h, row.names = FALSE, na = ""); close(h)
}
raw <- read.csv(lookup_file, stringsAsFactors = FALSE, na.strings = c("", "NA"))
key <- function(day, contract) paste(day, contract, sep = "|")
raw_key <- key(raw$quote_date, raw$contract)
origin_key <- key(origin$target_date, origin$contract)
stopifnot(!anyDuplicated(raw_key), !anyDuplicated(origin_key), all(raw_key %in% origin_key))
i <- match(origin_key, raw_key)
has_row <- !is.na(i)
good <- has_row & raw$iv_flag[i] %in% c(0, 1) & is.finite(raw$iv[i]) & raw$iv[i] > 0 &
        is.finite(raw$bid[i]) & is.finite(raw$ask[i]) & raw$bid[i] > 0 & raw$ask[i] >= raw$bid[i]
panel <- readRDS("build/panel.rds")
original <- panel[panel$target_date >= cutoff, ]
original_index <- match(origin_key, key(original$target_date, original$contract))
in_original <- !is.na(original_index)
stopifnot(sum(in_original) == nrow(original), all(good[in_original]),
          max(abs(raw$iv[i[in_original]] * 100 - original$iv_pp[original_index[in_original]] -
                  original$delta_iv[original_index[in_original]])) < 1e-7)
origin$iv_next <- 100 * raw$iv[i]
origin$cohort <- ifelse(in_original, "Original", "Recovered")
daily_scores <- function(which_rows, label) {
  x <- origin[which_rows, ]
  per_day <- aggregate(cbind(persistence_mae = abs(x$iv_next - x$own),
                             interpolation_mae = abs(x$iv_next - x$neighbor),
                             n = rep(1, nrow(x))), list(date = x$target_date), sum)
  per_day$persistence_mae <- per_day$persistence_mae / per_day$n
  per_day$interpolation_mae <- per_day$interpolation_mae / per_day$n
  per_day$cohort <- label
  per_day$gain <- per_day$persistence_mae - per_day$interpolation_mae
  per_day
}
all_days <- rbind(daily_scores(good & in_original, "Original"),
                  daily_scores(good & !in_original, "Recovered"), daily_scores(good, "Combined"))
summary_rows <- lapply(c("Original", "Recovered", "Combined"), function(label) {
  g <- all_days[all_days$cohort == label, ]
  data.frame(cohort = label, rows = sum(g$n), days = nrow(g),
             persistence_mae = mean(g$persistence_mae), interpolation_mae = mean(g$interpolation_mae),
             gain = mean(g$gain))
})
eligibility <- do.call(rbind, summary_rows)
stopifnot(eligibility$rows[1] == 84362, sum(eligibility$rows[1:2]) == eligibility$rows[3])
write.csv(all_days, "results/eligibility_daily.csv", row.names = FALSE)
write.csv(eligibility, "results/eligibility_summary.csv", row.names = FALSE)
write.csv(data.frame(origin_bracketed = nrow(origin), original = sum(in_original),
                     recovered = sum(good & !in_original), raw_absent = sum(!has_row),
                     unusable_raw_quote = sum(has_row & !good)), "results/eligibility_flow.csv", row.names = FALSE)
print(eligibility, row.names = FALSE)
