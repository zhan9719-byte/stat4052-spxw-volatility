# Rebuild the modeling cohort from the supplied local panel.
# Run scripts from the project root.
input <- "data/processed/spxw_quotes.csv.gz"
expected_hash <- "7a5538aa65d229a2c224e8a590c40ab56c7d3a0dd3f1bb4b3d292338c4ba337b"
stopifnot(file.exists(input))
if (!identical(digest::digest(file = input, algo = "sha256"), expected_hash)) {
  # Gzip headers can change when the same upstream CSV is compressed again.
  expected_size <- 79419738L
  h <- gzfile(input, "rb")
  contents <- tryCatch(readBin(h, "raw", n = expected_size + 1L), finally = close(h))
  stopifnot(length(contents) == expected_size,
            identical(digest::digest(contents, algo = "sha256", serialize = FALSE),
                      "5f6ad8a168875aea98018fb03087372e553c994d887a793a626529ecf505987e"))
  rm(contents)
}
dir.create("build", showWarnings = FALSE)
dir.create("results", showWarnings = FALSE)

q <- read.csv(input, stringsAsFactors = FALSE)
q$date <- as.Date(q$date)
q$expiration <- as.Date(q$expiration)
calendar <- sort(unique(q$date))
required <- c("date", "expiration", "contract", "type", "K", "S", "T", "F",
              "bid", "ask", "log_moneyness", "vendor_iv")
stopifnot(all(required %in% names(q)), !anyNA(q[required]), nrow(q) == 303205L,
          length(calendar) == 127L, min(calendar) == as.Date("2022-07-01"),
          max(calendar) == as.Date("2022-12-30"),
          !anyDuplicated(q[c("date", "contract")]),
          !anyDuplicated(q[c("date", "expiration", "type", "K")]),
          all(q$type %in% c("put", "call")), all(is.finite(q$vendor_iv)),
          all(q$vendor_iv > 0), all(q$K > 0 & q$S > 0 & q$T > 0),
          all(q$bid >= 0.5 & q$ask >= q$bid),
          max(abs(q$log_moneyness - log(q$K / q$F))) < 1e-7)

# Sorting the entire observation-day surface allows a neighbor that disappears
# tomorrow to inform a forecast today. A boundary row must never wrap groups.
q <- q[order(q$date, q$expiration, q$type, q$K), required]
n <- nrow(q)
same_prev <- c(FALSE, q$date[-1L] == q$date[-n] &
                      q$expiration[-1L] == q$expiration[-n] &
                      q$type[-1L] == q$type[-n])
same_next <- c(same_prev[-1L], FALSE)
bracketed <- same_prev & same_next

# Keys use the common market calendar. A contract returning after a gap cannot
# create a longer-horizon pair. Only the future IV enters, solely as response.
day_id <- match(q$date, calendar)
key <- paste(day_id, q$contract, sep = "|")
tomorrow <- match(paste(day_id + 1L, q$contract, sep = "|"), key)
paired <- !is.na(tomorrow)
keep <- which(bracketed & paired)
lower <- keep - 1L
upper <- keep + 1L
stopifnot(all(q$K[lower] < q$K[keep]), all(q$K[keep] < q$K[upper]),
          all(q$contract[tomorrow[keep]] == q$contract[keep]),
          all(q$date[tomorrow[keep]] == calendar[day_id[keep] + 1L]))
w <- (q$K[keep] - q$K[lower]) / (q$K[upper] - q$K[lower])
iv_interpolated <- (1 - w) * q$vendor_iv[lower] + w * q$vendor_iv[upper]

panel <- q[keep, c("date", "contract", "expiration", "type", "K", "S",
                    "log_moneyness", "T")]
panel$target_date <- q$date[tomorrow[keep]]
panel$delta_iv <- 100 * (q$vendor_iv[tomorrow[keep]] - q$vendor_iv[keep])
panel$iv_pp <- 100 * q$vendor_iv[keep]
panel$is_put <- as.integer(q$type[keep] == "put")
panel$rel_spread <- (q$ask[keep] - q$bid[keep]) / ((q$ask[keep] + q$bid[keep]) / 2)
panel$interp_gap <- 100 * (iv_interpolated - q$vendor_iv[keep])
panel$bracket_width <- (q$K[upper] - q$K[lower]) / q$S[keep]
panel$neighbor_slope <- (q$vendor_iv[upper] - q$vendor_iv[lower]) / panel$bracket_width
# Slope = change in IV (in percentage points) per 1%-of-spot strike increase.
rownames(panel) <- NULL
training <- panel$target_date < as.Date("2022-11-01")
stopifnot(all(vapply(panel[vapply(panel, is.numeric, logical(1))],
                     function(x) all(is.finite(x)), logical(1))),
          sum(paired) == 264989L, nrow(panel) == 260133L,
          sum(training) == 175771L, sum(!training) == 84362L,
          all(panel$rel_spread <= 0.2500001), !anyNA(panel),
          !anyDuplicated(panel[c("contract", "target_date")]))
saveRDS(panel, "build/panel.rds", compress = FALSE)

flow <- data.frame(
  stage = c("All supplied cleaned quotes", "Origin has a next market date",
            "Same contract observed on next market date",
            "Two-sided origin bracket and next-day quote",
            "Final cohort: development target dates",
            "Final cohort: held-out target dates"),
  rows = c(nrow(q), sum(day_id < length(calendar)), sum(paired), nrow(panel),
           sum(training), sum(!training))
)
write.csv(flow, "results/cohort_flow.csv", row.names = FALSE)
by_month <- split(panel, format(panel$target_date, "%Y-%m"))
monthly <- do.call(rbind, lapply(names(by_month), function(month) {
  x <- by_month[[month]]
  data.frame(target_month = month, dates = length(unique(x$target_date)),
             pairs = nrow(x), contracts = length(unique(x$contract)),
             share_put = mean(x$is_put), median_iv_pp = median(x$iv_pp),
             median_delta_pp = median(x$delta_iv))
}))
write.csv(monthly, "results/cohort_by_month.csv", row.names = FALSE)
print(flow, row.names = FALSE)
