# =============================================================================
# Build the data file for the tariff tracker web page (site/index.html)
# =============================================================================
#
# Reads the daily series the pipeline writes to output/actual/daily/ and the
# revision log in config/revision_dates.csv, and writes one compact JSON file,
# site/data/tariffs.json, which the page loads.
#
# Daily series only change when a revision takes effect, so every series is
# stored as change points (the first day, each day a value changes, the last
# day). The page redraws them as step lines.
#
# Usage (from the repo root, after the pipeline has run):
#   Rscript site/build_site_data.R
#   Rscript site/build_site_data.R --daily-dir output/actual/daily --out site/data/tariffs.json
#
# Dependencies: base R + jsonlite (already required by the pipeline).
# =============================================================================

suppressPackageStartupMessages(library(jsonlite))
invisible(Sys.setlocale('LC_CTYPE', 'C.UTF-8'))

args <- commandArgs(trailingOnly = TRUE)
arg_value <- function(flag, default) {
  i <- match(flag, args)
  if (is.na(i) || i == length(args)) default else args[i + 1]
}

daily_dir    <- arg_value('--daily-dir', 'output/actual/daily')
revs_path    <- arg_value('--revisions', 'config/revision_dates.csv')
weights_path <- arg_value('--weights', 'data/weights/hs10_by_country_gtap_2024_con.rds')
out_path     <- arg_value('--out', 'site/data/tariffs.json')

read_daily <- function(name) {
  path <- file.path(daily_dir, paste0(name, '.csv'))
  if (!file.exists(path)) stop('Missing ', path, ' - did the pipeline finish its daily series step?')
  header <- names(read.csv(path, nrows = 1, check.names = FALSE))
  classes <- c(date = 'character', country = 'character')
  df <- read.csv(path, stringsAsFactors = FALSE, check.names = FALSE, encoding = 'UTF-8',
                 colClasses = classes[names(classes) %in% header])
  df <- df[order(df$date), , drop = FALSE]
  df
}

has_values <- function(x) !is.null(x) && any(!is.na(x))

#' Indices of rows where any of `cols` changes from the previous row (plus the
#' first and last row). Values are rounded first so float noise is not a change.
change_points <- function(df, cols, digits = 6) {
  n <- nrow(df)
  if (n <= 2) return(seq_len(n))
  keep <- rep(FALSE, n)
  keep[c(1, n)] <- TRUE
  for (cl in cols) {
    v <- round(df[[cl]], digits)
    v[is.na(v)] <- -999
    keep[-1] <- keep[-1] | (v[-1] != v[-n])
  }
  which(keep)
}

# --- Overall ------------------------------------------------------------------
overall <- read_daily('daily_overall')
weighted <- has_values(overall$weighted_etr)

pick <- function(df, weighted_col, unweighted_col) {
  if (weighted && weighted_col %in% names(df) && has_values(df[[weighted_col]])) df[[weighted_col]]
  else df[[unweighted_col]]
}

ov <- data.frame(
  date    = overall$date,
  rev     = overall$revision,
  total   = pick(overall, 'weighted_etr', 'mean_total_all_pairs'),
  added   = pick(overall, 'weighted_etr_additional', 'mean_additional_all_pairs'),
  stringsAsFactors = FALSE
)
ov_idx <- change_points(ov, c('total', 'added'))
overall_rows <- lapply(ov_idx, function(i)
  list(ov$date[i], round(ov$total[i], 6), round(ov$added[i], 6), ov$rev[i]))

series_start <- min(ov$date)
series_end   <- max(ov$date)

# --- By authority ---------------------------------------------------------------
auth <- read_daily('daily_by_authority')
auth_labels <- c(
  base = 'Normal (MFN) duties', `232` = 'Section 232', `301` = 'Section 301 (China)',
  s301br = 'Section 301 (Brazil)', s301ec = 'Section 301 (excess capacity)',
  ieepa = 'IEEPA reciprocal', fentanyl = 'IEEPA fentanyl', s122 = 'Section 122',
  s338 = 'Section 338 (Canada)', section_201 = 'Section 201 safeguards', other = 'Other'
)
prefix <- if (weighted && has_values(auth$etr_232)) 'etr_' else 'mean_'
auth_keys <- names(auth_labels)[paste0(prefix, names(auth_labels)) %in% names(auth)]
# Drop layers that never carry any rate (keeps the legend honest).
auth_keys <- auth_keys[vapply(auth_keys, function(k) {
  v <- auth[[paste0(prefix, k)]]; any(!is.na(v) & abs(v) > 1e-7)
}, logical(1))]
auth_df <- auth[, c('date', paste0(prefix, auth_keys)), drop = FALSE]
names(auth_df) <- c('date', auth_keys)
for (k in auth_keys) auth_df[[k]][is.na(auth_df[[k]])] <- 0
auth_idx <- change_points(auth_df, auth_keys)
authority_rows <- lapply(auth_idx, function(i)
  c(list(auth_df$date[i]), as.list(unname(round(unlist(auth_df[i, auth_keys]), 6)))))

# --- By country ------------------------------------------------------------------
ctry <- read_daily('daily_by_country')
ctry$country <- sprintf('%04d', as.integer(ctry$country))
ctry <- ctry[ctry$country != '1000', , drop = FALSE]   # the U.S. itself
ctry_weighted <- weighted && has_values(ctry$weighted_etr)
ctry$rate <- if (ctry_weighted) ctry$weighted_etr else ctry$mean_total_all_pairs
if (ctry_weighted) {
  # Countries with no 2024 imports have no weighted rate; fall back so they still list.
  miss <- is.na(ctry$rate)
  ctry$rate[miss] <- ctry$mean_total_all_pairs[miss]
}

imports_by_country <- NULL
if (file.exists(weights_path)) {
  w <- tryCatch(readRDS(weights_path), error = function(e) NULL)
  if (!is.null(w) && all(c('cty_code', 'imports') %in% names(w))) {
    agg <- tapply(w$imports, sprintf('%04d', as.integer(w$cty_code)), sum, na.rm = TRUE)
    imports_by_country <- agg / 1e9
  }
}

countries <- lapply(split(ctry, ctry$country), function(d) {
  d <- d[order(d$date), , drop = FALSE]
  idx <- change_points(d, 'rate', digits = 5)
  code <- d$country[1]
  grp <- d$country_abbr[1]
  imp <- if (!is.null(imports_by_country) && code %in% names(imports_by_country))
    round(unname(imports_by_country[code]), 3) else NULL
  list(
    c = code,
    n = d$country_name[1],
    g = if (is.na(grp) || grp %in% c('', 'NA')) NULL else grp,
    imp = imp,
    w = isTRUE(ctry_weighted) && has_values(d$weighted_etr),
    p = lapply(idx, function(i) list(d$date[i], round(d$rate[i], 5)))
  )
})
countries <- unname(countries)

# --- Events (what changed) -------------------------------------------------------
shorten <- function(txt) {
  t <- gsub('->', '\u2192', trimws(txt), fixed = TRUE)
  cut_at <- function(s, pat) {
    m <- regexpr(pat, s, fixed = TRUE)
    if (m > 8) substr(s, 1, m - 1) else s
  }
  for (p in c(' (', '; ', '. ')) t <- cut_at(t, p)
  if (nchar(t) > 110) t <- cut_at(t, ': ')
  if (nchar(t) > 110) t <- paste0(substr(t, 1, 107), '\u2026')
  t
}

revs <- read.csv(revs_path, stringsAsFactors = FALSE, na.strings = c('NA', ''), encoding = 'UTF-8')
first_day <- tapply(ov$date, ov$rev, min)
total_on <- setNames(ov$total, ov$date)
rate_change <- function(day) {
  prev <- format(as.Date(day) - 1, '%Y-%m-%d')
  if (!(day %in% names(total_on)) || !(prev %in% names(total_on))) return(NULL)
  round(unname(total_on[day] - total_on[prev]), 6)
}

events <- list()
for (i in seq_len(nrow(revs))) {
  r <- revs[i, ]
  # Only revisions that are actually in this build (newer ones are not built yet).
  if (is.na(r$policy_event) || r$revision == 'basic' || !(r$revision %in% names(first_day))) next
  day <- unname(first_day[r$revision])
  events[[length(events) + 1]] <- list(
    rev = r$revision, d = day, t = shorten(r$policy_event),
    note = trimws(r$policy_event), dr = rate_change(day)
  )
}
# Every other day the average moves (a start or end date written into an earlier
# revision, such as a 150-day limit running out) gets a generic entry, so each
# step in the chart has an explanation.
covered <- vapply(events, `[[`, '', 'd')
for (i in ov_idx[-c(1, length(ov_idx))]) {
  day <- ov$date[i]
  dr <- rate_change(day)
  if (day %in% covered || is.null(dr) || abs(dr) < 1e-5) next
  events[[length(events) + 1]] <- list(
    rev = ov$rev[i], d = day,
    t = 'A start or end date set in an earlier revision takes effect',
    note = NULL, dr = dr
  )
}
events <- events[order(vapply(events, `[[`, '', 'd'), decreasing = TRUE)]

# --- Metadata --------------------------------------------------------------------
last_rev <- tail(ov$rev, 1)
last_real <- tail(revs$revision[revs$revision %in% ov$rev], 1)
through_rev <- if (length(last_real)) last_real else last_rev
through_date <- if (through_rev %in% names(first_day)) unname(first_day[through_rev]) else NA

git_sha <- Sys.getenv('GITHUB_SHA', '')
if (!nzchar(git_sha)) git_sha <- tryCatch(
  system('git rev-parse HEAD', intern = TRUE, ignore.stderr = TRUE), error = function(e) '')

out <- list(
  meta = list(
    generated_at = format(Sys.time(), '%Y-%m-%dT%H:%M:%SZ', tz = 'UTC'),
    weighted = weighted,
    series_start = series_start,
    series_end = series_end,
    through_revision = through_rev,
    through_date = through_date,
    source_commit = if (length(git_sha)) git_sha[1] else '',
    fingerprint = Sys.getenv('SITE_FINGERPRINT', ''),
    repo = Sys.getenv('GITHUB_REPOSITORY', '')
  ),
  overall = list(cols = c('date', 'total', 'added', 'rev'), rows = overall_rows),
  authority = list(keys = auth_keys, labels = as.list(auth_labels[auth_keys]),
                   rows = authority_rows),
  countries = countries,
  events = events
)

dir.create(dirname(out_path), recursive = TRUE, showWarnings = FALSE)
writeLines(toJSON(out, auto_unbox = TRUE, null = 'null', na = 'null', digits = NA),
           out_path, useBytes = TRUE)

message(sprintf('Wrote %s (%s KB): %d overall points, %d authority points, %d countries, %d events. Weighted: %s. Data through %s.',
                out_path, format(round(file.size(out_path) / 1024)), length(overall_rows),
                length(authority_rows), length(countries), length(events), weighted, through_rev))
