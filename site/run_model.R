#!/usr/bin/env Rscript
# =============================================================================
# Run the tariff model for the web page, within a GitHub runner's memory
# =============================================================================
#
# Does the same work as
#   Rscript src/pipeline/00_build_timeseries.R --full --skip-release-check
# with one difference: it never combines every revision into the single
# rate_timeseries.rds panel (about 326 million rows, far more memory than a
# GitHub runner has). Instead it builds each revision's snapshot as usual, then
# computes the daily series one snapshot at a time with the model's own
# streaming function, build_daily_aggregates_streaming(), which the model's
# authors note gives identical results.
#
# Writes the same daily CSVs as the normal build, to output/actual/daily/.
#
# Usage (from the repo root): Rscript site/run_model.R
# =============================================================================

suppressPackageStartupMessages({
  library(here)
  library(tidyverse)
})

# Sourcing (rather than running) these files loads their functions without
# running their command-line entry points.
suppressMessages({
  source(here('src', 'pipeline', '00_build_timeseries.R'))
  source(here('src', 'pipeline', '09_daily_series.R'))
  source(here('src', 'io', 'build_import_weights.R'))
  source(here('src', 'io', 'build_panel_import_weights.R'))
  source(here('src', 'io', 'quality_report.R'))
})

use_policy_dates <- TRUE

# --- Replace the combine step ---------------------------------------------------
# build_full_timeseries() calls assemble_timeseries() once every snapshot is on
# disk. This replacement keeps its checks and bookkeeping (completeness gate,
# synthetic-revision table, metadata) and skips building the combined panel.
assemble_timeseries <- function(output_dir, rev_dates, pp_build,
                                last_successful_rev = NULL, scenario = 'baseline',
                                expected_revisions = NULL, allow_partial = FALSE) {
  message('\n', strrep('=', 60))
  message('Skipping the combined time series (site/run_model.R); daily series will stream from snapshots')
  snaps <- list.files(output_dir, pattern = '^snapshot_.*\\.rds$')
  on_disk <- sub('^snapshot_(.*)\\.rds$', '\\1', snaps)
  missing <- setdiff(expected_revisions %||% character(0), on_disk)
  if (length(missing) > 0 && !allow_partial) {
    stop(length(missing), ' revision(s) failed to build: ', paste(missing, collapse = ', '),
         '. Their snapshots are missing from ', output_dir, '.')
  }
  synth <- save_synthetic_revision_dates(rev_dates, output_dir)
  metadata <- list(
    last_revision = last_successful_rev,
    last_build_time = Sys.time(),
    n_revisions = length(on_disk),
    scenario = scenario
  )
  if (nrow(synth) > 0) {
    metadata$synthetic_revisions <- synth %>%
      select(revision, effective_date) %>%
      mutate(effective_date = as.character(effective_date))
  }
  saveRDS(metadata, file.path(output_dir, 'metadata.rds'))
  message('  ', length(on_disk), ' snapshots on disk')
  list(metadata = metadata, timeseries_path = NA_character_, output_dir = output_dir)
}

started <- Sys.time()

# --- Same preparation as the normal build ---------------------------------------
tryCatch(
  download_missing_revisions(),
  error = function(e) message('Download check failed: ', conditionMessage(e))
)
ensure_import_weights()

# --- Build every revision's snapshot ----------------------------------------------
result <- build_full_timeseries(start_from = NULL,
                                use_policy_dates = use_policy_dates,
                                allow_partial = FALSE)

# --- Daily series, one snapshot at a time --------------------------------------------
message('\n', strrep('=', 70))
message('DAILY SERIES (streaming from snapshots)')
message(strrep('=', 70))

pp <- load_policy_params(use_policy_dates = use_policy_dates)
timeline <- load_revision_dates(use_policy_dates = use_policy_dates)
synth_path <- file.path(result$output_dir, 'synthetic_revisions.rds')
if (file.exists(synth_path)) timeline <- dplyr::bind_rows(timeline, readRDS(synth_path))
timeline <- backfill_archive_rev_id(timeline)

weight_plan <- resolve_daily_weight_plan(
  hts_as_of_dates = hts_as_of_dates_from_timeline(timeline))
message('Daily weights: method=', weight_plan$weight_method, ' mode=', weight_plan$weight_mode)

daily <- build_daily_aggregates_streaming(
  snapshot_dir = result$output_dir,
  rev_dates = timeline,
  imports = weight_plan$imports,
  imports_fn = weight_plan$imports_fn,
  hts_as_of_dates = weight_plan$hts_as_of_dates,
  policy_params = pp
)
save_daily_outputs(daily)

# --- Quality report (off unless RUN_QUALITY_REPORT=1; the page doesn't use it) ---------
if (identical(Sys.getenv('RUN_QUALITY_REPORT'), '1')) {
  tryCatch(
    run_quality_report(snapshot_dir = result$output_dir, rev_dates = timeline),
    error = function(e) message('Quality report failed: ', conditionMessage(e))
  )
}

message(sprintf('\nModel run complete in %.0f minutes.',
                as.numeric(difftime(Sys.time(), started, units = 'mins'))))
