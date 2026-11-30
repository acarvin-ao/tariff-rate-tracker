# Tariff page

A single web page that shows the tracker's results: the average U.S. tariff rate
over time, its breakdown by legal authority, rates for every trading partner, and
a list of what changed on which day.

| File | What it is |
|---|---|
| `index.html` | The page. Plain HTML and JavaScript, no libraries. |
| `build_site_data.R` | Turns the model's daily series (`output/actual/daily/*.csv`) and `config/revision_dates.csv` into `data/tariffs.json`. |
| `data/tariffs.json` | Written by the workflow; the page loads it. |

## How it updates

`.github/workflows/tariff-page.yml` runs once a day. It merges in the latest
changes from `Budget-Lab-Yale/tariff-rate-tracker`, and if anything under
`src/`, `config/`, `resources/` or `data/` changed since the last build, it reruns
the model (`00_build_timeseries.R --full`), rewrites `data/tariffs.json`, commits
it and republishes the page. If nothing changed it skips the model run.
Editing `index.html` and pushing republishes the page without rerunning the model.

To force a model run: Actions tab, **Tariff page**, **Run workflow**, tick
"Rerun the model even if nothing changed".

## One-time setup

1. Actions tab: enable workflows for this fork.
2. Settings, Pages: set **Source** to **GitHub Actions**.
3. Push this folder (or run the workflow by hand). The first run builds the
   import weights from Census data and runs the full model, which can take
   a few hours.

## Building it locally

```bash
Rscript src/pipeline/00_build_timeseries.R --full
Rscript site/build_site_data.R
cd site && python -m http.server
# open http://localhost:8000
```

The page has to be served over HTTP; opening `index.html` straight from disk
won't load the data file.
