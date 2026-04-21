# bird_scrapper

R scraper for bird species datasets saved as parquet.

This repository currently contains an iNaturalist-based scraper for bird species observed in Brazilian states, saving one parquet file per state.

## Requirements

Install these R packages before running the scraper:

```r
install.packages(c("arrow", "curl", "dplyr", "jsonlite", "purrr", "stringr", "tibble"))
```

The script also calls the system `curl` binary as a fallback for some Wikipedia requests.

## Usage

Run the default full export for Rio de Janeiro state:

```bash
Rscript scripts/scrape_inaturalist_birds_rj.R
```

This writes:

- `data/processed/inaturalist_birds_rj.parquet`

Run another state by acronym:

```bash
Rscript scripts/scrape_inaturalist_birds_rj.R --state SP
```

This writes:

- `data/processed/inaturalist_birds_sp.parquet`

Run a small sample:

```bash
Rscript scripts/scrape_inaturalist_birds_rj.R \
  --state RJ \
  --limit 5 \
  --output data/processed/inaturalist_birds_rj_sample.parquet
```

Example with optional flags:

```bash
Rscript scripts/scrape_inaturalist_birds_rj.R \
  --state MG \
  --output data/processed/inaturalist_birds_mg.parquet \
  --max-photos 5 \
  --photo-size large \
  --delay 1.1 \
  --per-page 200 \
  --max-media-pages 3 \
  --user-agent "bird_scrapper/1.0 (contact: your-email-or-inat-user)" \
  --daily-request-budget 10000 \
  --limit 20
```

Optional flags:

- `--state` Brazilian state acronym used to resolve the iNaturalist state place and default output path. Default: `RJ`
- `--place-id` override the resolved iNaturalist place id manually when needed
- `--output` custom parquet path. By default the script writes `data/processed/inaturalist_birds_<state>.parquet`
- `--limit`, `--max-photos`, `--photo-size`, `--delay`, `--per-page`, `--max-media-pages`, `--user-agent`, `--daily-request-budget`

## Output Schema

The output parquet contains one row per species with:

- `common_name` in Brazilian Portuguese when available from iNaturalist
- `scientific_name`
- `family`
- `photo_urls` as a list-column with up to 5 CC-BY variant image URLs from the species page gallery (`taxon_photos`) in the selected iNaturalist size variant, defaulting to `large`
- `sound_url` with one CC-BY variant recording URL when available
- `description_paragraph` with a one-paragraph introduction from Portuguese Wikipedia when available
- `description_url` with the full Portuguese Wikipedia page link

## Notes

The script is configured to follow iNaturalist developer guidance by:

- using a custom `User-Agent`
- defaulting to about 1 request per second
- using `per_page=200` and batched taxon lookups
- reusing species rows already present in existing non-sample parquet files under `data/processed` before fetching new media and descriptions
- limiting per-species media paging and aborting if the estimated request count exceeds the daily budget

The current repository outputs are:

- `data/processed/inaturalist_birds_rj.parquet`
- `data/processed/inaturalist_birds_rj_sample.parquet`
