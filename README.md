# bird_scrapper

R scraper for bird species datasets saved as parquet.

This repository currently contains an iNaturalist-based scraper for bird species observed in Rio de Janeiro state, Brazil.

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

Run a small sample:

```bash
Rscript scripts/scrape_inaturalist_birds_rj.R \
  --limit 5 \
  --output data/processed/inaturalist_birds_rj_sample.parquet
```

Optional flags:

```bash
Rscript scripts/scrape_inaturalist_birds_rj.R \
  --place-id 13333 \
  --output data/processed/inaturalist_birds_rj.parquet \
  --max-photos 5 \
  --photo-size large \
  --delay 1.1 \
  --per-page 200 \
  --max-media-pages 3 \
  --user-agent "bird_scrapper/1.0 (contact: your-email-or-inat-user)" \
  --daily-request-budget 10000 \
  --limit 20
```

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
- limiting per-species media paging and aborting if the estimated request count exceeds the daily budget

The current repository outputs are:

- `data/processed/inaturalist_birds_rj.parquet`
- `data/processed/inaturalist_birds_rj_sample.parquet`
