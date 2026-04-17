# wikiaves_scrapper

R scraper for WikiAves species data.

## Usage

Run the scraper for Rio de Janeiro and write the result as parquet:

```bash
Rscript scripts/scrape_wikiaves.R
```

Optional flags:

```bash
Rscript scripts/scrape_wikiaves.R \
  --state RJ \
  --output data/processed/wikiaves_species_rj.parquet \
  --max-photos 5 \
  --delay 0.15 \
  --limit 20
```

The output parquet contains one row per species with:

- `common_name`
- `scientific_name`
- `brief_description`
- `photo_urls` as a list-column with multiple image links
- `audio_url` with one recording link when available
