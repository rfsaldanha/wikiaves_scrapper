# wikiaves_scrapper

R scrapers for bird species datasets saved as parquet.

## iNaturalist Usage

Run the iNaturalist scraper for bird species observed in Rio de Janeiro state:

```bash
Rscript scripts/scrape_inaturalist_birds_rj.R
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
  --user-agent "wikiaves_scrapper/1.0 (contact: your-email-or-inat-user)" \
  --daily-request-budget 10000 \
  --limit 20
```

The output parquet contains one row per species with:

- `common_name` in Brazilian Portuguese when available from iNaturalist
- `scientific_name`
- `family`
- `photo_urls` as a list-column with up to 5 CC-BY variant image URLs from the species page gallery (`taxon_photos`) in the selected iNaturalist size variant, defaulting to `large`
- `sound_url` with one CC-BY variant recording URL when available
- `description_paragraph` with a one-paragraph introduction from Portuguese Wikipedia when available
- `description_url` with the full Portuguese Wikipedia page link

The script is configured to follow iNaturalist developer guidance by:

- using a custom `User-Agent`
- defaulting to about 1 request per second
- using `per_page=200` and batched taxon lookups
- limiting per-species media paging and aborting if the estimated request count exceeds the daily budget
