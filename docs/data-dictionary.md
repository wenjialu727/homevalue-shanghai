# Data dictionary

Cleaned analysis table: `data/processed/housing_clean.csv`
26,131 rows × 14 columns, no missing values, UTF-8, comma separated.
Raw table `data/raw/sh.csv` is GBK encoded, 28,201 rows × 9 columns.

| Field | Type | Unit / levels | Range in cleaned data | Source and rule |
|---|---|---|---|---|
| `community` | string | 6,280 levels | — | raw; grouping variable of the mixed-effects model |
| `district` | string | 15 levels | 14 districts with 1,374–1,999 rows, Jing'an 38 rows | raw; Chongming and Jinshan removed (21 rows) |
| `layout` | string | e.g. `2室1厅` | — | raw; descriptive use only, not a model feature |
| `bedrooms` | integer | rooms | 1–6 | raw |
| `living_rooms` | integer | rooms | 0–4 | raw |
| `area` | numeric | m² | 31.42–348.02 | raw; winsorized at 1%/99% (524 rows changed) |
| `floor_zone` | string | low / mid / high | 3 levels | raw; relative to total floors |
| `total_floors` | integer | floors | 1–? | raw |
| `south_facing` | logical | TRUE / FALSE | — | derived from `orientation`; missing filled by district mode (1,301 rows) |
| `built_year` | integer | year | 1912–2016 | raw; 6,216 missing filled by community median → district median → global median (5,797 rows) |
| `building_age` | integer | years | 1–105 | derived: 2017 − `built_year` |
| `total_price_w` | numeric | 10k CNY | 122–2,500 | raw; winsorized at 1%/99% (496 rows changed); regression response |
| `unit_price` | numeric | CNY/m² | — | derived: `total_price_w` × 10000 / `area`; label construction only, never a feature |
| `rel_area` | numeric | ratio | — | derived: `area` / community median area computed on the training split only |

## Notes

- `unit_price` is excluded from all feature matrices. Using it to predict
  "below community median unit price" gives AUC 0.985, i.e. label leakage.
- `rel_area` is computed inside each training split and applied unchanged to the
  matching test split; the full pipeline does not leak test information.
- 388 rows (1.5%) are affected by winsorization; 141 of them hit both the area
  and the total-price cap.
- `building_age` uses 2017 as the base year. For any other base year, subtract
  the base year from `built_year` instead of reusing this column.

## Label definition (classification tasks)

A listing is labelled 1 when its `unit_price` is below the median `unit_price`
of its community. Only communities with at least 5 listings are kept:
17,433 rows, 1,738 communities, 46.84% positive rate (66.7% of all listings).

## Related files

- `data/processed/preprocess_log.txt` — every cleaning step with row counts
- `results/community_medians.csv` — community median unit price and area
- `results/label_deadzone.csv` — label sensitivity at ±2% and ±5% dead zones
