# Did better village roads change life in rural Andhra Pradesh?
By Tarun Kumar Bandi, A student at Krea University

This study looks at village roads upgraded under PMGSY (a national rural roads programme), mostly between 2002 and 2010.
It adapts the method of Vu and Yamada's study of rural roads in Cambodia, using public data.

## What the data tells us

- Upgraded villages were already bigger, more literate and better irrigated before the upgrade, so simple comparisons can mislead.
- **Night light:** no clear change that can be trusted. The simple drop goes away once similar villages are compared or the earlier trend is removed.
- **Jobs, literacy, irrigation (2001 to 2011):** no clear change.
- **Crop greenness:** no clear change.
- **Housing, spending, poverty, piped water:** no clear difference (measured once, after the upgrades).
- **Air pollution:** a very small rise (under 1% in the main estimate) that does not hold up once earlier trends are allowed for.

"No clear change" does not mean the roads did nothing. The effect could be small, slow, or in something not measured here.

## What is in this folder

| Folder | What is inside |
|---|---|
| `data/` | Small, ready-to-use data files. `what_each_column_means.csv` explains every column. |
| `code/` | The analysis, run in R. |
| `code/data_preparation/` | How the data files were made from the raw downloads. |
| `results/` | Tables, graphs and the supporting document. |

| Data file | One row is |
|---|---|
| `village_profile_2001_2011.csv` | a village |
| `village_living_standards.csv` | a village |
| `night_light_by_year.csv` | an upgraded village in one year |
| `air_pollution_by_year.csv` | an upgraded village in one year |
| `crop_greenness_by_year.csv` | an upgraded village in one year |

## Run the analysis

1. Install R and RStudio.
2. Run once in the R console: `install.packages(c("did", "fixest", "ggplot2", "data.table", "officer", "flextable", "HonestDiD"))`
3. Open `code/3_supporting_document.R`.
4. Choose Session > Set Working Directory > To Source File Location, then click **Source**.

Everything is written to `results/`.

## Rebuild the data from raw files (optional)

The raw downloads are not included because they are several gigabytes. Download them from
https://www.devdatalab.org/shrug_download/ and keep each in its own `shrug-...` folder.
Copy the scripts to the top of that raw data folder and run them in this order:

1. `combine_raw_files.py`
2. `build_village_dataset.py`
3. `build_study_files.py`
4. `cut_village_map.py`, then `download_crop_greenness.js` in Google Earth Engine
5. `make_plain_language_data.py`, which renames and trims the files into `data/`

The scripts in steps 1 to 3 use the file names they were first written with.

## Limits

- Villages are matched to roads using road records, not distance on a map.
- Yearly data exists only for night light, air pollution and crop greenness.
- Crop greenness starts in 2000 and is a rough sign of crop growth, not yield.
- Results show links over time. They are not proof that roads caused anything.

## Credit

- Data: SHRUG (Development Data Lab) and NASA MODIS. See `data/data_sources.bib` and `data/DATA_LICENCE.md`.
- Method: Vu and Yamada (2026), *Review of Development Economics* 30(1), 78-90; Callaway and Sant'Anna (2021); Sun and Abraham (2021).
