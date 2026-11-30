# Rt_Dengue

R code that estimates the daily reproduction number (R_t) of dengue in Ho Chi
Minh City from 2017-01-01 to 2025-12-31, for the whole city and for each of
the 168 communes/wards. It compares four methods:

| Method | Generation interval | Estimator |
|---|---|---|
| ti-Rt, EpiEstim | Temperature-independent (Codeço et al.), max 35 days | EpiEstim, 14-day window |
| ti-Rt, EpiFilter | Same as above | EpiFilter |
| td-Rt, EpiFilter | Temperature-dependent EIP | EpiFilter |
| td-Rt, SS | Mills et al. (2025), Siraj et al. (2017) parameters | EpiFilter |

Background and literature: [NOTES.md](NOTES.md). Method rules and
details for code changes: [AGENTS.md](AGENTS.md).

## 1. Set up

1. Get the code with the EpiFilter submodule (`package/EpiFilter`):

   ```sh
   git clone --recurse-submodules <repo-url>
   # or, in an existing clone:
   git submodule update --init package/EpiFilter
   ```

   Optional: keep only the R files of EpiFilter in the working tree:
   `git -C package/EpiFilter sparse-checkout set "R files/main"`.
2. Install **R 4.5.1**. `renv.lock` records this version. With another R
   version, renv uses a different package library.
3. Install the system libraries for `sf` and `stars`: GDAL, GEOS, PROJ and
   netCDF.
4. Open R 4.5.1 in the project root. `.Rprofile` activates renv. Install
   the packages once:

   ```r
   renv::restore()
   ```

   A download can fail with curl error 35 (connection reset). Run
   `renv::restore()` again; renv keeps the files that it already downloaded.

## 2. Get the data

These files are in the repository:

- `data/spatial_data/gisvn/HCM-1.*` and `HCM-2.*`: boundaries of the city and
  of the 168 communes/wards.
- `data/weather/HCM-2-2017-2025-era5.core_daily.nc`: ERA5 temperatures by
  commune/ward.

The case file is **not** in the repository. Get
`data/incidence_geocoded_fix_new_commune.rds` from the data owner and put it
in `data/`. No script runs without it.

The case file has patient-level records. Do not commit it, do not share it,
and do not print its rows.

## 3. Run

Run every script from the project root, with the `Rscript` of R 4.5.1
(check with `Rscript --version`). Run them in this order. Results go to
`output/`; the first script makes the folder.

| # | Command | Output in `output/` |
|---|---|---|
| 1 | `Rscript scripts/60_temp_independent.R` | `rt_ti.rds` |
| 2 | `Rscript scripts/61_temp_dependent.R` | `rt_td.rds` |
| 3 | `Rscript scripts/70_rt_tlcc.R` | `rt_tlcc.rds`, `bang_4_6.csv`, `bang_4_6_chi_tiet.csv`, `hinh_4_3.png`, `hinh_canh_bao_dinh.png` |
| 4 | `Rscript scripts/71_rt_describe.R` | `bang_4_2.csv`, `hinh_4_2.png`, `hinh_phu_chuyen_tiep.png` |
| 5 | `Rscript scripts/72_rt_evaluate.R` | `bang_4_3.csv`, `bang_4_4.csv`, `bang_4_4_phu.csv`, `danh_gia.rds` |
| 6 | `Rscript scripts/80_simulation.R` | `bang_4_5.csv`, `bang_4_5_phu.csv`, `hinh_phu_mo_phong.png`, `mo_phong.rds` |
| 7 | `Rscript scripts/90_hinh_4_1.R` | `hinh_4_1.png` |

Order rules:

- Steps 1 and 2 must finish before steps 3–7.
- Step 3 must finish before step 4.
- Steps 5, 6 and 7 need only steps 1 and 2.

Do not run these files alone. The scripts above source them:

| File | Contents |
|---|---|
| `scripts/00_header.R` | Packages, EpiFilter and Mills code, raw data |
| `scripts/10_clean_data.R` | Daily case series, ERA5 temperatures |
| `scripts/50_estimate_SI.R` | Generation interval functions |
| `scripts/55_rt_functions.R` | R_t estimation functions and parameters |

Scripts without a number (`data_table.R`, `data_plotter.R`,
`lag_estimation.R`, `gt_by_temp.R`, `siraj_gt.R`) are exploratory. The
pipeline does not use them.

## 4. Runtime

Steps 1, 2 and 6 take a long time. They run EpiFilter on 168 wards × 3287
days. Steps 2 and 6 run in parallel on up to 4 cores.

To test a change, run one ward first, in an R session at the project root:

```r
source("scripts/10_clean_data.R")
source("scripts/50_estimate_SI.R")
source("scripts/55_rt_functions.R")
w_ti <- calc_w_ti()
x <- subset(ward_daily_long, new_commune_ward == ward_list[1])
system.time(rt_1 <- estimate_ti(x$cases, x$date_hosp, w_ti))
```

## Repository layout

| Path | Contents |
|---|---|
| `scripts/` | All R scripts |
| `package/EpiFilter/` | EpiFilter (K. Parag), git submodule; R code in `R files/main/` |
| `package/Mills/mills_gi.RData` | Mills et al. generation interval functions, vendored |
| `data/` | Boundaries, ERA5 temperatures, case file (do not commit the case file) |
| `output/` | Results, made by the scripts (do not commit) |
| `renv.lock`, `renv/` | Package versions |
