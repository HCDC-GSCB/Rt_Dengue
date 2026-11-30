# AGENTS.md — Rt_Dengue

## Purpose

This project estimates the time-varying reproduction number (Rt) of dengue in
Ho Chi Minh City (HCMC), 2017-01-01 to 2025-12-31, daily. It estimates Rt for
the whole city and for each of the 168 post-reform communes/wards. It compares
four methods. The scripts make the tables and figures of thesis chapter 4
(Bảng 4.2–4.6, Hình 4.1–4.3).

| Method label in code | Generation interval (GI) | Estimator |
|---|---|---|
| `ti-Rt, EpiEstim` | Temperature-independent. Sum of 4 Gamma stages (IIP, EIP, THM, TMH), after Codeço et al. Max 35 days (`U`). | EpiEstim, 14-day window (`tau`) |
| `ti-Rt, EpiFilter` | Same as above | EpiFilter |
| `td-Rt, EpiFilter` | Temperature-dependent EIP: Gamma(4.3, scale = `b0 - b1*T`) | EpiFilter |
| `td-Rt, SS` | Mills et al. (2025) Monte Carlo GI with Siraj et al. (2017) parameters. Matrix `W[t, u]`, length `L_mills`. | EpiFilter |

## Run order

All R scripts are in `scripts/`. Run every script from the project root.
All paths, including the paths in `source()`, are relative to the root.
`.Rprofile` activates renv. The number prefix gives the position of a script
in the pipeline. A script without a number is exploratory. The names below
are file names in `scripts/`. `Rscript` below must be R 4.5.1 (see
Environment).

```sh
Rscript scripts/60_temp_independent.R  # -> output/rt_ti.rds
Rscript scripts/61_temp_dependent.R    # -> output/rt_td.rds (parallel)
Rscript scripts/70_rt_tlcc.R           # -> output/rt_tlcc.rds, bang_4_6*.csv, hinh_4_3.png, hinh_canh_bao_dinh.png
Rscript scripts/71_rt_describe.R       # -> bang_4_2.csv, hinh_4_2.png, hinh_phu_chuyen_tiep.png
Rscript scripts/72_rt_evaluate.R       # -> bang_4_3.csv, bang_4_4*.csv, danh_gia.rds
Rscript scripts/80_simulation.R        # -> bang_4_5*.csv, hinh_phu_mo_phong.png, mo_phong.rds (parallel)
Rscript scripts/90_hinh_4_1.R          # -> hinh_4_1.png
```

Do not run these four files alone. Other scripts source them:

- `00_header.R`: packages, vendored code (`epifilter`, `mills`), raw data.
- `10_clean_data.R`: daily case series and ERA5 temperatures.
- `50_estimate_SI.R`: GI functions (Codeço and Mills).
- `55_rt_functions.R`: Rt estimation functions and their parameters.

Dependencies between scripts:

- `10_clean_data.R` sources `00_header.R`. The estimation scripts source
  `10_clean_data.R`, then `50_estimate_SI.R`, then `55_rt_functions.R`. Keep this
  order. `55_rt_functions.R` uses `U` from `50_estimate_SI.R`. `50_estimate_SI.R`
  uses the `mills` environment from `00_header.R`.
- `70_rt_tlcc.R`, `71_rt_describe.R` and `72_rt_evaluate.R` read `output/rt_ti.rds` and
  `output/rt_td.rds`. `80_simulation.R` and `90_hinh_4_1.R` read `output/rt_td.rds`.
- `71_rt_describe.R` stops if `output/rt_tlcc.rds` does not exist. Run
  `70_rt_tlcc.R` first.
- `70_rt_tlcc.R` stops if the column `ef_p1` is missing. Then run
  `60_temp_independent.R` and `61_temp_dependent.R` again.
- `data_table.R`, `lag_estimation.R` and `data_plotter.R` are exploratory.
  `lag_estimation.R` has no `source()` line. Run it after `10_clean_data.R` in the
  same R session.

## Runtime

`60_temp_independent.R`, `61_temp_dependent.R` and `80_simulation.R` run for a long
time. They run EpiFilter (grid of 1000 values) on 168 wards × 3287 days. The
`td-Rt, SS` branch also draws 2000 Monte Carlo samples per day.

- Do not run a full script to test a small change. Test on one ward first. A
  commented `system.time()` line in `60_temp_independent.R` shows the pattern.
- Ask the user before you start a full run.
- The parallel code uses `parallel::makeCluster()` (PSOCK, at most 4
  workers). Workers get only the names in `parallel::clusterExport()`. If you
  add a function or a global that a worker uses, add its name to that list.

## Environment

- R 4.5.1 with renv. Snapshot type is `"all"`. `renv.lock` records R 4.5.1.
- R 4.5.1 can be different from the default R on a machine. If `R` or
  `Rscript` on the PATH runs another version, renv uses a different library
  (`renv/library/.../R-<version>`). Use the R 4.5.1 binary of the machine. In
  an IDE, select R 4.5.1.
- On 2026-11-30 the R-4.5 library was restored from the lockfile and the
  snapshot was taken with R 4.5.1. `renv::status()` then found no issues.
- `00_header.R` loads packages through `lapply(pkgs, library, ...)`. renv
  cannot detect these names. If you add a package to `pkgs`, install it.
  Snapshot type `"all"` then records it.
- Downloads from Posit Package Manager can fail at random with curl error 35
  (connection reset at `rspm-sync.rstudio.com`). Run the renv command again.
  renv keeps the files that it already downloaded.
- Do not run `renv::snapshot()`, `renv::install()` or `renv::restore()` before
  you ask the user.
- `air.toml` and `jarl.toml` exist and are empty. Do not reformat whole files.
  Format only the lines that you change.

## Data

Tracked data:

- `data/spatial_data/gisvn/HCM-1.*`: province boundary.
- `data/spatial_data/gisvn/HCM-2.*`: 168 communes/wards. Key columns: `ma_xa`
  (code), `ten_xa` (name), `dan_so` (population).
- `data/weather/HCM-2-2017-2025-era5.core_{daily,weekly}.nc`: ERA5 from an
  external pipeline. Dimension `region` = `ma_xa`. Variables `mn2t24`, `t2m`,
  `mx2t24` are in Kelvin. `10_clean_data.R` changes them to °C and makes the
  city series as a population-weighted mean (`dan_so`). Do not edit these
  files by hand.

Case data (not tracked):

- `00_header.R` and `71_rt_describe.R` read
  `data/incidence_geocoded_fix_new_commune.rds`. This file can be absent from
  a checkout. Get it from the data owner. Required columns: `age`,
  `new_commune_ward`, `method_of_care`, `date_of_symptom`, `date_hosp`,
  `date_of_report`, `severity`, `diagnostic_classification`, `longitude`,
  `latitude`, `year`, `month`, `postreform_origin_area`.
- `data/incidence_geocoded/incidence_geocoded_nofilter.rds` has the same
  columns, but it is a different file. Do not use it as a replacement unless
  the user tells you to.

Privacy rules:

- The case files are patient-level records with dates of birth, addresses and
  coordinates. Never commit them. Never print their rows. Never send their
  contents to an external service. Show only aggregates.
- `.gitignore` does not cover `data/incidence_geocoded_fix_new_commune.rds`,
  `output/` or `Rplots.pdf`. Examine `git status` before you stage files.

## Method rules (do not break)

- Time index `t = 1..3287` covers every day from 2017-01-01 to 2025-12-31.
  The city and ward series are complete, with zero for days that have no
  cases. `stopifnot()` checks expect exactly 168 wards.
- Commune names are NFC-normalised with `stringi::stri_trans_nfc()`.
  `10_clean_data.R` removes the prefixes (Phường, Xã, Thị trấn, Đặc khu, Xã đảo)
  and moves tone marks (`oà` → `òa` and similar). It also changes U+00D0 to
  U+0110 (Đ) in the ERA5 names. The joins between cases, ERA5 and the
  shapefile depend on this. After a change to a join, make sure that no `NA`
  values occur.
- Column prefixes: `ee_` = EpiEstim; `ef_` = EpiFilter. EpiFilter results
  use only the filtered posterior `p_t` (data up to t) and the predictive
  `p_t*` (data up to t − 1; `ef_pred_R`). Do not use `epiSmoother`: the
  smoothed `q_t` uses data after day t.
- `*_I_fit` = R̂_t · Λ_t. R² and MSE use it. `*_I_pred` = one-step forecast
  that uses data up to t − 1 only. MASE uses it. Do not let data from day t
  go into `*_I_pred`.
- `epifilter$epiFilter()` returns an unnamed list. `55_rt_functions.R` documents
  the index of each element. Call EpiFilter and the Mills code through their
  environments (`epifilter$...`, `mills$...`).
- Cases on days where Λ_t is `NA` or 0 count as imported (`split_local()`).
- Each estimate has an `eval_window`. Comparisons use the common window
  `t_common`, the largest start among the four methods.
- The transition period 2025-07-01 to 2025-08-31 follows the merger of HCMC,
  Bình Dương and Bà Rịa–Vũng Tàu. The main analysis (`chinh`) removes it. The
  sensitivity analysis (`do_nhay`) keeps it.
- Seeds: `seed_mc = 2026` for the Mills matrices, plus a per-ward offset (the
  rank of the ward name in radix sort). `seed_sim = 2026 + 1000 * k + r` in
  `80_simulation.R`. Do not change the seed scheme.
- Global estimation parameters are at the top of `55_rt_functions.R` (`tau`,
  prior, `Rmin`, `Rmax`, `m`, `eta`, `conf`) and `50_estimate_SI.R` (`U`,
  `b0`, `b1`, `N_mc`).

Some constants are copied into more than one script. If you change one,
change all copies:

- `trans_start`, `trans_end`: `71_rt_describe.R`, `72_rt_evaluate.R`, `70_rt_tlcc.R`.
- `methods`, `cols`, `ltys`: `71_rt_describe.R`, `70_rt_tlcc.R`, `80_simulation.R`
  (`methods` also in `72_rt_evaluate.R`).
- `T_step`, `n_cores`: `61_temp_dependent.R`, `80_simulation.R`.
- `Rmax`: `55_rt_functions.R`, `71_rt_describe.R`.

## Code style

- Comments, output object names, table headers and plot labels are in
  Vietnamese. Write new comments and labels in Vietnamese to match.
- Glossary: `bang` = table, `hinh` = figure, `phu` = supplementary,
  `phuong`/`xa` = ward/commune, `ca` = cases, `song` = epidemic wave,
  `canh_bao` = warning, `kich_ban` = scenario, `chuyen_tiep` = transition,
  `do_nhay` = sensitivity.
- Numbers in outputs use a decimal comma and a thousands dot:
  `formatC(x, format = "f", big.mark = ".", decimal.mark = ",")` or
  `scales::label_number(big.mark = ".", decimal.mark = ",")`. Keep this format.
- Plots: copy `cols`, `ltys` and `base_size <- 22` from an existing script.
  Save with `ggsave("output/<name>.png", ..., dpi = 300, bg = "white")`.
- Tidyverse with `%>%` for most code. `10_clean_data.R` uses data.table for ERA5.
  Indent with 2 spaces. Mark sections with `#───` divider lines.
- Write data checks as `stopifnot("message" = condition)`.

## Vendored code

- `package/EpiFilter/`: git submodule of `github.com/kpzoo/EpiFilter`
  (EpiFilter functions by K. Parag), pinned at commit `1734252`. It is shallow
  (`shallow = true` in `.gitmodules`). `00_header.R` sources the files in
  `package/EpiFilter/R files/main/` into the environment `epifilter`. Do not
  edit them. If the folder is empty, run
  `git submodule update --init package/EpiFilter`. A local sparse checkout
  (`git -C package/EpiFilter sparse-checkout set "R files/main"`) removes the
  MATLAB files (about 114 MB) from the working tree. If you move the pinned
  commit, compare the outputs with the old `.rds` files through `all.equal()`.
- `package/Mills/mills_gi.RData`: Mills et al. GI functions. `load_mills()`
  moves the functions into the environment `mills`. Do not edit them.
- `arbotemp/`: local clone of `github.com/asiraj-nd/arbotemp` (Siraj et al.
  2017). It has a gitdir in `.git/modules/` and an entry in `.gitmodules`, but
  no index entry. No script uses it. Do not stage it and do not delete it.

## Verification

The project has no tests. To verify a change:

1. Run the changed script on a subset (one ward, or a short date range).
2. Make sure that all `stopifnot()` checks pass.
3. If the change must not alter results, compare the new output with the old
   `.rds` file through `all.equal()`.

## Git

- Never commit or push without an explicit order from the user. Show the diff
  and a proposed commit message, then stop.
- Do not stage `.DS_Store`, `Rplots.pdf`, `output/` or case data.
