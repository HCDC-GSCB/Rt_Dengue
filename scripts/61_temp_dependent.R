source("scripts/10_clean_data.R")
source("scripts/50_estimate_SI.R")
source("scripts/55_rt_functions.R")

# Tham số
T_step  <- 0.01
n_cores <- min(4, max(1, parallel::detectCores() - 1))

# Kiểm tra dữ liệu đầu vào
stopifnot(
  length(ward_list) == 168,
  nrow(city_daily_long) == length(study_dates),
  nrow(ward_daily_long) == 168 * length(study_dates),
  !anyNA(city_daily_long$t2m), !anyNA(ward_daily_long$t2m),
  is.environment(epifilter),
  all(c("epiFilter", "epiSmoother") %in% ls(epifilter))
)

# Bảng tra w(T_t) theo nhiệt độ làm tròn
T_key <- sort(unique(round(c(city_daily_long$t2m, ward_daily_long$t2m) / T_step)))
message(sprintf("Tính w(T) cho %d mức nhiệt độ", length(T_key)))
W_tab <- t(vapply(T_key * T_step, calc_w_td, numeric(U), verbose = FALSE))
get_W <- function(T) W_tab[match(round(T / T_step), T_key), , drop = FALSE]

#───────────────────────────────────────────────────────────────────────────────
# Chạy
#───────────────────────────────────────────────────────────────────────────────
# Toàn Thành phố
rt_td_city <- estimate_td(city_daily_long$cases, city_daily_long$date_hosp,
                          get_W(city_daily_long$t2m))

# Từng phường/xã
t0 <- Sys.time(); k <- 0
rt_td_ward <- ward_daily_long %>%
  group_by(new_commune_ward) %>%
  group_modify(~ {
    k <<- k + 1
    msg_progress(k, length(ward_list), .y$new_commune_ward, t0)
    estimate_td(.x$cases, .x$date_hosp, get_W(.x$t2m), smooth = FALSE)
  }) %>%
  ungroup()

#───────────────────────────────────────────────────────────────────────────────
# td-R_t,SS: EpiFilter với W[t, u] theo Mills
#───────────────────────────────────────────────────────────────────────────────
par_mills <- mills_par()
mort_tab  <- mills_mort_tab(c(city_daily_long$t2m, ward_daily_long$t2m))
L_mills   <- mills_L(city_daily_long$t2m, mort_tab, par_mills)
message(sprintf("L_mills = %d ngày", L_mills))

# Toàn Thành phố
W_mills_city <- mills_W(city_daily_long$t2m, mort_tab, par_mills, L_mills)
rt_ss_city   <- estimate_td(city_daily_long$cases, city_daily_long$date_hosp, W_mills_city)

# Từng phường/xã (song song)
ward_split <- split(ward_daily_long, ward_daily_long$new_commune_ward)
seeds      <- seed_mc + match(names(ward_split), sort(names(ward_split), method = "radix"))
cl <- parallel::makeCluster(n_cores)
invisible(parallel::clusterEvalQ(cl, suppressMessages(library(dplyr))))
parallel::clusterExport(cl, c("ward_split", "seeds", "mort_tab", "par_mills", "L_mills", "N_mc",
                              "mills_tau", "mills_W", "estimate_td", "calc_lambda", "split_local",
                              "run_epifilter", "epifilter", "U", "tau", "Rmin", "Rmax", "m", "eta", "conf"))
t0  <- Sys.time()
out <- vector("list", length(ward_split))
for (b in split(seq_along(ward_split), ceiling(seq_along(ward_split) / (4 * n_cores)))) {
  out[b] <- parallel::parLapply(cl, b, function(i) {
    x <- ward_split[[i]]
    W <- mills_W(x$t2m, mort_tab, par_mills, L_mills, seed = seeds[i])
    list(rt = estimate_td(x$cases, x$date_hosp, W, smooth = FALSE), frac_cut = attr(W, "frac_cut"))
  })
  msg_progress(max(b), length(ward_split), names(ward_split)[max(b)], t0)
}
parallel::stopCluster(cl)

rt_ss_ward <- bind_rows(setNames(lapply(out, `[[`, "rt"), names(ward_split)), .id = "new_commune_ward")
message(sprintf("Tỷ lệ mẫu tau > L_mills: thành phố %.4f | phường/xã lớn nhất %.4f",
                attr(W_mills_city, "frac_cut"), max(sapply(out, `[[`, "frac_cut"))))

# Lưu kết quả
dir.create("output", showWarnings = FALSE)
saveRDS(list(rt_td_city = rt_td_city, rt_td_ward = rt_td_ward,
             rt_ss_city = rt_ss_city, rt_ss_ward = rt_ss_ward,
             L_mills = L_mills, W_mills_city = W_mills_city), "output/rt_td.rds")