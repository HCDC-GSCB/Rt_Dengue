source("scripts/10_clean_data.R")
source("scripts/50_estimate_SI.R")
source("scripts/55_rt_functions.R")

# Kiểm tra dữ liệu đầu vào
stopifnot(
  length(ward_list) == 168,
  nrow(city_daily_long) == length(study_dates),
  nrow(ward_daily_long) == 168 * length(study_dates),
  is.environment(epifilter),
  all(c("epiFilter", "epiSmoother") %in% ls(epifilter))
)

#───────────────────────────────────────────────────────────────────────────────
# Chạy
#───────────────────────────────────────────────────────────────────────────────
w_ti <- calc_w_ti()

# Toàn Thành phố
rt_ti_city <- estimate_ti(city_daily_long$cases, city_daily_long$date_hosp, w_ti)

# Từng phường/xã — thử 1 phường trước để đo thời gian
# system.time(estimate_ti(ward_daily_long$cases[ward_daily_long$new_commune_ward == ward_list[1]],
#                         study_dates, w_ti, smooth = FALSE))
t0 <- Sys.time(); k <- 0
rt_ti_ward <- ward_daily_long %>%
  group_by(new_commune_ward) %>%
  group_modify(~ {
    k <<- k + 1
    msg_progress(k, length(ward_list), .y$new_commune_ward, t0)
    estimate_ti(.x$cases, .x$date_hosp, w_ti, smooth = FALSE)
  }) %>%
  ungroup()

# Lưu kết quả
dir.create("output", showWarnings = FALSE)
saveRDS(list(rt_ti_city = rt_ti_city, rt_ti_ward = rt_ti_ward), "output/rt_ti.rds")