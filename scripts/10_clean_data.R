source("scripts/00_header.R")

# Giai đoạn nghiên cứu
study_start <- as.Date("2017-01-01")
study_end   <- as.Date("2025-12-31")

# Tuần ISO trong giai đoạn nghiên cứu
wk_first <- floor_date(study_start + 6, "week", week_start = 1)
wk_last  <- floor_date(study_end   - 6, "week", week_start = 1)
assign_week <- function(d) {
  wk <- floor_date(d, "week", week_start = 1)
  wk <- wk + 7 * (isoweek(wk) %in% 53) * ifelse(year(d) == isoyear(wk), -1, 1)
  pmin(pmax(wk, wk_first), wk_last)
}

# Làm sạch tên phường/xã
incidence_dat <- incidence_dat %>%
  mutate(
    date_hosp = as.Date(date_hosp),
    new_commune_ward = new_commune_ward %>%
      stri_trans_nfc() %>% 
      str_remove("^(Xã đảo|Đặc khu|Phường|Thị trấn|Xã)\\s+") %>% 
      str_squish()
  ) %>% 
  mutate(
    new_commune_ward = str_replace_all(
      new_commune_ward, 
      c("oà\\b" = "òa", "oá\\b" = "óa", "oả\\b" = "ỏa", "oã\\b" = "õa", "oạ\\b" = "ọa")
    )
  )  %>% 
  filter(!is.na(new_commune_ward)) %>% 
  select(age, new_commune_ward,method_of_care,date_of_symptom,date_hosp,
         date_of_report, severity, diagnostic_classification,longitude,latitude,year,month) %>% 
  mutate(
    wk_start  = assign_week(date_hosp),
    week_hosp = isoweek(wk_start),
    year_hosp = isoyear(wk_start)) %>%
  filter(!is.na(date_hosp),
         date_hosp >= study_start,
         date_hosp <= study_end)

# Kiểm tra tên phường/xã
unique(incidence_dat$new_commune_ward)

# Ngày trong giai đoạn nghiên cứu
study_dates <- seq(study_start, study_end, by = "day")

# Số ca mắc theo từng ngày cho toàn Thành phố 
city_daily_long <- incidence_dat %>%
  count(date_hosp, name = "cases") %>%
  complete(date_hosp = study_dates, fill = list(cases = 0L)) %>%
  mutate(
    wk_start  = assign_week(date_hosp),
    week_hosp = isoweek(wk_start),
    year_hosp = isoyear(wk_start)
  )

# Số ca mắc theo từng ngày cho từng Phướng/Xã
ward_list <- sort(unique(incidence_dat$new_commune_ward))

ward_daily_long <- incidence_dat %>%
  count(new_commune_ward, date_hosp, name = "cases") %>%
  complete(
    new_commune_ward = ward_list,
    date_hosp        = study_dates,
    fill             = list(cases = 0L)
  ) %>%
  mutate(
    wk_start  = assign_week(date_hosp),
    week_hosp = isoweek(wk_start),
    year_hosp = isoyear(wk_start)
  ) %>%
  arrange(new_commune_ward, date_hosp)

# Làm sạch các cột đặc điểm của dân số tham gia nghiên cứu:





# Làm sạch dữ liệu thời tiết

# Chuyển dữ liệu sang dạng dài và thêm tên cho các phường/xã
era5_vars <- c("mn2t24", "t2m", "mx2t24")

era5_dt <- as.data.table(as.data.frame(daily_collated_era5[era5_vars]))
setnames(era5_dt, "region", "ma_xa")

era5_dt[, `:=`(
  ma_xa = as.character(ma_xa),
  date  = as.Date(time),
  time  = NULL
)]

era5_dt[, (era5_vars) := lapply(.SD, function(x) as.numeric(x) - 273.15), .SDcols = era5_vars]
setorder(era5_dt, ma_xa, date)

xa_lookup <- as.data.table(hcmc_shp2)[, .(ma_xa = as.character(ma_xa), ten_xa,
                                          dan_so = as.numeric(dan_so))]
stopifnot(!anyDuplicated(xa_lookup$ma_xa),
          !anyNA(xa_lookup$dan_so), all(xa_lookup$dan_so > 0))
era5_dt[xa_lookup, `:=`(new_commune_ward = i.ten_xa, dan_so = i.dan_so), on = "ma_xa"]
setcolorder(era5_dt, c("ma_xa", "new_commune_ward"))

stopifnot(!anyNA(era5_dt$new_commune_ward))

era5_dt[, new_commune_ward := new_commune_ward |>
          stri_trans_nfc() |>
          str_replace_all("\u00d0", "\u0110")]

# Nhiệt độ cấp thành phố
stopifnot(
  "Có ngày thiếu phường/xã trong ERA5" =
    era5_dt[, .N, by = date][, all(N == nrow(xa_lookup))],
  "Có giá trị nhiệt độ bị thiếu" =
    !era5_dt[, anyNA(.SD), .SDcols = era5_vars]
)

era5_city <- era5_dt[, lapply(.SD, weighted.mean, w = dan_so),
                     by = date, .SDcols = era5_vars]
setorder(era5_city, date)

stopifnot("ERA5 không phủ hết giai đoạn nghiên cứu" = all(study_dates %in% era5_city$date))

# Nối nhiệt độ vào chuỗi ca bệnh
city_daily_long <- city_daily_long %>%
  left_join(as_tibble(era5_city), by = c("date_hosp" = "date"))

ward_daily_long <- ward_daily_long %>%
  left_join(as_tibble(era5_dt[, c("new_commune_ward", "date", era5_vars), with = FALSE]),
            by = c("new_commune_ward", "date_hosp" = "date"))

stopifnot(
  "Thiếu nhiệt độ ở chuỗi thành phố" = !anyNA(city_daily_long[era5_vars]),
  "Thiếu nhiệt độ ở chuỗi phường/xã" = !anyNA(ward_daily_long[era5_vars]),
  "Số dòng chuỗi thành phố thay đổi sau khi nối" = nrow(city_daily_long) == length(study_dates),
  "Số dòng chuỗi phường/xã thay đổi sau khi nối" =
    nrow(ward_daily_long) == length(ward_list) * length(study_dates)
)