# =============================================================================
# Đánh giá độ lệch giữa ngày khởi phát (date_of_symptom) và ngày nhập viện
# (date_hosp) trong incidence_dat
#   lag = date_hosp - date_of_symptom (ngày)
#   lag > 0: nhập viện sau khởi phát; lag = 0: cùng ngày; lag < 0: khởi phát sau nhập viện
# Chạy sau pipeline tạo incidence_dat (đã có year_hosp, method_of_care)
# =============================================================================

# Khoảng dùng để gắn cờ giá trị bất thường - chỉ đánh dấu, không loại ca nào
lag_low  <- -3   # khởi phát sau nhập viện quá 3 ngày
lag_high <- 14   # nhập viện sau khởi phát quá 14 ngày

# ---- Tính độ lệch -----------------------------------------------------------

lag_dat <- incidence_dat %>%
  mutate(
    date_of_symptom = as.Date(date_of_symptom),
    date_hosp       = as.Date(date_hosp),
    lag             = as.numeric(date_hosp - date_of_symptom)
  )

# ---- Hàm tóm tắt --------------------------------------------------------------

summarise_lag <- function(df) {
  df %>%
    summarise(
      n_ca             = n(),
      n_thieu_kp       = sum(is.na(lag)),
      pct_thieu_kp     = 100 * mean(is.na(lag)),
      trung_vi         = median(lag, na.rm = TRUE),
      q1               = quantile(lag, 0.25, na.rm = TRUE, names = FALSE),
      q3               = quantile(lag, 0.75, na.rm = TRUE, names = FALSE),
      trung_binh       = mean(lag, na.rm = TRUE),
      do_lech_chuan    = sd(lag, na.rm = TRUE),
      nho_nhat         = min(lag, na.rm = TRUE),
      lon_nhat         = max(lag, na.rm = TRUE),
      pct_bang_0       = 100 * mean(lag == 0, na.rm = TRUE),
      pct_am           = 100 * mean(lag < 0, na.rm = TRUE),
      pct_ngoai_khoang = 100 * mean(lag < lag_low | lag > lag_high, na.rm = TRUE),
      .groups = "drop"
    )
}

# ---- 1. Toàn giai đoạn, theo năm, theo hình thức điều trị ---------------------

lag_overall <- summarise_lag(lag_dat)
lag_by_year <- lag_dat %>% group_by(year_hosp) %>% summarise_lag()
lag_by_care <- lag_dat %>% group_by(method_of_care) %>% summarise_lag()

lag_overall
print(lag_by_year, width = Inf)
print(lag_by_care, width = Inf)

# ---- 2. Phân bố từng giá trị độ lệch (gộp hai đuôi) ---------------------------

lag_freq <- lag_dat %>%
  filter(!is.na(lag)) %>%
  mutate(lag_grp = pmin(pmax(lag, lag_low - 1), lag_high + 1)) %>%
  count(year_hosp, lag_grp) %>%
  group_by(year_hosp) %>%
  mutate(pct = 100 * n / sum(n)) %>%
  ungroup()

# Bảng tần số toàn giai đoạn
lag_freq %>%
  group_by(lag_grp) %>%
  summarise(n = sum(n), .groups = "drop") %>%
  mutate(pct = round(100 * n / sum(n), 2)) %>%
  print(n = Inf)

# ---- 3. Hình: phân bố độ lệch theo năm nhập viện -----------------------------

x_breaks <- c(lag_low - 1, 0, 3, 7, 10, lag_high + 1)
x_labels <- c(paste0("<", lag_low), "0", "3", "7", "10", paste0(">", lag_high))

p_lag <- ggplot(lag_freq, aes(lag_grp, pct)) +
  geom_col(fill = "#2a78d6", width = 0.8) +
  facet_wrap(~ year_hosp, ncol = 3) +
  scale_x_continuous(breaks = x_breaks, labels = x_labels) +
  labs(
    title = "Số ngày từ khởi phát đến nhập viện, theo năm nhập viện",
    x     = "Số ngày (ngày nhập viện − ngày khởi phát)",
    y     = "% ca có ngày khởi phát"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    panel.grid.minor   = element_blank(),
    panel.grid.major.x = element_blank(),
    strip.text         = element_text(face = "bold")
  )

p_lag

# ggsave("do_tre_khoi_phat_nhap_vien.png", p_lag, width = 10, height = 8, dpi = 300)