# Mô tả Rt: kiểm tra chất lượng kết quả, Bảng 4.2, Hình 4.2
library(tidyverse)
library(patchwork)

# Đọc kết quả
ti <- readRDS("output/rt_ti.rds")
td <- readRDS("output/rt_td.rds")
stopifnot("Chạy scripts/70_rt_tlcc.R trước để có P(Rt > 1)" = file.exists("output/rt_tlcc.rds"))
p_city <- readRDS("output/rt_tlcc.rds")$cb_city %>% select(method, t, p1)

# Tham số
Rmax       <- 10
period_cut <- as.Date("2022-01-01")
trans_start <- as.Date("2025-07-01")
trans_end   <- as.Date("2025-08-31")
y_max       <- 3.5
sub_start   <- as.Date("2025-05-01")
sub_end     <- as.Date("2025-10-31")
methods    <- c("ti-Rt, EpiEstim", "ti-Rt, EpiFilter", "td-Rt, EpiFilter", "td-Rt, SS")
cols       <- setNames(c("#2a78d6", "#eb6834", "#1baf7a", "#eda100"), methods)
ltys       <- setNames(c("solid", "22", "solid", "22"), methods)
base_size  <- 22

# Gộp kết quả 4 phương pháp
pick <- function(d, method, pre) {
  d %>%
    transmute(across(any_of("new_commune_ward")), t, date, I, method = method,
              R = .data[[paste0(pre, "_mean")]], lo = .data[[paste0(pre, "_lo")]],
              hi = .data[[paste0(pre, "_hi")]], eval_window)
}
stack_methods <- function(ti_d, td_d, ss_d) {
  bind_rows(pick(ti_d, methods[1], "ee"), pick(ti_d, methods[2], "ef"),
            pick(td_d, methods[3], "ef"), pick(ss_d, methods[4], "ef")) %>%
    mutate(method = factor(method, levels = methods))
}
city_long <- stack_methods(ti$rt_ti_city, td$rt_td_city, td$rt_ss_city)
ward_long <- stack_methods(ti$rt_ti_ward, td$rt_td_ward, td$rt_ss_ward)

# Cửa sổ đánh giá chung
t_common <- city_long %>%
  group_by(method) %>%
  summarise(t0 = min(t[eval_window])) %>%
  pull(t0) %>%
  max()
city_long <- city_long %>% mutate(eval_common = t >= t_common)
ward_long <- ward_long %>% mutate(eval_common = t >= t_common)

#───────────────────────────────────────────────────────────────────────────────
# Kiểm tra chất lượng
#───────────────────────────────────────────────────────────────────────────────
qc <- function(d) {
  d %>%
    filter(eval_common) %>%
    group_by(method) %>%
    summarise(n         = n(),
              thieu     = sum(is.na(R)),
              R_min     = min(R, na.rm = TRUE),
              R_tv      = median(R, na.rm = TRUE),
              R_max     = max(R, na.rm = TRUE),
              KTC_rong  = median(hi - lo, na.rm = TRUE),
              pct_R_bien  = 100 * mean(R  >= 0.99 * Rmax, na.rm = TRUE),
              pct_hi_bien = 100 * mean(hi >= 0.99 * Rmax, na.rm = TRUE),
              .groups = "drop")
}

cat(sprintf("Cửa sổ chung: t >= %d (%s) | L_mills = %d | tỷ lệ tau > L_mills (TP) = %.4f\n",
            t_common, format(city_long$date[city_long$t == t_common][1]),
            td$L_mills, attr(td$W_mills_city, "frac_cut")))
cat(sprintf("Số ngày ee_cv > 0,3 ở cấp thành phố (cửa sổ chung): %d\n",
            with(ti$rt_ti_city, sum(ee_cv[t >= t_common] > 0.3, na.rm = TRUE))))
cat("\nCấp thành phố\n");  print(qc(city_long), width = Inf)
cat("\nCấp phường/xã\n"); print(qc(ward_long), width = Inf)

#───────────────────────────────────────────────────────────────────────────────
# Bảng 4.2: đặc điểm Rt cấp thành phố theo giai đoạn
#───────────────────────────────────────────────────────────────────────────────
f2 <- function(x) formatC(x, format = "f", digits = 2, decimal.mark = ",")
f1 <- function(x) formatC(x, format = "f", digits = 1, decimal.mark = ",")

bang_4_2 <- city_long %>%
  filter(eval_common) %>%
  left_join(p_city, by = c("method", "t")) %>%
  mutate(giai_doan = if_else(date < period_cut, "2017–2021", "2022–2025")) %>%
  group_by(giai_doan, method) %>%
  summarise(tv = median(R), q1 = quantile(R, 0.25), q3 = quantile(R, 0.75),
            i_max = which.max(R), R_max = R[i_max], lo_max = lo[i_max], hi_max = hi[i_max],
            ngay_max = date[i_max],
            j_max = which.max(if_else(date >= trans_start & date <= trans_end, NA_real_, R)),
            R_max2 = R[j_max], lo_max2 = lo[j_max], hi_max2 = hi[j_max], ngay_max2 = date[j_max],
            pct_R1 = 100 * mean(R > 1), pct_P75 = 100 * mean(p1 > 0.75, na.rm = TRUE), .groups = "drop") %>%
  transmute(`Giai đoạn`                 = giai_doan,
            `Phương pháp`               = method,
            `Trung vị (IQR)`            = sprintf("%s (%s–%s)", f2(tv), f2(q1), f2(q3)),
            `Rt cực đại (KTC 95%)`      = sprintf("%s (%s–%s)", f2(R_max), f2(lo_max), f2(hi_max)),
            `Ngày cực đại`              = format(ngay_max, "%d/%m/%Y"),
            `Rt cực đại ngoài giai đoạn chuyển tiếp (KTC 95%)` = sprintf("%s (%s–%s)", f2(R_max2), f2(lo_max2), f2(hi_max2)),
            `Ngày cực đại ngoài giai đoạn chuyển tiếp`         = format(ngay_max2, "%d/%m/%Y"),
            `Tỷ lệ ngày Rt > 1 (%)`     = f1(pct_R1),
            `Tỷ lệ ngày P(Rt > 1) > 0,75 (%)` = f1(pct_P75))

print(bang_4_2, width = Inf)
write_excel_csv(bang_4_2, "output/bang_4_2.csv")

#───────────────────────────────────────────────────────────────────────────────
# Hình 4.2
#───────────────────────────────────────────────────────────────────────────────
x_lim <- range(city_long$date)
so <- scales::label_number(big.mark = ".", decimal.mark = ",")
theme_rt <- theme_minimal(base_size = base_size) +
  theme(panel.grid.minor = element_blank(),
        plot.title       = element_text(face = "bold", size = base_size),
        legend.key.width = unit(2.2, "lines"))

cases <- ti$rt_ti_city %>%
  transmute(date, I, I_7 = as.numeric(stats::filter(I, rep(1 / 7, 7), sides = 2)))
p_a <- ggplot(cases, aes(date)) +
  annotate("rect", xmin = trans_start, xmax = trans_end, ymin = -Inf, ymax = Inf, fill = "grey92") +
  geom_col(aes(y = I), fill = "grey80", width = 1) +
  geom_line(aes(y = I_7), colour = "grey20", linewidth = 0.4, na.rm = TRUE) +
  scale_x_date(date_breaks = "1 year", date_labels = "%Y") +
  scale_y_continuous(labels = so) +
  coord_cartesian(xlim = x_lim) +
  labs(title = "A. Số ca mắc SXHD theo ngày nhập viện", x = NULL, y = "Số ca") +
  theme_rt

p_rt <- function(ms, title) {
  ggplot(filter(city_long, eval_common, method %in% ms),
         aes(date, R, colour = method, linetype = method)) +
    annotate("rect", xmin = trans_start, xmax = trans_end, ymin = -Inf, ymax = Inf, fill = "grey92") +
    geom_hline(yintercept = 1, colour = "grey45", linetype = "dashed", linewidth = 0.4) +
    geom_line(linewidth = 0.5) +
    scale_colour_manual(values = cols[ms], name = "Phương pháp") +
    scale_linetype_manual(values = ltys[ms], name = "Phương pháp") +
    scale_x_date(date_breaks = "1 year", date_labels = "%Y") +
    scale_y_continuous(labels = so) +
    coord_cartesian(xlim = x_lim, ylim = if (is.na(y_max)) NULL else c(0, y_max)) +
    labs(title = title, x = NULL, y = "Ước tính Rt") +
    theme_rt
}
p_b <- p_rt(methods[1:2], "B. Ước tính ti-Rt (độc lập nhiệt độ)")
p_c <- p_rt(methods[3:4], "C. Ước tính td-Rt (phụ thuộc nhiệt độ)") + labs(x = "Ngày nhập viện")

hinh_4_2 <- p_a / p_b / p_c
hinh_4_2
ggsave("output/hinh_4_2.png", hinh_4_2, width = 16, height = 13, dpi = 300, bg = "white")

#───────────────────────────────────────────────────────────────────────────────
# Hình phụ: giai đoạn chuyển tiếp
#───────────────────────────────────────────────────────────────────────────────
area_lab <- c(hcmc_prereform            = "TP.HCM cũ",
              binh_duong_prereform      = "Bình Dương cũ",
              ba_ria_vung_tau_prereform = "Bà Rịa–Vũng Tàu cũ")
area_col <- c(setNames(c("#2a78d6", "#eb6834", "#1baf7a"), area_lab), "Không xác định" = "grey70")

cases_area <- read_rds("data/incidence_geocoded_fix_new_commune.rds") %>%
  filter(!is.na(new_commune_ward)) %>%
  mutate(date = as.Date(date_hosp),
         vung = factor(coalesce(unname(area_lab[postreform_origin_area]), "Không xác định"),
                       levels = names(area_col))) %>%
  filter(date >= sub_start, date <= sub_end) %>%
  count(date, vung)

p_s1 <- ggplot(cases_area, aes(date, n, fill = vung)) +
  annotate("rect", xmin = trans_start, xmax = trans_end, ymin = -Inf, ymax = Inf, fill = "grey92") +
  geom_col(width = 1, position = position_stack(reverse = TRUE)) +
  scale_fill_manual(values = area_col, name = "Vùng trước sáp nhập", drop = FALSE) +
  scale_x_date(date_breaks = "1 month", date_labels = "%m/%Y") +
  scale_y_continuous(labels = so) +
  coord_cartesian(xlim = c(sub_start, sub_end)) +
  labs(title = "A. Số ca theo ngày nhập viện và vùng trước sáp nhập", x = NULL, y = "Số ca") +
  theme_rt

p_s2 <- ggplot(filter(city_long, date >= sub_start, date <= sub_end),
               aes(date, R, colour = method, linetype = method)) +
  annotate("rect", xmin = trans_start, xmax = trans_end, ymin = -Inf, ymax = Inf, fill = "grey92") +
  geom_hline(yintercept = 1, colour = "grey45", linetype = "dashed", linewidth = 0.4) +
  geom_line(linewidth = 0.7) +
  scale_colour_manual(values = cols, name = "Phương pháp") +
  scale_linetype_manual(values = ltys, name = "Phương pháp") +
  scale_x_date(date_breaks = "1 month", date_labels = "%m/%Y") +
  scale_y_continuous(labels = so) +
  coord_cartesian(xlim = c(sub_start, sub_end)) +
  labs(title = "B. Ước tính Rt của 4 phương pháp", x = "Ngày nhập viện", y = "Ước tính Rt") +
  theme_rt

hinh_phu <- p_s1 / p_s2
hinh_phu
ggsave("output/hinh_phu_chuyen_tiep.png", hinh_phu, width = 16, height = 11, dpi = 300, bg = "white")