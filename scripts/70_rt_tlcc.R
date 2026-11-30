# Độ trễ cảnh báo cấp thành phố: P(Rt > 1), TLCC, Δt (Bảng 4.6, Hình 4.3)
library(tidyverse)

# Đọc kết quả
ti <- readRDS("output/rt_ti.rds")
td <- readRDS("output/rt_td.rds")

# Tham số
p_nguong    <- 0.75
n_lien_tiep <- 14
cv_max      <- 0.3
k_max       <- 90
trans_start <- as.Date("2025-07-01")
trans_end   <- as.Date("2025-08-31")
song_loai   <- 2025
nam_covid   <- 2021
methods     <- c("ti-Rt, EpiEstim", "ti-Rt, EpiFilter", "td-Rt, EpiFilter", "td-Rt, SS")
cols        <- setNames(c("#2a78d6", "#eb6834", "#1baf7a", "#eda100"), methods)
ltys        <- setNames(c("solid", "22", "solid", "22"), methods)
base_size   <- 22

#───────────────────────────────────────────────────────────────────────────────
# P(Rt > 1)
#───────────────────────────────────────────────────────────────────────────────
# Kiểm tra kết quả ước tính
stopifnot("Chưa có cột ef_p1: chạy lại scripts/60_temp_independent.R và scripts/61_temp_dependent.R với scripts/55_rt_functions.R mới" =
            all(sapply(list(ti$rt_ti_city, td$rt_td_city, td$rt_ss_city), function(x) "ef_p1" %in% names(x))))
ee <- ti$rt_ti_city %>% filter(!is.na(ee_mean))
stopifnot(isTRUE(all.equal(qgamma(0.025, shape = 1 / ee$ee_cv^2, scale = ee$ee_mean * ee$ee_cv^2), ee$ee_lo)))

# Cửa sổ chung
t_common <- max(sapply(list(ti$rt_ti_city, td$rt_td_city, td$rt_ss_city), function(x) min(x$t[x$eval_window])))

cb_city <- bind_rows(
  ti$rt_ti_city %>%
    transmute(t, date, I, method = methods[1], R = ee_mean,
              p1 = if_else(ee_cv <= cv_max, 1 - pgamma(1, shape = 1 / ee_cv^2, scale = ee_mean * ee_cv^2), NA_real_)),
  ti$rt_ti_city %>% transmute(t, date, I, method = methods[2], R = ef_mean, p1 = ef_p1),
  td$rt_td_city %>% transmute(t, date, I, method = methods[3], R = ef_mean, p1 = ef_p1),
  td$rt_ss_city %>% transmute(t, date, I, method = methods[4], R = ef_mean, p1 = ef_p1)
) %>%
  mutate(method = factor(method, levels = methods),
         ngoai  = t < t_common | (date >= trans_start & date <= trans_end),
         R      = if_else(ngoai, NA_real_, R),
         p1     = if_else(ngoai, NA_real_, p1)) %>%
  arrange(method, t)

# Cảnh báo bền vững: ngày thứ 14 liên tiếp có P(Rt > 1) > 0,75
cb_city <- cb_city %>%
  group_by(method) %>%
  mutate(tren     = coalesce(p1 > p_nguong, FALSE),
         chuoi    = sequence(rle(tren)$lengths) * tren,
         canh_bao = chuoi == n_lien_tiep) %>%
  ungroup()

cat(sprintf("\nCửa sổ chung: t >= %d (%s) | Số ngày EpiEstim có CV > %.1f: %d\n", t_common,
            format(ti$rt_ti_city$date[ti$rt_ti_city$t == t_common], "%d/%m/%Y"), cv_max,
            with(ti$rt_ti_city, sum(t >= t_common & ee_cv > cv_max, na.rm = TRUE))))
print(cb_city %>% group_by(method) %>%
        summarise(so_ngay_P_tren_nguong = sum(tren), so_lan_canh_bao = sum(canh_bao)))

#───────────────────────────────────────────────────────────────────────────────
# Làn sóng dịch và đỉnh ca bệnh
#───────────────────────────────────────────────────────────────────────────────
ma7 <- function(x) as.numeric(stats::filter(x, rep(1 / 7, 7), sides = 2))
ca  <- cb_city %>% filter(method == methods[1]) %>% transmute(t, date, I, I_7 = ma7(I))

# Tháng thấp điểm
ca_thang <- ca %>%
  filter(!lubridate::year(date) %in% c(nam_covid, song_loai)) %>%
  group_by(thang = lubridate::month(date)) %>%
  summarise(ca_ngay_tb = mean(I), .groups = "drop")
thang_cat <- ca_thang$thang[which.min(ca_thang$ca_ngay_tb)]
cat(sprintf("\nTháng thấp điểm: %d → làn sóng tính từ 01/%02d đến hết tháng %d năm sau\n",
            thang_cat, thang_cat, (thang_cat + 10) %% 12 + 1))
print(ca_thang, n = Inf)

ca <- ca %>%
  mutate(nam_song = lubridate::year(date) - (lubridate::month(date) < thang_cat),
         song     = if (thang_cat == 1) as.character(nam_song) else sprintf("%d/%02d", nam_song, (nam_song + 1) %% 100))

dinh <- ca %>%
  group_by(nam_song, song) %>%
  summarise(bat_dau = min(date), ket_thuc = max(date), n_ngay = n(),
            ngay_dinh = date[which.max(I_7)], dinh_I7 = max(I_7, na.rm = TRUE), .groups = "drop") %>%
  filter(bat_dau == as.Date(sprintf("%d-%02d-01", nam_song, thang_cat)),
         ket_thuc == as.Date(sprintf("%d-%02d-01", nam_song + 1, thang_cat)) - 1,
         nam_song != song_loai)

#───────────────────────────────────────────────────────────────────────────────
# Δt giữa điểm cảnh báo và đỉnh ca bệnh
#───────────────────────────────────────────────────────────────────────────────
first_cb <- function(x, a, b) {
  x <- x[!is.na(x) & x >= a & x <= b]
  if (length(x)) min(x) else as.Date(NA)
}

cb_song <- dinh %>%
  tidyr::crossing(method = factor(methods, levels = methods)) %>%
  left_join(cb_city %>% filter(canh_bao) %>% select(method, ngay_cb = date),
            by = "method", relationship = "many-to-many") %>%
  group_by(nam_song, song, bat_dau, ket_thuc, ngay_dinh, dinh_I7, method) %>%
  summarise(n_lan_cb = sum(!is.na(ngay_cb) & ngay_cb >= bat_dau[1] & ngay_cb <= ngay_dinh[1]),
            ngay_cb  = first_cb(ngay_cb, bat_dau[1], ngay_dinh[1]), .groups = "drop") %>%
  left_join(cb_city %>% select(method, bat_dau = date, chuoi_dau = chuoi), by = c("method", "bat_dau")) %>%
  mutate(dt               = as.numeric(ngay_dinh - ngay_cb),
         dang_cb_dau_song = chuoi_dau >= n_lien_tiep)

bang_4_6_chi_tiet <- cb_song %>%
  arrange(nam_song, method) %>%
  transmute(`Làn sóng`                     = song,
            `Phương pháp`                  = method,
            `Ngày đỉnh ca`                 = format(ngay_dinh, "%d/%m/%Y"),
            `Số ca đỉnh (TB 7 ngày)`       = formatC(dinh_I7, format = "f", digits = 1, big.mark = ".", decimal.mark = ","),
            `Ngày cảnh báo`                = if_else(is.na(ngay_cb), "Không cảnh báo trước đỉnh", format(ngay_cb, "%d/%m/%Y")),
            `Δt (ngày)`                    = dt,
            `Số lần cảnh báo trước đỉnh`   = n_lan_cb,
            `Đang cảnh báo từ đầu làn sóng` = if_else(dang_cb_dau_song, "Có", "Không"))

cat("\nChi tiết từng làn sóng\n"); print(bang_4_6_chi_tiet, n = Inf, width = Inf)
write_excel_csv(bang_4_6_chi_tiet, "output/bang_4_6_chi_tiet.csv")

#───────────────────────────────────────────────────────────────────────────────
# TLCC giữa Rt và số ca
#───────────────────────────────────────────────────────────────────────────────
tlcc <- cb_city %>%
  group_by(method) %>%
  group_modify(~ {
    R7 <- ma7(.x$R)
    I7 <- ma7(if_else(.x$ngoai, NA_real_, as.numeric(.x$I)))
    n  <- length(R7)
    tibble(k = 0:k_max,
           rho = vapply(0:k_max, function(k) cor(R7[1:(n - k)], I7[(k + 1):n], use = "complete.obs"), numeric(1)))
  }) %>%
  ungroup()

k_opt <- tlcc %>%
  group_by(method) %>%
  slice_max(rho, n = 1, with_ties = FALSE) %>%
  ungroup() %>%
  select(method, k_opt = k, rho_max = rho)

#───────────────────────────────────────────────────────────────────────────────
# Bảng 4.6
#───────────────────────────────────────────────────────────────────────────────
f0 <- function(x) formatC(x, format = "f", digits = 0, big.mark = ".", decimal.mark = ",")
f1 <- function(x) formatC(x, format = "f", digits = 1, decimal.mark = ",")
f2 <- function(x) formatC(x, format = "f", digits = 2, decimal.mark = ",")
tom_tat <- function(x) {
  x <- x[!is.na(x)]
  if (!length(x)) return("–")
  sprintf("%s (%s–%s)", f0(median(x)), f0(min(x)), f0(max(x)))
}

bang_4_6 <- cb_song %>%
  group_by(method) %>%
  summarise(n_song        = n(),
            n_cb          = sum(!is.na(dt)),
            lan_cb        = sum(n_lan_cb),
            dt_tat_ca     = tom_tat(dt),
            n_song_k2021  = sum(nam_song != nam_covid),
            n_cb_k2021    = sum(!is.na(dt) & nam_song != nam_covid),
            lan_cb_k2021  = sum(n_lan_cb[nam_song != nam_covid]),
            dt_k2021      = tom_tat(dt[nam_song != nam_covid]),
            .groups = "drop") %>%
  left_join(k_opt, by = "method") %>%
  transmute(`Phương pháp`                                   = method,
            `Số làn sóng có cảnh báo trước đỉnh`            = sprintf("%d/%d", n_cb, n_song),
            `Số lần cảnh báo trước đỉnh, tổng (TB/làn sóng)` = sprintf("%d (%s)", lan_cb, f1(lan_cb / n_song)),
            `Δt (ngày), trung vị (min–max)`                 = dt_tat_ca,
            `Số làn sóng có cảnh báo trước đỉnh, trừ 2021`  = sprintf("%d/%d", n_cb_k2021, n_song_k2021),
            `Số lần cảnh báo trước đỉnh, trừ 2021, tổng (TB/làn sóng)` = sprintf("%d (%s)", lan_cb_k2021, f1(lan_cb_k2021 / n_song_k2021)),
            `Δt (ngày) trừ 2021, trung vị (min–max)`        = dt_k2021,
            `Độ trễ tối ưu k_opt (ngày)`                    = k_opt,
            `ρ cực đại`                                     = f2(rho_max))

cat("\nBảng 4.6\n"); print(bang_4_6, width = Inf)
write_excel_csv(bang_4_6, "output/bang_4_6.csv")

#───────────────────────────────────────────────────────────────────────────────
# Hình 4.3: TLCC
#───────────────────────────────────────────────────────────────────────────────
theme_tl <- theme_minimal(base_size = base_size) +
  theme(panel.grid.minor = element_blank(),
        legend.position  = "top",
        legend.key.width = unit(2.2, "lines"))

hinh_4_3 <- ggplot(tlcc, aes(k, rho, colour = method, linetype = method)) +
  geom_hline(yintercept = 0, colour = "grey45", linewidth = 0.4) +
  geom_line(linewidth = 0.8) +
  geom_point(data = k_opt, aes(k_opt, rho_max), size = 3.5, show.legend = FALSE) +
  scale_colour_manual(values = cols, name = NULL) +
  scale_linetype_manual(values = ltys, name = NULL) +
  scale_x_continuous(breaks = seq(0, k_max, 15)) +
  scale_y_continuous(labels = scales::label_number(big.mark = ".", decimal.mark = ",")) +
  labs(x = "Độ trễ k (ngày, Rt đi trước số ca)", y = "Hệ số tương quan chéo ρ(k)") +
  theme_tl
hinh_4_3
ggsave("output/hinh_4_3.png", hinh_4_3, width = 14, height = 8, dpi = 300, bg = "white")

#───────────────────────────────────────────────────────────────────────────────
# Hình: điểm cảnh báo và đỉnh ca bệnh theo làn sóng
#───────────────────────────────────────────────────────────────────────────────
lab_song <- function(s, n) if_else(n == nam_covid, paste0(s, " (COVID-19)"), s)
ca_song  <- ca %>%
  semi_join(dinh, by = "song") %>%
  mutate(song = lab_song(song, nam_song))
y_song    <- ca_song %>% group_by(song) %>% summarise(y_song = max(I), .groups = "drop")
cb_ve    <- cb_song %>%
  mutate(song = lab_song(song, nam_song)) %>%
  left_join(y_song, by = "song") %>%
  mutate(y_lan = -y_song * 0.08 * as.integer(method))
dinh_ve  <- dinh %>% mutate(song = lab_song(song, nam_song))

hinh_cb <- ggplot(ca_song, aes(date)) +
  geom_col(aes(y = I), fill = "grey80", width = 1) +
  geom_line(aes(y = I_7), colour = "grey20", linewidth = 0.4, na.rm = TRUE) +
  geom_vline(data = filter(cb_ve, !is.na(ngay_cb)),
             aes(xintercept = ngay_cb, colour = method, linetype = method), linewidth = 0.7) +
  geom_vline(data = dinh_ve, aes(xintercept = ngay_dinh), colour = "black", linewidth = 0.7) +
  geom_point(data = dinh_ve, aes(ngay_dinh, dinh_I7), shape = 21, fill = "white", colour = "black", size = 3.5, stroke = 1) +
  geom_segment(data = filter(cb_ve, !is.na(ngay_cb)),
               aes(x = ngay_cb, xend = ngay_dinh, y = y_lan, yend = y_lan, colour = method), linewidth = 1.6) +
  geom_point(data = filter(cb_ve, !is.na(ngay_cb)), aes(ngay_cb, y_lan, colour = method), size = 3) +
  facet_wrap(~ song, ncol = 2, scales = "free") +
  scale_colour_manual(values = cols, name = NULL) +
  scale_linetype_manual(values = ltys, name = NULL) +
  scale_x_date(date_breaks = "2 months", date_labels = "%m/%y") +
  scale_y_continuous(breaks = function(l) { b <- scales::breaks_extended()(l); b[b >= 0] },
                     labels = scales::label_number(big.mark = ".", decimal.mark = ",")) +
  labs(x = "Ngày nhập viện", y = "Số ca") +
  theme_tl +
  theme(strip.text = element_text(face = "bold", size = base_size))
hinh_cb
ggsave("output/hinh_canh_bao_dinh.png", hinh_cb, width = 16, height = 18, dpi = 300, bg = "white")

# Lưu kết quả
saveRDS(list(cb_city = cb_city, t_common = t_common, thang_cat = thang_cat, dinh = dinh,
             cb_song = cb_song, tlcc = tlcc, k_opt = k_opt), "output/rt_tlcc.rds")