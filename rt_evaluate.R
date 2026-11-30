# Đánh giá độ chính xác trên dữ liệu thực: R², MSE, MASE (Bảng 4.3, 4.4)
library(tidyverse)

# Đọc kết quả
ti <- readRDS("output/rt_ti.rds")
td <- readRDS("output/rt_td.rds")

# Tham số
trans_start <- as.Date("2025-07-01")
trans_end   <- as.Date("2025-08-31")
methods     <- c("ti-Rt, EpiEstim", "ti-Rt, EpiFilter", "td-Rt, EpiFilter", "td-Rt, SS")
scenarios   <- c(chinh   = "Chính (loại 01/07–31/08/2025)",
                 do_nhay = "Độ nhạy (giữ giai đoạn chuyển tiếp)")

# Gộp số ca khớp và số ca dự báo một bước của 4 phương pháp
pick_I <- function(d, method, pre) {
  d %>%
    transmute(across(any_of("new_commune_ward")), t, date, I, method = method,
              I_fit  = .data[[paste0(pre, "_I_fit")]],
              I_pred = .data[[paste0(pre, "_I_pred")]], eval_window)
}
stack_I <- function(ti_d, td_d, ss_d) {
  bind_rows(pick_I(ti_d, methods[1], "ee"), pick_I(ti_d, methods[2], "ef"),
            pick_I(td_d, methods[3], "ef"), pick_I(ss_d, methods[4], "ef")) %>%
    mutate(method = factor(method, levels = methods))
}
city <- stack_I(ti$rt_ti_city, td$rt_td_city, td$rt_ss_city) %>% mutate(new_commune_ward = "Thành phố")
ward <- stack_I(ti$rt_ti_ward, td$rt_td_ward, td$rt_ss_ward)

# Cửa sổ đánh giá chung
t_common <- city %>%
  group_by(method) %>%
  summarise(t0 = min(t[eval_window])) %>%
  pull(t0) %>%
  max()

#───────────────────────────────────────────────────────────────────────────────
# Chỉ số độ chính xác
#───────────────────────────────────────────────────────────────────────────────
# R², MSE: số ca khớp; MASE: số ca dự báo một bước, mẫu số là dự báo I_t = I_{t-1}
calc_metrics <- function(I, I_fit, I_pred, keep) {
  ok_fit  <- keep & !is.na(I_fit)
  ok_pred <- keep & !is.na(I_pred)
  pair    <- keep[-1] & keep[-length(keep)]
  naive   <- mean(abs(diff(I))[pair])
  sse     <- sum((I[ok_fit] - I_fit[ok_fit])^2)
  sst     <- sum((I[ok_fit] - mean(I[ok_fit]))^2)
  tibble(n_ngay = sum(ok_fit),
         R2     = 1 - sse / sst,
         MSE    = sse / sum(ok_fit),
         MASE   = mean(abs(I[ok_pred] - I_pred[ok_pred])) / naive,
         naive  = naive)
}

eval_all <- function(d) {
  bind_rows(lapply(names(scenarios), function(sc) {
    d %>%
      arrange(new_commune_ward, method, t) %>%
      mutate(keep = t >= t_common &
               (sc == "do_nhay" | !(date >= trans_start & date <= trans_end))) %>%
      group_by(new_commune_ward, method) %>%
      group_modify(~ calc_metrics(.x$I, .x$I_fit, .x$I_pred, .x$keep)) %>%
      ungroup() %>%
      mutate(phan_tich = sc)
  }))
}

m_city <- eval_all(city)
m_ward <- eval_all(ward)

# Bước 1 và Bước 3: ngưỡng tối thiểu, xếp hạng theo MASE → MSE → R²
rank_methods <- function(m, need_R2) {
  m <- m %>% mutate(dat_nguong = MASE < 1 & (!need_R2 | R2 > 0))
  ok <- which(m$dat_nguong)
  m$hang <- NA_integer_
  m$hang[ok[order(m$MASE[ok], m$MSE[ok], -m$R2[ok])]] <- seq_along(ok)
  m
}

#───────────────────────────────────────────────────────────────────────────────
# Bảng 4.3: cấp thành phố
#───────────────────────────────────────────────────────────────────────────────
f  <- function(x, d) formatC(x, format = "f", digits = d, big.mark = ".", decimal.mark = ",")

bang_4_3_num <- m_city %>%
  group_by(phan_tich) %>%
  group_modify(~ rank_methods(.x, need_R2 = TRUE)) %>%
  ungroup()

bang_4_3 <- bang_4_3_num %>%
  transmute(`Phân tích`         = unname(scenarios[phan_tich]),
            `Phương pháp`       = method,
            `Số ngày`           = n_ngay,
            `R²`                = f(R2, 3),
            `MSE`               = f(MSE, 2),
            `MASE`              = f(MASE, 3),
            `Đạt ngưỡng (B1)`   = if_else(dat_nguong, "Có", "Không"),
            `Xếp hạng (B3)`     = hang)

cat("\nBảng 4.3 — cấp thành phố\n"); print(bang_4_3, n = Inf, width = Inf)
write_excel_csv(bang_4_3, "output/bang_4_3.csv")

#───────────────────────────────────────────────────────────────────────────────
# Bảng 4.4: cấp phường/xã
#───────────────────────────────────────────────────────────────────────────────
loai <- m_ward %>%
  group_by(phan_tich, new_commune_ward) %>%
  summarise(loai = any(!is.finite(naive) | naive == 0), .groups = "drop")
cat("\nSố phường/xã loại do mẫu số MASE = 0:\n")
print(loai %>% group_by(phan_tich) %>% summarise(so_phuong_loai = sum(loai)))

m_ward_ok <- m_ward %>%
  semi_join(filter(loai, !loai), by = c("phan_tich", "new_commune_ward"))

thap_nhat <- m_ward_ok %>%
  group_by(phan_tich, new_commune_ward) %>%
  filter(MASE == min(MASE)) %>%
  mutate(w = 1 / n()) %>%
  group_by(phan_tich, method) %>%
  summarise(w = sum(w), .groups = "drop")

iqr_txt <- function(x, d) sprintf("%s (%s–%s)", f(median(x), d), f(quantile(x, 0.25), d), f(quantile(x, 0.75), d))

bang_4_4_num <- m_ward_ok %>%
  group_by(phan_tich, method) %>%
  summarise(n_phuong  = n(),
            R2_iqr    = iqr_txt(R2, 3),
            MSE_iqr   = iqr_txt(MSE, 2),
            MASE_iqr  = iqr_txt(MASE, 3),
            pct_MASE1 = 100 * mean(MASE < 1),
            R2 = mean(R2), MSE = mean(MSE), MASE = mean(MASE),
            .groups = "drop") %>%
  left_join(thap_nhat, by = c("phan_tich", "method")) %>%
  mutate(pct_thap_nhat = 100 * coalesce(w, 0) / n_phuong) %>%
  group_by(phan_tich) %>%
  group_modify(~ rank_methods(.x, need_R2 = FALSE)) %>%
  ungroup()

bang_4_4 <- bang_4_4_num %>%
  transmute(`Phân tích`                  = unname(scenarios[phan_tich]),
            `Phương pháp`                = method,
            `Số phường/xã`               = n_phuong,
            `MASE TB`                    = f(MASE, 3),
            `MASE trung vị (IQR)`        = MASE_iqr,
            `MSE TB`                     = f(MSE, 2),
            `MSE trung vị (IQR)`         = MSE_iqr,
            `R² TB`                      = f(R2, 3),
            `R² trung vị (IQR)`          = R2_iqr,
            `% phường MASE thấp nhất`    = f(pct_thap_nhat, 1),
            `% phường MASE < 1`          = f(pct_MASE1, 1),
            `Đạt ngưỡng (B1)`            = if_else(dat_nguong, "Có", "Không"),
            `Xếp hạng (B3)`              = hang)

cat("\nBảng 4.4 — cấp phường/xã\n"); print(bang_4_4, n = Inf, width = Inf)
write_excel_csv(bang_4_4, "output/bang_4_4.csv")

#───────────────────────────────────────────────────────────────────────────────
# Bảng phụ 4.4: cấp phường/xã theo nhóm tổng số ca
#───────────────────────────────────────────────────────────────────────────────
nhom_ca <- ward %>%
  filter(method == methods[1]) %>%
  group_by(new_commune_ward) %>%
  summarise(tong_ca = sum(I), .groups = "drop") %>%
  mutate(nhom = ntile(tong_ca, 3)) %>%
  group_by(nhom) %>%
  mutate(nhom_lab = sprintf("%s (%s–%s ca)", c("Ít ca", "Trung bình", "Nhiều ca")[nhom],
                            f(min(tong_ca), 0), f(max(tong_ca), 0))) %>%
  ungroup()

m_ward_nhom <- m_ward_ok %>% left_join(nhom_ca, by = "new_commune_ward")

thap_nhat_nhom <- m_ward_nhom %>%
  group_by(phan_tich, new_commune_ward) %>%
  filter(MASE == min(MASE)) %>%
  mutate(w = 1 / n()) %>%
  group_by(phan_tich, nhom, method) %>%
  summarise(w = sum(w), .groups = "drop")

bang_4_4_phu_num <- m_ward_nhom %>%
  group_by(phan_tich, nhom, nhom_lab, method) %>%
  summarise(n_phuong  = n(),
            MASE_iqr  = iqr_txt(MASE, 3),
            pct_MASE1 = 100 * mean(MASE < 1),
            R2 = mean(R2), MSE = mean(MSE), MASE = mean(MASE),
            .groups = "drop") %>%
  left_join(thap_nhat_nhom, by = c("phan_tich", "nhom", "method")) %>%
  mutate(pct_thap_nhat = 100 * coalesce(w, 0) / n_phuong) %>%
  group_by(phan_tich, nhom) %>%
  group_modify(~ rank_methods(.x, need_R2 = FALSE)) %>%
  ungroup()

bang_4_4_phu <- bang_4_4_phu_num %>%
  transmute(`Phân tích`                  = unname(scenarios[phan_tich]),
            `Nhóm số ca`                 = nhom_lab,
            `Phương pháp`                = method,
            `Số phường/xã`               = n_phuong,
            `MASE TB`                    = f(MASE, 3),
            `MASE trung vị (IQR)`        = MASE_iqr,
            `% phường MASE thấp nhất`    = f(pct_thap_nhat, 1),
            `% phường MASE < 1`          = f(pct_MASE1, 1),
            `Xếp hạng (B3)`              = hang)

cat("\nBảng phụ 4.4 — cấp phường/xã theo nhóm tổng số ca\n"); print(bang_4_4_phu, n = Inf, width = Inf)
write_excel_csv(bang_4_4_phu, "output/bang_4_4_phu.csv")

# Lưu kết quả
saveRDS(list(m_city = m_city, m_ward = m_ward, t_common = t_common, nhom_ca = nhom_ca,
             bang_4_3 = bang_4_3_num, bang_4_4 = bang_4_4_num,
             bang_4_4_phu = bang_4_4_phu_num), "output/danh_gia.rds")