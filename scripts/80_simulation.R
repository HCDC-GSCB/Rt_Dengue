# Mô phỏng dữ liệu: độ chính xác so với Rt thật (Bảng 4.5)
source("scripts/10_clean_data.R")
source("scripts/50_estimate_SI.R")
source("scripts/55_rt_functions.R")

# Đọc kết quả
td <- readRDS("output/rt_td.rds")

# Tham số
n_rep     <- 100
n0        <- 2000
sim_start <- as.Date("2017-01-01")
sim_end   <- as.Date("2019-12-31")
alpha     <- 0.3
ngay_dinh <- 152
T_step    <- 0.01
seed_sim  <- 2026
n_cores   <- min(4, max(1, parallel::detectCores() - 1))
methods   <- c("ti-Rt, EpiEstim", "ti-Rt, EpiFilter", "td-Rt, EpiFilter", "td-Rt, SS")
cols      <- setNames(c("#2a78d6", "#eb6834", "#1baf7a", "#eda100"), methods)
ltys      <- setNames(c("solid", "22", "solid", "22"), methods)
base_size <- 22

#───────────────────────────────────────────────────────────────────────────────
# Chuẩn bị đầu vào
#───────────────────────────────────────────────────────────────────────────────
# Chuỗi ngày và nhiệt độ
sim <- city_daily_long %>%
  filter(date_hosp >= sim_start, date_hosp <= sim_end) %>%
  transmute(t = row_number(), date = date_hosp, T_thuc = t2m)
n_day  <- nrow(sim)
T_hang <- mean(city_daily_long$t2m)

# Khoảng thời gian thế hệ theo nhiệt độ (Codeço)
T_key <- sort(unique(round(c(sim$T_thuc, T_hang) / T_step)))
W_tab <- t(vapply(T_key * T_step, calc_w_td, numeric(U), verbose = FALSE))
get_W <- function(T) W_tab[match(round(T / T_step), T_key), , drop = FALSE]
w_ti  <- calc_w_ti()

# Khoảng thời gian thế hệ của Mills
par_mills <- mills_par()
W_ss_hang <- mills_W(rep(T_hang, n_day), mills_mort_tab(T_hang), par_mills, td$L_mills)
W_ss_thuc <- td$W_mills_city[match(sim$date, city_daily_long$date_hosp), , drop = FALSE]
t_common  <- max(U + tau, td$L_mills + 1)

# Kịch bản
R_sin <- 1 + alpha * cos(2 * pi * (lubridate::yday(sim$date) - ngay_dinh) / 365.25)
kich_ban <- list(
  kb1 = list(ten = "Kịch bản 1: Rt = 1, nhiệt độ hằng số",        R = rep(1, n_day), T = rep(T_hang, n_day), W_ss = W_ss_hang),
  kb2 = list(ten = "Kịch bản 2: Rt hình sin, nhiệt độ hằng số",   R = R_sin,         T = rep(T_hang, n_day), W_ss = W_ss_hang),
  kb3 = list(ten = "Kịch bản 3: Rt = 1, nhiệt độ thực tế",        R = rep(1, n_day), T = sim$T_thuc,         W_ss = W_ss_thuc),
  kb4 = list(ten = "Kịch bản 4: Rt hình sin, nhiệt độ thực tế",   R = R_sin,         T = sim$T_thuc,         W_ss = W_ss_thuc)
)
kich_ban <- lapply(kich_ban, function(kb) {
  kb$W <- get_W(kb$T)
  kb$C <- t(apply(kb$W, 1, cumsum))
  kb$C[, U] <- 1
  kb
})
ten_kb <- vapply(kich_ban, `[[`, "", "ten")

cat(sprintf("\nMô phỏng %s – %s (%d ngày) | Nhiệt độ hằng số = %.2f°C | Cửa sổ đánh giá: t >= %d\n",
            format(sim_start, "%d/%m/%Y"), format(sim_end, "%d/%m/%Y"), n_day, T_hang, t_common))
cat(sprintf("Tỷ lệ mẫu tau > L_mills ở nhiệt độ hằng số: %.4f\n", attr(W_ss_hang, "frac_cut")))

#───────────────────────────────────────────────────────────────────────────────
# Hàm mô phỏng và đánh giá
#───────────────────────────────────────────────────────────────────────────────
# Quá trình phân nhánh: R và w theo ngày khởi phát của ca nguồn
sim_branch <- function(R, C, n0) {
  n     <- length(R)
  t_cur <- rep(1L, n0)
  I     <- tabulate(t_cur, n)
  while (length(t_cur)) {
    cha <- rep(t_cur, rpois(length(t_cur), R[t_cur]))
    if (!length(cha)) break
    con   <- cha + 1L + rowSums(C[cha, , drop = FALSE] < runif(length(cha)))
    t_cur <- con[con <= n]
    I     <- I + tabulate(t_cur, n)
  }
  I
}

# Rt tức thời thật: E[I_t] / Λ_t theo mô hình sinh dữ liệu
R_that <- function(I, R, W) {
  n   <- length(I)
  num <- den <- numeric(n)
  for (u in seq_len(ncol(W))) {
    idx      <- (u + 1):n
    num[idx] <- num[idx] + (I * R * W[, u])[idx - u]
    den[idx] <- den[idx] + (I * W[, u])[idx - u]
  }
  num / den
}

calc_metrics <- function(I, I_fit, I_pred, R_hat, R_true, keep) {
  ok_R    <- keep & !is.na(R_hat) & is.finite(R_true)
  ok_fit  <- keep & !is.na(I_fit)
  ok_pred <- keep & !is.na(I_pred)
  pair    <- keep[-1] & keep[-length(keep)]
  naive   <- mean(abs(diff(I))[pair])
  sse     <- sum((I[ok_fit] - I_fit[ok_fit])^2)
  sst     <- sum((I[ok_fit] - mean(I[ok_fit]))^2)
  tibble(MSE_R = mean((R_hat[ok_R] - R_true[ok_R])^2),
         R2    = 1 - sse / sst,
         MSE   = sse / sum(ok_fit),
         MASE  = mean(abs(I[ok_pred] - I_pred[ok_pred])) / naive)
}

chay_mot_lan <- function(k, r) {
  kb <- kich_ban[[k]]
  set.seed(seed_sim + 1000 * k + r)
  I    <- sim_branch(kb$R, kb$C, n0)
  Rt   <- R_that(I, kb$R, kb$W)
  ti_r <- estimate_ti(I, sim$date, w_ti, smooth = FALSE)
  td_r <- estimate_td(I, sim$date, kb$W, smooth = FALSE)
  ss_r <- estimate_td(I, sim$date, kb$W_ss, smooth = FALSE)
  est  <- list(list(R = ti_r$ee_mean, fit = ti_r$ee_I_fit, pred = ti_r$ee_I_pred),
               list(R = ti_r$ef_mean, fit = ti_r$ef_I_fit, pred = ti_r$ef_I_pred),
               list(R = td_r$ef_mean, fit = td_r$ef_I_fit, pred = td_r$ef_I_pred),
               list(R = ss_r$ef_mean, fit = ss_r$ef_I_fit, pred = ss_r$ef_I_pred))
  keep <- seq_len(n_day) >= t_common
  list(
    metrics = bind_rows(lapply(seq_along(est), function(j)
      calc_metrics(I, est[[j]]$fit, est[[j]]$pred, est[[j]]$R, Rt, keep) %>% mutate(method = methods[j]))) %>%
      mutate(kich_ban = names(kich_ban)[k], lan = r, tong_ca = sum(I), ca_ngay = mean(I[keep]),
             ca_ngay_min = min(I[keep])),
    series  = tibble(kich_ban = names(kich_ban)[k], lan = r, t = seq_len(n_day), I = I, R_true = Rt,
                     R1 = est[[1]]$R, R2 = est[[2]]$R, R3 = est[[3]]$R, R4 = est[[4]]$R)
  )
}

#───────────────────────────────────────────────────────────────────────────────
# Chạy (song song)
#───────────────────────────────────────────────────────────────────────────────
viec <- expand.grid(r = seq_len(n_rep), k = seq_along(kich_ban))
cl   <- parallel::makeCluster(n_cores)
invisible(parallel::clusterEvalQ(cl, suppressMessages({ library(dplyr); library(EpiEstim) })))
parallel::clusterExport(cl, c("viec", "kich_ban", "sim", "n0", "n_day", "seed_sim", "t_common", "w_ti", "methods",
                              "sim_branch", "R_that", "calc_metrics", "chay_mot_lan",
                              "estimate_ti", "estimate_td", "calc_lambda", "split_local", "run_epiestim",
                              "run_epifilter", "epifilter", "U", "tau", "mean_prior", "std_prior",
                              "Rmin", "Rmax", "m", "eta", "conf"))
t0  <- Sys.time()
out <- vector("list", nrow(viec))
for (b in split(seq_len(nrow(viec)), ceiling(seq_len(nrow(viec)) / (4 * n_cores)))) {
  out[b] <- parallel::parLapply(cl, b, function(i) chay_mot_lan(viec$k[i], viec$r[i]))
  msg_progress(max(b), nrow(viec), ten_kb[viec$k[max(b)]], t0)
}
parallel::stopCluster(cl)

kq    <- bind_rows(lapply(out, `[[`, "metrics"))
chuoi <- bind_rows(lapply(out, `[[`, "series"))

cat("\nSố ca mô phỏng trong cửa sổ đánh giá\n")
print(kq %>%
        distinct(kich_ban, lan, tong_ca, ca_ngay, ca_ngay_min) %>%
        group_by(kich_ban) %>%
        summarise(tong_ca_tb = mean(tong_ca), ca_ngay_tb = mean(ca_ngay),
                  ca_ngay_thap_nhat = min(ca_ngay_min), .groups = "drop"))

#───────────────────────────────────────────────────────────────────────────────
# Bảng 4.5
#───────────────────────────────────────────────────────────────────────────────
f <- function(x, d) formatC(x, format = "f", digits = d, big.mark = ".", decimal.mark = ",")

bang_4_5_num <- kq %>%
  mutate(method = factor(method, levels = methods)) %>%
  group_by(kich_ban, method) %>%
  summarise(n_lan = n(), MSE_R = mean(MSE_R), R2 = mean(R2), MSE = mean(MSE), MASE = mean(MASE),
            .groups = "drop") %>%
  group_by(kich_ban) %>%
  mutate(hang = rank(MSE_R, ties.method = "min")) %>%
  ungroup()

bang_4_5 <- bang_4_5_num %>%
  transmute(`Kịch bản`                  = unname(ten_kb[kich_ban]),
            `Phương pháp`               = method,
            `MSE của Rt (so với Rt thật)` = f(MSE_R, 5),
            `Xếp hạng theo MSE của Rt`  = hang,
            `R²`                        = f(R2, 3),
            `MSE`                       = f(MSE, 2),
            `MASE`                      = f(MASE, 3))

cat("\nBảng 4.5\n"); print(bang_4_5, n = Inf, width = Inf)
write_excel_csv(bang_4_5, "output/bang_4_5.csv")

#───────────────────────────────────────────────────────────────────────────────
# Bảng phụ 4.5: so sánh cặp td-EpiFilter với ti-EpiFilter trên cùng lần lặp
#───────────────────────────────────────────────────────────────────────────────
bang_4_5_phu_num <- kq %>%
  filter(method %in% methods[2:3]) %>%
  select(kich_ban, lan, method, MSE_R) %>%
  pivot_wider(names_from = method, values_from = MSE_R) %>%
  rename(ti = all_of(methods[2]), td = all_of(methods[3])) %>%
  mutate(chenh = td - ti) %>%
  group_by(kich_ban) %>%
  summarise(MSE_ti   = mean(ti),
            MSE_td   = mean(td),
            chenh_tb = mean(chenh),
            ktc_duoi = chenh_tb - 1.96 * sd(chenh) / sqrt(n()),
            ktc_tren = chenh_tb + 1.96 * sd(chenh) / sqrt(n()),
            pct_td_tot_hon = 100 * mean(chenh < 0),
            .groups = "drop")

bang_4_5_phu <- bang_4_5_phu_num %>%
  transmute(`Kịch bản`                        = unname(ten_kb[kich_ban]),
            `MSE của Rt, ti-Rt EpiFilter`     = f(MSE_ti, 5),
            `MSE của Rt, td-Rt EpiFilter`     = f(MSE_td, 5),
            `Chênh lệch td − ti (KTC 95%)`    = sprintf("%s (%s; %s)", f(chenh_tb, 5), f(ktc_duoi, 5), f(ktc_tren, 5)),
            `Chênh lệch tương đối (%)`        = f(100 * chenh_tb / MSE_ti, 1),
            `% lần lặp td tốt hơn`            = f(pct_td_tot_hon, 1))

cat("\nBảng phụ 4.5\n"); print(bang_4_5_phu, n = Inf, width = Inf)
write_excel_csv(bang_4_5_phu, "output/bang_4_5_phu.csv")

#───────────────────────────────────────────────────────────────────────────────
# Hình phụ: Rt thật và Rt ước tính trung bình qua các lần lặp
#───────────────────────────────────────────────────────────────────────────────
ve <- chuoi %>%
  filter(t >= t_common) %>%
  group_by(kich_ban, t) %>%
  summarise(across(c(R_true, R1, R2, R3, R4), ~ mean(.x, na.rm = TRUE)), .groups = "drop") %>%
  pivot_longer(R1:R4, names_to = "method", values_to = "R") %>%
  mutate(method = factor(methods[as.integer(sub("R", "", method))], levels = methods),
         ten    = factor(unname(ten_kb[kich_ban]), levels = ten_kb),
         date   = sim$date[t])

hinh_mp <- ggplot(ve, aes(date)) +
  geom_hline(yintercept = 1, colour = "grey45", linetype = "dashed", linewidth = 0.4) +
  geom_line(aes(y = R, colour = method, linetype = method), linewidth = 0.7) +
  geom_line(data = distinct(ve, ten, date, R_true), aes(y = R_true), colour = "black", linewidth = 1.1) +
  facet_wrap(~ ten, ncol = 2) +
  scale_colour_manual(values = cols, name = NULL) +
  scale_linetype_manual(values = ltys, name = NULL) +
  scale_x_date(date_breaks = "6 months", date_labels = "%m/%y") +
  scale_y_continuous(labels = scales::label_number(big.mark = ".", decimal.mark = ",")) +
  labs(x = NULL, y = "Rt (trung bình qua các lần lặp)") +
  theme_minimal(base_size = base_size) +
  theme(panel.grid.minor = element_blank(),
        legend.position  = "top",
        legend.key.width = unit(2.2, "lines"),
        strip.text       = element_text(face = "bold", size = base_size))
hinh_mp
ggsave("output/hinh_phu_mo_phong.png", hinh_mp, width = 16, height = 11, dpi = 300, bg = "white")

# Lưu kết quả
saveRDS(list(kq = kq, chuoi = chuoi, bang_4_5 = bang_4_5_num, bang_4_5_phu = bang_4_5_phu_num,
             T_hang = T_hang, t_common = t_common,
             ten_kich_ban = ten_kb), "output/mo_phong.rds")