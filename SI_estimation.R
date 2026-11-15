# Ước tính Khoảng thời gian thế hệ - nối tiếp (SI - GI)
library(coga)

#───────────────────────────────────────────────────────────────────────────────
# Tham số
#───────────────────────────────────────────────────────────────────────────────
b0 <- 7.9;  b1 <- 0.21
U    <- 35    # Độ dài SI tối đa (ngày)
T_lo <- 15    # Nhiệt độ tối thiểu sinh học Ae. aegypti (°C)
T_hi <- b0 / b1     # ≈ 37.6°C — điểm singularity (scale_IM = 0)


#───────────────────────────────────────────────────────────────────────────────
# Kiểm tra nhiệt độ:
#───────────────────────────────────────────────────────────────────────────────

check_temp <- function(T, verbose = TRUE) {
  if (T < T_lo) {
    warning(sprintf("T=%.1f°C dưới ngưỡng sinh học (%.0f°C) — Ae. aegypti ngừng hoạt động", T, T_lo))
    return(FALSE)
  }
  if ((b0 - b1 * T) <= 0) {
    warning(sprintf("T=%.1f°C vượt điểm singularity (%.1f°C) — scale_IM ≤ 0", T, T_hi))
    return(FALSE)
  }
  if (verbose && T > 32) {
    message(sprintf("T=%.1f°C ngoài phạm vi tối ưu (15-32°C)", T))
  }
  TRUE
}

#───────────────────────────────────────────────────────────────────────────────
# Hàm ước tính SI
#───────────────────────────────────────────────────────────────────────────────

# pcoga(x, shape, rate): CDF của tổng 4 Gamma độc lập tại điểm x
#
# Thứ tự 4 giai đoạn: [IIP, EIP, THM, TMH]
#   shape = c(a_IIP, a_EIP, a_THM, a_TMH)
#   rate  = c(r_IIP, r_EIP, r_THM, r_TMH)

# Tham số shape (a) và rate (r):
#   IIP  : Gamma(shape=16,   rate=2.7 )
#   EIP  : Exp  (shape=1,    rate=0.23)  ← ti version
#   EIP  : Gamma(shape=4.3,  scale=b0 - b1*T )  ← td version
#   THM  : Exp  (shape=1,    rate=1   )
#   TMH  : Exp  (shape=1,    rate=1   )


# --- Rời rạc hoá: w_u = ∫_{u-1}^{u} [F(v+1) - F(v)] dv, u = 1..U ---
discr_w <- function(shape, rate, h = 0.1) {
  v  <- seq(0, U + 1, by = h)
  Fv <- pcoga(v, shape = shape, rate = rate)
  G  <- c(0, cumsum((head(Fv, -1) + tail(Fv, -1)) / 2 * h))
  Gu <- G[round((0:(U + 1)) / h) + 1]
  w  <- Gu[3:(U + 2)] - 2 * Gu[2:(U + 1)] + Gu[1:U]
  if (sum(w) <= 0) return(rep(0, U))
  w / sum(w)
}

# --- ti-SI: không phụ thuộc T, tính một lần ---
calc_w_ti <- function() {
  a_ind <- c(16,   1,    1,  1)
  r_ind <- c(2.7,  0.23, 1,  1)
  
  discr_w(a_ind, r_ind)
}

# --- td-SI: phụ thuộc T, tính tại mỗi ngày ---
calc_w_td <- function(T, verbose = TRUE) {
  if (!check_temp(T, verbose)) return(rep(0, U))
  
  a_dep <- c(16,   4.3,           1,  1)
  r_dep <- c(2.7,  1/(b0 - b1*T), 1,  1)
  
  discr_w(a_dep, r_dep)
}


#───────────────────────────────────────────────────────────────────────────────
# Kiểm tra hàm SI và vẽ biểu đồ SI
#───────────────────────────────────────────────────────────────────────────────

test_SI <- function(temps = c(25, 27, 28, 29, 30, 32),
                    plot  = TRUE) {
  
  days <- 1:U
  w_ti <- calc_w_ti()
  
  # Thống kê ti-SI
  mean_ti   <- sum(days * w_ti)
  median_ti <- days[which(cumsum(w_ti) >= 0.5)[1]]
  mode_ti   <- days[which.max(w_ti)]
  
  cat("=== SERIAL INTERVAL — THỐNG KÊ ===\n\n")
  cat(sprintf("%-30s %6s %6s %6s %6s\n",
              "Phân phối", "Mean", "Median", "Mode", "Sum_w"))
  cat(strrep("-", 58), "\n")
  cat(sprintf("%-30s %6.1f %6.1f %6.1f %6.4f\n",
              "ti-SI (EIP: Exp rate=0.23)", mean_ti, median_ti, mode_ti, sum(w_ti)))
  
  for (T in temps) {
    w_td <- calc_w_td(T)
    if (all(w_td == 0)) {
      cat(sprintf("%-30s  %s\n", paste0("td-SI (T=", T, "°C)"), "NGOÀI PHẠM VI"))
      next
    }
    mean_td   <- sum(days * w_td)
    median_td <- days[which(cumsum(w_td) >= 0.5)[1]]
    mode_td   <- days[which.max(w_td)]
    cat(sprintf("%-30s %6.1f %6.1f %6.1f %6.4f  [scale_IM=%.3f]\n",
                paste0("td-SI (T=", T, "°C)"),
                mean_td, median_td, mode_td, sum(w_td), b0 - b1*T))
  }
  cat("\n")
  
  # Vẽ hình nếu yêu cầu
  if (plot) {
    library(ggplot2)
    library(dplyr)
    
    n_temp <- length(temps)
    pal_td <- colorRampPalette(c("#2196F3", "#4CAF50", "#FF5722"))(n_temp)
    
    df_plot <- bind_rows(
      data.frame(Ngay = days, w = w_ti,
                 Nhan = "ti-SI (Exp 0.23)",
                 Mau  = "#9C27B0", Kieu = "dashed"),
      bind_rows(lapply(seq_along(temps), function(i) {
        T   <- temps[i]
        w   <- calc_w_td(T)
        data.frame(Ngay = days, w = w,
                   Nhan = paste0("td-SI (T=", T, "°C)"),
                   Mau  = pal_td[i], Kieu = "solid")
      }))
    )
    
    p <- ggplot(df_plot, aes(x = Ngay, y = w,
                             color = Nhan, linetype = Kieu)) +
      geom_line(linewidth = 0.9) +
      scale_color_manual(values = setNames(df_plot$Mau,
                                           df_plot$Nhan),
                         name = "Mô hình") +
      scale_linetype_manual(values = c("dashed", "solid"),
                            guide  = "none") +
      scale_x_continuous(breaks = seq(0, 35, 5)) +
      labs(
        title    = "Phân bố Khoảng thời gian thế hệ của Sốt xuất huyết Dengue",
        x = "Thời gian (Days)",
        y = "Mật độ xác suất lây nhiễm (Density)"
      ) +
      theme_bw(base_size = 12) +
      theme(legend.position   = "right",
            plot.title        = element_text(face = "bold"),
            plot.subtitle     = element_text(size = 10, color = "grey40"),
            panel.grid.minor  = element_blank())
    
    print(p)
    return(invisible(list(plot = p, data = df_plot)))
  }
}


#───────────────────────────────────────────────────────────────────────────────
# SI theo Mills et al. (2025): Monte Carlo theo từng giai đoạn
#───────────────────────────────────────────────────────────────────────────────
N_mc    <- 2000
seed_mc <- 2026

# --- Tham số các giai đoạn (Siraj et al. 2017) ---
mills_par <- function() {
  p <- mills$set_siraj_2017_params()
  list(iip = p[1:3], eip = p[4:6],
       hm  = mills$mle.norm(mills$hinfectiousness(1)$histo))
}

# --- Tỷ lệ chết của muỗi theo nhiệt độ làm tròn 0,01°C ---
mills_mort_tab <- function(T_all) {
  key <- sort(unique(round(T_all * 100)))
  data.frame(key = key, mort = vapply(key / 100, mills$mortalityRT, numeric(1)))
}

# --- N mẫu tau tại ngày t (vector hoá time_varying_monte_carlo_generator_function_temps) ---
mills_tau <- function(t, Tv, mort_t, par, N = N_mc) {
  rlnT <- function(n, pr, temp) rlnorm(n, meanlog = exp(pr[1] + pr[2] * temp), sdlog = 1 / sqrt(pr[3]))
  aV <- rexp(N, mort_t[t])
  TW <- Tv[pmax(t - round(aV), 1)]
  aW <- rlnT(N, par$eip, TW)
  r  <- aW > t - aV;           aW[r] <- rlnT(sum(r), par$eip, TW[r])
  aI <- rnorm(N, par$hm[1], par$hm[2])
  r  <- aI > t - aV - aW;      aI[r] <- rnorm(sum(r), par$hm[1], par$hm[2])
  TE <- Tv[pmax(round(t - aV - aW - aI), 1)]
  aE <- rlnT(N, par$iip, TE)
  r  <- aE > t - aV - aW - aI; aE[r] <- rlnT(sum(r), par$iip, TE[r])
  aE + aW + aV + aI
}

# --- Độ dài tối đa L: phân vị q của độ trễ theo ngày ---
mills_L <- function(Tv, mort, par, q = 0.999, N = N_mc, seed = seed_mc) {
  set.seed(seed)
  mort_t <- mort$mort[match(round(Tv * 100), mort$key)]
  d <- unlist(lapply(seq_along(Tv), function(t) floor(runif(N) + mills_tau(t, Tv, mort_t, par, N))))
  as.integer(ceiling(quantile(d, q, names = FALSE)))
}

# --- Ma trận W[t, u], u = 1..L: rời rạc hoá floor(U(0,1) + tau), chuẩn hoá theo dòng ---
mills_W <- function(Tv, mort, par, L, N = N_mc, seed = seed_mc) {
  set.seed(seed)
  mort_t <- mort$mort[match(round(Tv * 100), mort$key)]
  W   <- matrix(0, length(Tv), L)
  cut <- 0
  for (t in seq_along(Tv)) {
    d   <- floor(runif(N) + mills_tau(t, Tv, mort_t, par, N))
    cut <- cut + sum(d > L)
    w   <- tabulate(d[d >= 1 & d <= L], L)
    W[t, ] <- w / sum(w)
  }
  attr(W, "frac_cut") <- cut / (N * length(Tv))
  W
}