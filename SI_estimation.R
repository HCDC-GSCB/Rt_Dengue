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
                    plot  = TRUE,
                    x_max = U) {
  
  days <- 1:U
  w_ti <- calc_w_ti()
  f1   <- function(x) formatC(x, format = "f", digits = 1, decimal.mark = ",")
  lab_T <- function(i) {
    T <- f1(temps[[i]])
    if (is.null(names(temps))) paste0("td-GI (T = ", T, "°C)") else paste0("td-GI, ", names(temps)[i], ": ", T, "°C")
  }
  
  # Thống kê ti-SI
  mean_ti   <- sum(days * w_ti)
  median_ti <- days[which(cumsum(w_ti) >= 0.5)[1]]
  mode_ti   <- days[which.max(w_ti)]
  
  cat("=== KHOẢNG THỜI GIAN THẾ HỆ — THỐNG KÊ ===\n\n")
  cat(sprintf("%-40s %6s %6s %6s %6s\n",
              "Phân phối", "Mean", "Median", "Mode", "Sum_w"))
  cat(strrep("-", 68), "\n")
  cat(sprintf("%-40s %6.1f %6.1f %6.1f %6.4f\n",
              "ti-GI (EIP: Exp rate=0.23)", mean_ti, median_ti, mode_ti, sum(w_ti)))
  
  for (i in seq_along(temps)) {
    T    <- temps[[i]]
    w_td <- calc_w_td(T)
    if (all(w_td == 0)) {
      cat(sprintf("%-40s  %s\n", lab_T(i), "NGOÀI PHẠM VI"))
      next
    }
    mean_td   <- sum(days * w_td)
    median_td <- days[which(cumsum(w_td) >= 0.5)[1]]
    mode_td   <- days[which.max(w_td)]
    cat(sprintf("%-40s %6.1f %6.1f %6.1f %6.4f  [scale_IM=%.3f]\n",
                lab_T(i), mean_td, median_td, mode_td, sum(w_td), b0 - b1*T))
  }
  cat("\n")
  
  # Vẽ hình nếu yêu cầu
  if (plot) {
    library(ggplot2)
    library(dplyr)
    
    pal_td <- colorRampPalette(c("#2a78d6", "#1baf7a", "#eb6834"))(length(temps))
    
    df_plot <- bind_rows(
      data.frame(Ngay = days, w = w_ti,
                 Nhan = sprintf("ti-GI, EIP ~ Exp(0,23) (TB %s ngày)", f1(mean_ti)),
                 Mau  = "grey25", Kieu = "22"),
      bind_rows(lapply(seq_along(temps), function(i) {
        w <- calc_w_td(temps[[i]])
        data.frame(Ngay = days, w = w,
                   Nhan = sprintf("%s (TB %s ngày)", lab_T(i), f1(sum(days * w))),
                   Mau  = pal_td[i], Kieu = "solid")
      }))
    ) %>%
      mutate(Nhan = factor(Nhan, levels = unique(Nhan)))
    kieu <- distinct(df_plot, Nhan, Mau, Kieu)
    
    p <- ggplot(df_plot, aes(x = Ngay, y = w, colour = Nhan, linetype = Nhan)) +
      geom_line(linewidth = 1) +
      scale_colour_manual(values = setNames(kieu$Mau, kieu$Nhan), name = NULL) +
      scale_linetype_manual(values = setNames(kieu$Kieu, kieu$Nhan), name = NULL) +
      guides(colour = guide_legend(ncol = 1), linetype = guide_legend(ncol = 1)) +
      scale_x_continuous(breaks = seq(0, x_max, if (x_max > 40) 10 else 5), limits = c(0, x_max)) +
      scale_y_continuous(labels = scales::label_number(big.mark = ".", decimal.mark = ",")) +
      labs(x = "Khoảng thời gian thế hệ (ngày)", y = "Xác suất w(u)") +
      theme_minimal(base_size = 22) +
      theme(legend.justification = c(1, 1),
            legend.key.width     = unit(2.2, "lines"),
            panel.grid.minor     = element_blank()) +
      if (utils::packageVersion("ggplot2") >= "3.5.0") {
        theme(legend.position = "inside", legend.position.inside = c(0.98, 0.98))
      } else {
        theme(legend.position = c(0.98, 0.98))
      }
    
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