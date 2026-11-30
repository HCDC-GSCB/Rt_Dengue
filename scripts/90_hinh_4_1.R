# Hình 4.1: khoảng thời gian thế hệ cố định và theo nhiệt độ
source("scripts/10_clean_data.R")
source("scripts/50_estimate_SI.R")
library(patchwork)

# Đọc kết quả
td <- readRDS("output/rt_td.rds")

# Tham số
L         <- td$L_mills
N_hinh    <- 5e5
base_size <- 22
pal       <- c("#2a78d6", "#1baf7a", "#eb6834")
f1        <- function(x) formatC(x, format = "f", digits = 1, decimal.mark = ",")

# Mốc nhiệt độ của chuỗi nhiệt độ thành phố theo ngày
T_city <- city_daily_long$t2m
T_moc  <- c("thấp nhất" = min(T_city), "trung bình" = mean(T_city), "cao nhất" = max(T_city))
print(round(c(T_moc, "trung vị" = median(T_city)), 2))

# A. Codeço
hinh_A <- test_SI(temps = T_moc, x_max = L)$plot

# B. Mills, nhiệt độ giữ cố định
par_mills <- mills_par()
w_mills <- function(T, n = 200) {
  d <- floor(runif(N_hinh) + mills_tau(n, rep(T, n), rep(mills_mort_tab(T)$mort, n), par_mills, N_hinh))
  list(w = tabulate(d[d >= 1 & d <= L], L) / sum(d >= 1 & d <= L), cut = mean(d > L))
}
set.seed(seed_mc)
ket_B <- lapply(T_moc, w_mills)
print(round(sapply(ket_B, `[[`, "cut"), 4))

df_B <- bind_rows(lapply(seq_along(T_moc), function(i) {
  w <- ket_B[[i]]$w
  tibble(Ngay = seq_len(L), w = w,
         Nhan = sprintf("td-GI, %s: %s°C (TB %s ngày)", names(T_moc)[i], f1(T_moc[[i]]), f1(sum(seq_len(L) * w))))
})) %>%
  mutate(Nhan = factor(Nhan, levels = unique(Nhan)))

hinh_B <- ggplot(df_B, aes(Ngay, w, colour = Nhan)) +
  geom_line(linewidth = 1) +
  scale_colour_manual(values = setNames(pal, levels(df_B$Nhan)), name = NULL) +
  scale_x_continuous(breaks = seq(0, L, 10), limits = c(0, L)) +
  scale_y_continuous(labels = scales::label_number(big.mark = ".", decimal.mark = ",")) +
  labs(x = "Khoảng thời gian thế hệ (ngày)", y = "Xác suất w(u)") +
  theme_minimal(base_size = base_size) +
  theme(legend.justification = c(1, 1),
        legend.key.width     = unit(2.2, "lines"),
        panel.grid.minor     = element_blank()) +
  if (utils::packageVersion("ggplot2") >= "3.5.0") {
    theme(legend.position = "inside", legend.position.inside = c(0.98, 0.98))
  } else {
    theme(legend.position = c(0.98, 0.98))
  }

# Ghép hình
y_max    <- max(hinh_A$data$w, df_B$w)
tieu_de  <- theme(plot.title = element_text(face = "bold", size = base_size))
hinh_4_1 <- (hinh_A + coord_cartesian(ylim = c(0, y_max)) + labs(title = "A. Theo Codeço và cộng sự", x = NULL) + tieu_de) /
  (hinh_B + coord_cartesian(ylim = c(0, y_max)) + labs(title = "B. Theo Mills và cộng sự (nhiệt độ giữ cố định)") + tieu_de)
hinh_4_1
dir.create("output", showWarnings = FALSE)
ggsave("output/hinh_4_1.png", hinh_4_1, width = 14, height = 13, dpi = 300, bg = "white")