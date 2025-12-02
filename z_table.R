rm(list = ls())
library(conflicted)
library(tidyverse)
conflicts_prefer(dplyr::filter)

df_long <- dplyr::tibble(z = seq(0, 3.09, by = 0.01)) |> # z値は0～3.09まで0.01刻みで設定
  mutate(p = pnorm(z, lower.tail = FALSE)) |> # 上側確率の表を作成したいので、"lower.tail = FALSE"を記述
  mutate(p = round(p, digits = 4),  # pは小数第5位を四捨五入して小数第4位まで表示
         first_decimal = floor(z * 10) / 10) |> # z値の小数第1位まで
  mutate(second_decimal = z - first_decimal) |> # z値の小数第2位
  mutate(p = sprintf("%.4f", p),
         first_decimal = sprintf("%.1f",first_decimal),
         second_decimal = sprintf("%.2f",second_decimal)) # 数値のstr化
head(df_long)

df_wide <- df_long |> 
  select(-z) |> 
  pivot_wider(names_from = second_decimal, values_from = p) |> # wide型に変換
  rename(z = first_decimal)
head(df_wide)

df_tex <- df_wide |> 
  unite(tex, everything(), sep = " & ") |> # 全列を結合
  mutate(tex = paste(tex, "\\\\ \\hline"))  # バックスラッシュを付加し、改行と罫線を追加
# ヘッダー行を生成
header <- paste(names(df_wide), collapse = " & ") |> 
  paste("\\\\ \\hline\\hline")

#　ヘッダー行と上側確率全行をコンソール上に表示
cat(header, "\n", paste(df_tex$tex, collapse = "\n"))
# （確認時はhead() を挟むと便利）
cat(header, "\n", paste(head(df_tex$tex), collapse = "\n"))

z_value <- c(1.64)
# 標準正規分布の線を描画するためのdf
df_z <- dplyr::tibble(x = seq(-4, 4, length.out = 1000), y = dnorm(x))
# 網掛け部分を描画するためのdf
df_shade <- dplyr::tibble(x = seq(z_value, 4, length.out = 1000),
                          y = dnorm(x))
# 描画
g <- ggplot(df_z, aes(x = x, y = y)) +
  geom_line() +
  geom_area(data = df_shade, fill = "black", alpha = 0.2) +
  geom_vline(aes(xintercept = z_value), linetype = "dashed") +
  theme_minimal() +
  theme(
    axis.text = element_blank(),
    axis.title = element_blank(),
    panel.grid = element_blank(),
    panel.background = element_rect(fill = "white", color = NA),
    plot.background = element_rect(fill = "white", color = NA))
g
# グラフをpdfファイルとして保存
ggsave("z_upper_p.pdf", plot = g,
        width = 2894,
        height = 1447,
        units = c("px"))