# ============================================================
# Mortalidade por trombose arterial: queda modelada como curva
# ============================================================

library(tidyverse)

# 1. Pasta de trabalho --------------------------------------
setwd("C:/Users/nadia/Documents/trombose embolia arterial")

# 2. Ler mortalidade (Brasil, por ano) ----------------------
arquivo <- list.files(pattern = "184514179")[1]

base <- read_csv2(
  arquivo,
  skip = 4,
  locale = locale(encoding = "Latin1", decimal_mark = ",", grouping_mark = "."),
  col_types = cols(.default = col_character()),
  show_col_types = FALSE
) |>
  rename(local = 1) |>
  filter(local == "Total") |>
  pivot_longer(-local, names_to = "ano", values_to = "taxa") |>
  filter(ano != "Total") |>
  mutate(
    ano  = as.numeric(ano),
    taxa = parse_number(taxa, na = c("-", ""),
                        locale = locale(decimal_mark = ",", grouping_mark = "."))
  ) |>
  filter(ano < 2026) |>          # 2026 é parcial
  mutate(t = ano - 2020) |>
  select(ano, t, taxa)

print(base)

# 3. Modelo 1: decaimento exponencial -----------------------
m_exp <- lm(log(taxa) ~ t, data = base)
summary(m_exp)

queda_pct <- (1 - exp(coef(m_exp)[2])) * 100
cat("Queda média por ano:", round(queda_pct, 2), "%\n")

# 4. Modelo 2: queda até um piso ----------------------------
m_piso <- tryCatch(
  nls(taxa ~ c + A * exp(-k * t),
      data = base,
      start = list(c = 6, A = 3, k = 0.5)),
  error = function(e) {
    message("nls não convergiu. Usando só o modelo exponencial.")
    NULL
  }
)

if (!is.null(m_piso)) {
  print(summary(m_piso))
  cat("Piso estimado:", round(coef(m_piso)["c"], 2), "%\n")
}

# 5. Previsões até 2040 -------------------------------------
novo <- data.frame(ano = 2020:2040)
novo$t <- novo$ano - 2020
novo$exponencial <- exp(predict(m_exp, newdata = novo))

if (!is.null(m_piso)) {
  novo$com_piso <- predict(m_piso, newdata = novo)
}

print(novo)

# 6. R² dos modelos -----------------------------------------
r2 <- function(obs, pred) 1 - sum((obs - pred)^2) / sum((obs - mean(obs))^2)

cat("R² exponencial:", round(r2(base$taxa, exp(predict(m_exp))), 3), "\n")
if (!is.null(m_piso)) {
  cat("R² com piso:   ", round(r2(base$taxa, predict(m_piso)), 3), "\n")
}

# 7. Gráfico ------------------------------------------------
longo <- novo |>
  pivot_longer(-c(ano, t), names_to = "modelo", values_to = "previsto") |>
  mutate(modelo = recode(modelo,
                         exponencial = "Exponencial",
                         com_piso    = "Queda até um piso"))

g <- ggplot() +
  geom_line(data = longo, aes(ano, previsto, color = modelo), linewidth = 1) +
  geom_point(data = base, aes(ano, taxa), size = 3, color = "#1F4E78") +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray50") +
  scale_x_continuous(breaks = seq(2020, 2040, 5)) +
  scale_y_continuous(limits = c(0, NA)) +
  labs(
    title = "Taxa de mortalidade hospitalar: queda modelada como curva",
    subtitle = "Pontos: dados observados 2020-2025. Linhas: projeção até 2040",
    x = "Ano", y = "Taxa (%)", color = "Modelo",
    caption = "Fonte: SIH/SUS. Extrapolação ilustrativa, não é previsão confiável."
  ) +
  theme_minimal() +
  theme(legend.position = "bottom")

print(g)

# 8. Salvar -------------------------------------------------
write.csv(novo, "previsao_mortalidade.csv", row.names = FALSE)
ggsave("grafico_queda_mortalidade.png", g, width = 9, height = 5, dpi = 300)