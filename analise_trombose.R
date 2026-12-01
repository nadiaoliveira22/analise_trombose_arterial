# ============================================================
# Trombose / embolia arterial - SIH/SUS (2020-2026)
# ============================================================

library(tidyverse)
library(broom)

# 1. Pasta de trabalho --------------------------------------
setwd("C:/Users/nadia/Documents/trombose embolia arterial")
list.files()  # deve mostrar os CSVs

# 2. Funções auxiliares -------------------------------------
achar <- function(codigo) list.files(pattern = codigo)[1]

ler <- function(codigo) {
  read_csv2(
    achar(codigo),
    skip = 4,
    locale = locale(encoding = "Latin1", decimal_mark = ",", grouping_mark = "."),
    col_types = cols(.default = col_character()),
    show_col_types = FALSE
  ) |>
    rename(local = 1) |>
    mutate(local = str_trim(str_remove(local, "^\\.+\\s*")))
}

num <- function(x) parse_number(x, na = c("-", ""),
                                locale = locale(decimal_mark = ",", grouping_mark = "."))

# Gráfico com curva spline passando pelos pontos
grafico_spline <- function(dados, y, titulo, rotulo_y) {
  spl <- as.data.frame(spline(dados$ano, dados[[y]], n = 200, method = "natural"))
  ggplot(dados, aes(ano, .data[[y]])) +
    geom_line(data = spl, aes(x, y), color = "red", linewidth = 1) +
    geom_point(size = 3, color = "#1F4E78") +
    scale_x_continuous(breaks = 2020:2025) +
    labs(title = titulo, subtitle = "Brasil, 2020-2025",
         x = "Ano", y = rotulo_y,
         caption = "Fonte: SIH/SUS. 2026 excluído por ser parcial.") +
    theme_minimal()
}

# 3. Internações por ano (Brasil) ---------------------------
internacoes <- ler("183506179") |>
  filter(local == "Total") |>
  pivot_longer(-local, names_to = "ano", values_to = "internacoes") |>
  filter(ano != "Total") |>
  mutate(ano = as.numeric(ano), internacoes = num(internacoes)) |>
  select(ano, internacoes)

# 4. Mortalidade por ano (Brasil) ---------------------------
mortalidade <- ler("184514179") |>
  filter(local == "Total") |>
  pivot_longer(-local, names_to = "ano", values_to = "taxa") |>
  filter(ano != "Total") |>
  mutate(ano = as.numeric(ano), taxa = num(taxa)) |>
  select(ano, taxa)

# 5. Base para regressão (2026 é parcial, fica de fora) -----
base <- internacoes |>
  left_join(mortalidade, by = "ano") |>
  filter(ano < 2026)

print(base)

# 6. Regressões ---------------------------------------------
m1 <- lm(internacoes ~ ano, data = base)
m2 <- lm(taxa ~ ano, data = base)

summary(m1)
summary(m2)

tidy(m1)
glance(m1)
tidy(m2)
glance(m2)

# 7. Gráficos com spline ------------------------------------
g1 <- grafico_spline(base, "internacoes",
                     "Internações por embolia e trombose arteriais",
                     "Internações")

g2 <- grafico_spline(base, "taxa",
                     "Taxa de mortalidade hospitalar",
                     "Taxa (%)")

print(g1)
print(g2)

# 8. Faixa etária -------------------------------------------
idade <- ler("183843179") |>
  rename(ano = local) |>
  filter(ano != "Total") |>
  pivot_longer(-ano, names_to = "faixa", values_to = "internacoes") |>
  filter(faixa != "Total") |>
  mutate(internacoes = num(internacoes))

ordem <- unique(idade$faixa)

g3 <- idade |>
  mutate(faixa = factor(faixa, levels = ordem)) |>
  group_by(faixa) |>
  summarise(total = sum(internacoes, na.rm = TRUE)) |>
  ggplot(aes(faixa, total)) +
  geom_col(fill = "#1F4E78") +
  labs(title = "Internações por faixa etária (2020-2026)",
       x = "Faixa etária", y = "Internações") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

print(g3)

# 9. Sexo por região ----------------------------------------
sexo <- ler("183654179") |>
  filter(str_detect(local, "^Região")) |>
  select(local, Masc, Fem) |>
  mutate(across(c(Masc, Fem), num)) |>
  pivot_longer(-local, names_to = "sexo", values_to = "internacoes")

g4 <- ggplot(sexo, aes(local, internacoes, fill = sexo)) +
  geom_col(position = "dodge") +
  labs(title = "Internações por sexo e região",
       x = "Região", y = "Internações", fill = "Sexo") +
  theme_minimal()

print(g4)

# 10. Salvar resultados -------------------------------------
write.csv(base, "base_regressao.csv", row.names = FALSE)
ggsave("grafico_internacoes.png", g1, width = 9, height = 5, dpi = 300)
ggsave("grafico_mortalidade.png", g2, width = 9, height = 5, dpi = 300)
ggsave("grafico_faixa_etaria.png", g3, width = 9, height = 5, dpi = 300)
ggsave("grafico_sexo.png", g4, width = 9, height = 5, dpi = 300)