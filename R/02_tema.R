# =====================================================================
# R/02_tema.R — cores e tema dos gráficos (ggplot)
# (veio do grafico_test.R)
# =====================================================================

#  Paleta italiana:  verde #1F8A55   dourado #D99A1C   vinho #992028
#  fundo #F4F5F0   grade #D9DDD8   grafite #1F2A24   cinza #5C6B62

# ---------------------------------------------------------------------
# TEMA DOS GRÁFICOS
# O CSS não entra dentro do gráfico (o ggplot vira uma imagem PNG).
# Por isso criamos um "tema" do ggplot com as MESMAS cores do CSS,
# e usamos  + tema_mix  em todos os gráficos.
# ---------------------------------------------------------------------
tema_mix <- theme_minimal(base_size = 14) +
  theme(
    text               = element_text(color = "#1F2A24"),
    axis.text          = element_text(color = "#5C6B62", size = 11),
    axis.title         = element_text(color = "#5C6B62", size = 12),
    panel.grid.minor   = element_blank(),                       # tira a grade fininha
    panel.grid.major   = element_line(color = "#D9DDD8"),       # grade cinza claro
    strip.text         = element_text(face = "bold", size = 13, # títulos dos painéis
                                      hjust = 0, color = "#1F2A24"),
    legend.position    = "bottom",
    legend.title       = element_blank(),
    legend.text        = element_text(size = 12),
    plot.background    = element_rect(fill = "white", color = NA),
    plot.margin        = margin(10, 16, 10, 10)
  )

# Números curtos nos eixos: 10000 -> 10K, 2000000 -> 2M
numero_curto <- function(x) curto(x)      # 10.000 -> "10 mil", 2.000.000 -> "2 mi"

cores <- c("Alimentos"  = "#1F8A55",   # verde
           "Têxteis"    = "#D99A1C",   # dourado
           "Transporte" = "#992028")   # vinho
