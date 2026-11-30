# =====================================================================
# PÁGINA TÊXTIL
# =====================================================================
# Mesmo conteúdo de  Têxtil/têxtil.R , no molde do projeto:
#   dashboardPage / sidebarMenu -> pagina() + navset_tab
#   box / valueBox              -> card / value_box
#   download dos dados          -> `textiles` já vem de R/01_dados.R
#   cores                       -> paleta do app
# O visual (CSS) está em www/textil.css e www/geral.css.
# =====================================================================

setor_textil <- "Têxteis"


# =====================================================================
# PARTE 1  DADOS E AJUDANTES
# =====================================================================

tex_textil <- textiles |> arrange(Year)

# períodos de guerra (cor = faixa; letra = texto que aparece no mouse)
guerras_textil <- tribble(
  ~nome,               ~ini, ~fim, ~cor,      ~letra,
  "Independência",     1866, 1866, "#9AA9A0", "#1F2A24",
  "Ítalo-Turca",       1911, 1912, "#D99A1C", "#1F2A24",
  "1ª Guerra Mundial", 1915, 1918, "#992028", "#FFFFFF",
  "Ítalo-Etíope",      1935, 1936, "#D99A1C", "#1F2A24",
  "2ª Guerra Mundial", 1940, 1945, "#992028", "#FFFFFF"
)

# faixas das guerras atrás do gráfico + uma barrinha no alto que mostra
# o nome da guerra quando passa o mouse
marca_guerra_textil <- function(p, a1, a2, marcar) {
  if (!isTRUE(marcar)) return(p)

  formas <- list()

  for (k in seq_len(nrow(guerras_textil))) {
    g <- guerras_textil[k, ]
    if (g$fim < a1 || g$ini > a2) next
    x0 <- max(g$ini, a1) - 0.5
    x1 <- min(g$fim, a2) + 0.5

    # retângulo de fundo
    formas[[length(formas) + 1]] <- list(
      type = "rect", xref = "x", x0 = x0, x1 = x1,
      yref = "paper", y0 = 0, y1 = 1,
      fillcolor = grDevices::adjustcolor(g$cor, alpha.f = 0.1),
      line = list(width = 0), layer = "below"
    )

    # área para o mouse
    p <- p %>% add_trace(
      x = c(x0, x1, x1, x0), y = c(0.93, 0.93, 1, 1),
      yaxis = "y3", inherit = FALSE, type = "scatter", mode = "lines",
      fill = "toself", fillcolor = g$cor, line = list(width = 0),
      hoveron = "fills", text = g$nome, hoverinfo = "text",
      hoverlabel = list(bgcolor = g$cor, font = list(color = g$letra)),
      showlegend = FALSE
    )
  }

  p %>% layout(
    shapes = formas,
    yaxis3 = list(overlaying = "y", range = c(0, 1), visible = FALSE, fixedrange = TRUE)
  )
}

# variação anual do fio (usada no cartão "maior queda")
variacao_textil <- function(x) {
  x %>% filter(!is.na(Total_yarn)) %>% arrange(Year) %>%
    mutate(v = (Total_yarn / lag(Total_yarn) - 1) * 100,
           cons = Year - lag(Year) == 1) %>%
    filter(cons)
}


# =====================================================================
# PARTE 2 — TELA (UI)
# =====================================================================
# cartão com a tabela completa (com rolagem)
cartao_tabela_textil <- function(id) {
  card(fill = FALSE,
       card_header("Tabela Completa"),
       div(class = "rolagem", tableOutput(id)))
}

ui_textil <- function() {
  pagina("textil", "Têxtil", "Fios, tecidos e seda na Itália",

         card(
           layout_sidebar(
             fillable = FALSE,

             # ---- filtros ----
             sidebar = sidebar(
               width = 260,
               sliderInput("anos_textil", "Filtro de Ano:",
                           min = min(tex_textil$Year), max = max(tex_textil$Year),
                           value = c(1890, max(tex_textil$Year)),
                           step = 1, sep = "", ticks = FALSE),
               checkboxInput("guerras_textil", "Mostrar Guerras", TRUE),
               radioButtons("metrica_textil", "Ver:",
                            choices = c("Ambos" = "ambos", "Fio" = "fio",
                                        "Tecido" = "tecido", "Seda" = "seda"),
                            selected = "ambos"),
               p(class = "fonte-textil", "Fonte: ISTAT / TidyTuesday")
             ),

             navset_tab(

               # ------------ ABA 1 ------------
               nav_panel("Indústria & Guerras",
                         layout_columns(
                           # mesmo formato dos cards de Alimentos: título, número, detalhe
                           value_box("Fio total",               textOutput("vb_prod_fim_textil"),
                                     textOutput("vb_prod_fim_sub_textil"),
                                     showcase = icon("chart-bar")),
                           value_box("Maior queda",             textOutput("vb_queda_textil"),
                                     textOutput("vb_queda_sub_textil"),
                                     showcase = icon("arrow-down"), theme = "danger"),
                           value_box("Correlação fio × tecido", textOutput("vb_correlacao_textil"),
                                     textOutput("vb_correlacao_sub_textil"),
                                     showcase = icon("link"))
                         ),
                         card(card_header("Produção anual de fio e tecido (mil t)"),
                              plotlyOutput("p_producao_textil", height = "420px")),
                         cartao_tabela_textil("tabela1_textil")
               ),

               # ------------ ABA 2 ------------
               nav_panel("Fibras & Substituição",
                         layout_columns(
                           value_box("Pico do algodão", textOutput("vb_algodao_textil"),
                                     textOutput("vb_algodao_sub_textil"),
                                     showcase = icon("leaf")),
                           value_box("Pico da seda",    textOutput("vb_seda_textil"),
                                     textOutput("vb_seda_sub_textil"),
                                     showcase = icon("scroll"))
                         ),
                         layout_columns(
                           card(card_header("Composição do fio por tipo de fibra (%)"),
                                plotlyOutput("p_composicao_textil", height = "400px")),
                           card(card_header("Fio de algodão e seda crua (seda em escala log)"),
                                plotlyOutput("p_seda_algodao_textil", height = "400px"))
                         ),
                         cartao_tabela_textil("tabela2_textil")
               )
             )
           )
         )
  )
}


# =====================================================================
# PARTE 3 — SERVER
# =====================================================================
server_textil <- function(input, output, session) {

  d <- reactive({
    req(input$anos_textil)
    tex_textil %>% filter(Year >= input$anos_textil[1], Year <= input$anos_textil[2])
  })

  # atalho para as faixas de guerra (mesmos 3 argumentos em todo gráfico)
  guerra <- function(p) marca_guerra_textil(p, input$anos_textil[1], input$anos_textil[2],
                                            input$guerras_textil)

  # ---------------- tabelas (uma em cada aba) ----------------
  tabela_completa <- function() {
    renderTable({
      d() %>% mutate(Year = as.character(Year))
    }, striped = TRUE, hover = TRUE, bordered = TRUE, spacing = "s",
    digits = 0, na = "-", width = "100%",
    format.args = list(big.mark = ".", decimal.mark = ","))
  }
  output$tabela1_textil <- tabela_completa()
  output$tabela2_textil <- tabela_completa()

  # ---------------- cartões ----------------
  ult_fio <- reactive(d() %>% filter(!is.na(Total_yarn)) %>% arrange(Year) %>% tail(1))
  output$vb_prod_fim_textil     <- renderText(paste0(round(ult_fio()$Total_yarn / 1000), " mil t"))
  output$vb_prod_fim_sub_textil <- renderText(paste0("Em ", ult_fio()$Year))

  pior <- reactive({
    x <- variacao_textil(d())
    validate(need(nrow(x) > 0, "—"))
    x[which.min(x$v), ]
  })
  output$vb_queda_textil     <- renderText(paste0(round(pior()$v), "%"))
  output$vb_queda_sub_textil <- renderText(paste0("Variação em ", pior()$Year))

  output$vb_correlacao_textil <- renderText({
    x <- d() %>% filter(!is.na(Total_yarn), !is.na(Total_textiles))
    fmt_num(cor(x$Total_yarn, x$Total_textiles, use = "complete.obs"), 2)
  })
  output$vb_correlacao_sub_textil <- renderText(
    paste0("Período ", input$anos_textil[1], "–", input$anos_textil[2]))

  pico_alg <- reactive({
    x <- d() %>% filter(!is.na(Cotton_yarn), !is.na(Total_yarn))
    x[which.max(x$Cotton_yarn / x$Total_yarn), ]
  })
  output$vb_algodao_textil     <- renderText(paste0(round(pico_alg()$Cotton_yarn / pico_alg()$Total_yarn * 100), "%"))
  output$vb_algodao_sub_textil <- renderText(paste0("Do fio total em ", pico_alg()$Year))

  pico_seda <- reactive({
    x <- d() %>% filter(!is.na(Raw_silk))
    x[which.max(x$Raw_silk), ]
  })
  output$vb_seda_textil     <- renderText(paste0(fmt_num(pico_seda()$Raw_silk, 0), " t"))
  output$vb_seda_sub_textil <- renderText(paste0("Em ", pico_seda()$Year))

  # ---------------- gráficos ----------------
  output$p_producao_textil <- renderPlotly({
    x <- d()
    p <- plot_ly(x, x = ~Year)
    if (input$metrica_textil %in% c("ambos", "fio"))
      p <- p %>% add_lines(y = ~Total_yarn / 1000, name = "Fio", line = list(color = "#1F8A55"))
    if (input$metrica_textil %in% c("ambos", "tecido"))
      p <- p %>% add_lines(y = ~Total_textiles / 1000, name = "Tecido", line = list(color = "#D99A1C"))
    if (input$metrica_textil == "seda")
      p <- p %>% add_lines(y = ~Raw_silk, name = "Seda", line = list(color = "#992028"))

    p %>% layout(xaxis = list(title = ""), yaxis = list(title = "Volume"),
                 legend = list(orientation = "h", y = -0.2)) %>%
      guerra() %>%
      config(displayModeBar = FALSE)
  })

  output$p_composicao_textil <- renderPlotly({
    x <- d() %>% filter(!is.na(Total_yarn), Total_yarn > 0) %>%
      transmute(Year,
                Algodão = Cotton_yarn / Total_yarn * 100,
                Flock   = Flock_yarn  / Total_yarn * 100,
                Outras  = Other_yarn  / Total_yarn * 100) %>%
      pivot_longer(-Year, names_to = "Fibra", values_to = "Pct")

    plot_ly(x, x = ~Year, y = ~Pct, color = ~Fibra, type = "scatter", mode = "lines",
            stackgroup = "one", groupnorm = "percent",
            colors = c("Algodão" = "#1F8A55", "Flock" = "#D99A1C", "Outras" = "#992028")) %>%
      layout(xaxis = list(title = ""), yaxis = list(title = "%", ticksuffix = "%"),
             legend = list(orientation = "h", y = -0.2)) %>%
      guerra() %>%
      config(displayModeBar = FALSE)
  })

  output$p_seda_algodao_textil <- renderPlotly({
    x <- d() %>% filter(!is.na(Cotton_yarn), !is.na(Raw_silk))
    plot_ly(x, x = ~Year) %>%
      add_lines(y = ~Cotton_yarn / 1000, name = "Algodão",
                line = list(color = "#1F8A55"), yaxis = "y") %>%
      add_lines(y = ~Raw_silk, name = "Seda",
                line = list(color = "#992028", dash = "dot"), yaxis = "y2") %>%
      layout(xaxis  = list(title = ""),
             yaxis  = list(title = "Algodão (mil t)"),
             yaxis2 = list(title = "Seda (t) log", overlaying = "y", side = "right", type = "log"),
             legend = list(orientation = "h", y = -0.2)) %>%
      guerra() %>%
      config(displayModeBar = FALSE)
  })
}
